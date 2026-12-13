#!/usr/bin/env gosh
;;;
;;; 内部リファレンス（doc/internal-reference/）自動生成・整合検証ツール
;;;
;;; 使い方:
;;;   make internal-ref
;;;   GAUCHE_DYNLOAD_PATH="$PWD/build" gosh -I. tools/gen-internal-ref.scm [--srcdir=DIR] [--check]
;;;
;;; 仕様:
;;;   - $(srcdir)/sxmml/*.scm および $(srcdir)/sxmml/backend/*.scm の公開定義（export）を
;;;     Gauche 標準 read（source-info / port-current-line）、直前連続 ;; コメント、
;;;     実モジュールロード後のイントロスペクションの 3 層で抽出する。
;;;   - sxmml.native の C 拡張定義は $(srcdir)/src/lib/sxmml_*lib.scm の
;;;     (inline-stub ... (define-cproc ...)) から抽出する。
;;;   - 各 doc/internal-reference/<module>.adoc の
;;;     "// BEGIN AUTO-GENERATED API" 〜 "// END AUTO-GENERATED API" 間、および
;;;     doc/internal-reference/index.adoc の
;;;     "// BEGIN AUTO-GENERATED INDEX" 〜 "// END AUTO-GENERATED INDEX" 間を更新する。
;;;   - --check 指定時はファイルへ書き込まず、差分・不備があれば終了値 1 で終了する。
;;;

(use file.util)
(use gauche.parseopt)
(use gauche.record)
(use srfi.1)
(use srfi.13)

(define *api-begin-marker* "// BEGIN AUTO-GENERATED API")
(define *api-end-marker* "// END AUTO-GENERATED API")
(define *index-begin-marker* "// BEGIN AUTO-GENERATED INDEX")
(define *index-end-marker* "// END AUTO-GENERATED INDEX")

(define (usage port)
  (for-each
   (^[line] (display line port) (newline port))
   '("Usage: gosh tools/gen-internal-ref.scm [OPTIONS]"
     ""
     "Options:"
     "  --srcdir=DIR    ソースルートディレクトリ（既定: .）"
     "  --check         書き込まずに生成結果との一致と規約違反のみ検証する"
     "  -h, --help      このヘルプを表示して終了する")))

;;; 文字列・AsciiDoc 整形

(define (adoc-code text)
  (let1 s (if (string? text) text (x->string text))
    (if (string-contains s "++")
      (string-append "pass:c[<code>"
                     (regexp-replace-all* s
                                          #/&/ "&amp;"
                                          #/</ "&lt;"
                                          #/>/ "&gt;"
                                          #/\]/ "&#93;")
                     "</code>]")
      (string-append "`++" s "++`"))))

(define (adoc-table-cell text)
  (regexp-replace-all #/\|/ text "\\|"))

(define (needs-adoc-passthrough? code)
  (boolean (#/(?:->|<-|=>|<=|--|\.\.\.|<<|\[\[|\*|_|#|~|\^|\{|\}|\+|'|"|@|^[ \t]|[ \t]$)/ code)))

(define (escape-comment-line line)
  (regexp-replace-all
   #/`([^`\n]+)`/
   line
   (^[m]
     (let ([inner (m 1)])
       (cond
         [(and (>= (string-length inner) 4)
               (string-prefix? "++" inner)
               (string-suffix? "++" inner))
          (m 0)]
         [(needs-adoc-passthrough? inner)
          (adoc-code inner)]
         [else (m 0)])))))

(define (escape-comment-for-adoc text)
  (let loop ([lines (string-split text #\newline)] [in-block? #f] [acc '()])
    (if (null? lines)
      (string-join (reverse acc) "\n")
      (let* ([l (car lines)]
             [delim? (string=? l "----")])
        (loop (cdr lines)
              (if delim? (not in-block?) in-block?)
              (cons (if (or in-block? delim?) l (escape-comment-line l)) acc))))))

(define (sanitize-slug s)
  (let* ([s1 (regexp-replace-all #/->/ s "-to-")]
         [s2 (regexp-replace-all #/\?/ s1 "-p")]
         [s3 (regexp-replace-all #/!/ s2 "-bang")]
         [s4 (regexp-replace-all #/\*/ s3 "-star")]
         [s5 (regexp-replace-all #/\// s4 "-slash-")]
         [s6 (regexp-replace-all #/\+/ s5 "-plus")]
         [s7 (regexp-replace-all #/[^A-Za-z0-9-]+/ s6 "-")]
         [s8 (regexp-replace-all #/-+/ s7 "-")]
         [s9 (string-trim-both s8 #\-)])
    (if (string-null? s9) "sym" s9)))

(define (symbol->anchor module-slug sym)
  (let* ([s (symbol->string sym)]
         [len (string-length s)]
         [class-style? (and (>= len 3)
                            (char=? (string-ref s 0) #\<)
                            (char=? (string-ref s (- len 1)) #\>))]
         [slug (if class-style?
                 (string-append "class-" (sanitize-slug (substring s 1 (- len 1))))
                 (sanitize-slug s))])
    (string-append "ref-" module-slug "-" slug)))

(define (format-formals name formals)
  (define (fmt-list xs)
    (cond [(null? xs) ""]
          [(pair? xs)
           (let ([head (write-to-string (car xs))]
                 [tail (cdr xs)])
             (cond [(null? tail) head]
                   [(pair? tail) (string-append head " " (fmt-list tail))]
                   [else (string-append head " . " (write-to-string tail))]))]
          [else (string-append ". " (write-to-string xs))]))
  (let1 body (fmt-list formals)
    (if (string-null? body)
      (string-append "(" (symbol->string name) ")")
      (string-append "(" (symbol->string name) " " body ")"))))

;;; モジュール一覧の自動検出

(define (scm-files-in dir)
  (if (file-is-directory? dir)
    (sort
     (filter (^[name]
               (and (string-suffix? ".scm" name)
                    (file-is-regular? (build-path dir name))))
             (directory-list dir :children? #t))
     string<?)
    '()))

(define (discover-modules srcdir)
  (let* ([core-files (scm-files-in (build-path srcdir "sxmml"))]
         [backend-files (scm-files-in (build-path srcdir "sxmml" "backend"))]
         [make-entry
          (^[prefix name]
            (let* ([stem (string-drop-right name 4)]
                   [mname (string->symbol (string-append prefix stem))]
                   [scm-rel (if (string=? prefix "sxmml.")
                              (string-append "sxmml/" name)
                              (string-append "sxmml/backend/" name))]
                   [adoc-rel (string-append "doc/internal-reference/" stem ".adoc")])
              (list mname stem scm-rel adoc-rel)))])
    (append (map (cut make-entry "sxmml." <>) core-files)
            (map (cut make-entry "sxmml.backend." <>) backend-files))))

;;; ソースコードの S 式・直前 ;; コメント抽出

(define-record-type <def-entry>
  (make-def-entry kind name symbols formals comment extra)
  def-entry?
  (kind def-entry-kind)
  (name def-entry-name)
  (symbols def-entry-symbols)
  (formals def-entry-formals)
  (comment def-entry-comment)
  (extra def-entry-extra))

(define (extract-doc-comment lines start-line prev-end-line)
  (define (finish acc)
    (if (null? acc)
      #f
      (let1 joined (string-join acc "\n")
        (if (string-null? (string-trim-both joined)) #f joined))))
  (if (not (and (integer? start-line) (>= start-line 1)))
    #f
    (let ([limit (max 0 (or prev-end-line 0))])
      (let loop ([ln (- start-line 1)] [acc '()])
        (if (<= ln limit)
          (finish acc)
          (let* ([raw (vector-ref lines (- ln 1))]
                 [m (#/^[ \t]*;;(?:([^;].*)|$)/ raw)])
            (if m
              (let* ([rest (or (m 1) "")]
                     [body (if (and (> (string-length rest) 0)
                                    (char=? (string-ref rest 0) #\space))
                             (substring rest 1 (string-length rest))
                             rest)])
                (loop (- ln 1) (cons body acc)))
              (finish acc))))))))

(define (clean-cproc-arg arg)
  (define (strip-type sym)
    (let* ([s (symbol->string sym)]
           [idx (string-contains s "::")])
      (if idx
        (string->symbol (substring s 0 idx))
        sym)))
  (cond
    [(keyword? arg) arg]
    [(symbol? arg) (strip-type arg)]
    [(pair? arg)
     (cond
       [(and (symbol? (car arg)) (pair? (cdr arg)) (eq? (cadr arg) '::))
        (if (and (pair? (cddr arg)) (pair? (cdddr arg)))
          (cons (car arg) (cdddr arg))
          (car arg))]
       [(symbol? (car arg))
        (cons (strip-type (car arg)) (cdr arg))]
       [else arg])]
    [else arg]))

(define (extract-class-init-forms slot-specs)
  (let1 tbl (make-hash-table 'eq?)
    (when (list? slot-specs)
      (for-each
       (^[spec]
         (when (pair? spec)
           (let ([sname (car spec)]
                 [opts (cdr spec)])
             (let loop ([rest opts])
               (when (and (pair? rest) (pair? (cdr rest)))
                 (if (eq? (car rest) :init-form)
                   (hash-table-put! tbl sname (cadr rest))
                   (loop (cddr rest))))))))
       slot-specs))
    tbl))

(define (parse-stub-forms form lines parent-start)
  (let loop ([rest (cdr form)] [prev parent-start] [acc '()])
    (if (not (pair? rest))
      (reverse acc)
      (let* ([sub (car rest)]
             [si (and (pair? sub) (pair-attribute-get sub 'source-info))]
             [sline (and (pair? si) (integer? (cadr si)) (cadr si))])
        (if (and (pair? sub) (eq? (car sub) 'define-cproc) (pair? (cdr sub)) (symbol? (cadr sub)))
          (let* ([cname (cadr sub)]
                 [raw-args (if (pair? (cddr sub)) (caddr sub) '())]
                 [args (if (list? raw-args) (map clean-cproc-arg raw-args) raw-args)]
                 [comment (extract-doc-comment lines sline prev)]
                 [entry (make-def-entry 'cproc cname (list cname) args comment '())])
            (loop (cdr rest) (or sline prev) (cons entry acc)))
          (loop (cdr rest) (or sline prev) acc))))))

(define (parse-source-file path)
  (let ([lines (list->vector (file->string-list path))])
    (call-with-input-file path
      (^[port]
        (let loop ([prev-end 0] [entries '()])
          (let ([form (read port)])
            (if (eof-object? form)
              (reverse entries)
              (let* ([si (and (pair? form) (pair-attribute-get form 'source-info))]
                     [start-line (and (pair? si) (integer? (cadr si)) (cadr si))]
                     [end-line (port-current-line port)]
                     [comment (extract-doc-comment lines start-line prev-end)]
                     [new-entries
                      (if (not (pair? form))
                        '()
                        (let ([head (car form)])
                          (cond
                            [(memq head '(define define-inline))
                             (let ([lhs (cadr form)]
                                   [rhs (and (pair? (cddr form)) (caddr form))])
                               (cond
                                 [(pair? lhs)
                                  (let ([nm (car lhs)]
                                        [formals (cdr lhs)])
                                    (list (make-def-entry 'proc nm (list nm) formals comment '())))]
                                 [(symbol? lhs)
                                  (cond
                                    [(and (pair? rhs) (eq? (car rhs) 'make-parameter))
                                     (list (make-def-entry 'param lhs (list lhs) '() comment '()))]
                                    [(and (pair? rhs) (memq (car rhs) '(lambda ^)))
                                     (list (make-def-entry 'proc lhs (list lhs) (cadr rhs) comment '()))]
                                    [(symbol? rhs)
                                     (list (make-def-entry 'alias lhs (list lhs) '() comment
                                                           (list (cons 'target rhs))))]
                                    [else
                                     (list (make-def-entry 'var lhs (list lhs) '() comment '()))])]
                                 [else '()]))]
                            [(eq? head 'define-constant)
                             (let ([nm (cadr form)])
                               (if (symbol? nm)
                                 (list (make-def-entry 'const nm (list nm) '() comment '()))
                                 '()))]
                            [(eq? head 'define-class)
                             (let ([nm (cadr form)]
                                   [slots (and (pair? (cdddr form)) (cadddr form))])
                               (if (symbol? nm)
                                 (list (make-def-entry 'class nm (list nm) '() comment
                                                       (list (cons 'init-forms (extract-class-init-forms slots)))))
                                 '()))]
                            [(eq? head 'define-syntax)
                             (let ([nm (cadr form)])
                               (if (symbol? nm)
                                 (list (make-def-entry 'macro nm (list nm) '() comment '()))
                                 '()))]
                            [(eq? head 'define-macro)
                             (let ([lhs (cadr form)])
                               (cond
                                 [(pair? lhs)
                                  (list (make-def-entry 'macro (car lhs) (list (car lhs)) (cdr lhs) comment '()))]
                                 [(symbol? lhs)
                                  (list (make-def-entry 'macro lhs (list lhs) '() comment '()))]
                                 [else '()]))]
                            [(eq? head 'define-condition-type)
                             (let* ([cname (list-ref form 1)]
                                    [super (list-ref form 2)]
                                    [pred (list-ref form 3)]
                                    [fspecs (drop form 4)]
                                    [fields (filter-map
                                             (^[fs] (and (pair? fs) (pair? (cdr fs))
                                                         (cons (car fs) (cadr fs))))
                                             fspecs)]
                                    [syms (filter symbol?
                                                  (append (list cname pred)
                                                          (map cdr fields)))])
                               (list (make-def-entry 'condition-type cname syms '() comment
                                                     (list (cons 'super super)
                                                           (cons 'pred pred)
                                                           (cons 'fields fields)))))]
                            [(eq? head 'define-record-type)
                             (let* ([rname (list-ref form 1)]
                                    [ctor-spec (list-ref form 2)]
                                    [pred (list-ref form 3)]
                                    [fspecs (drop form 4)]
                                    [ctor-name (cond [(pair? ctor-spec) (car ctor-spec)]
                                                     [(symbol? ctor-spec) ctor-spec]
                                                     [else #f])]
                                    [ctor-args (if (pair? ctor-spec) (cdr ctor-spec) '())]
                                    [fields (filter-map
                                             (^[fs]
                                               (and (pair? fs) (pair? (cdr fs))
                                                    (list (car fs)
                                                          (cadr fs)
                                                          (and (pair? (cddr fs)) (caddr fs)))))
                                             fspecs)]
                                    [syms (filter symbol?
                                                  (append (list rname ctor-name pred)
                                                          (append-map (^[f] (filter symbol? (cdr f))) fields)))])
                               (list (make-def-entry 'record-type rname syms '() comment
                                                     (list (cons 'ctor-name ctor-name)
                                                           (cons 'ctor-args ctor-args)
                                                           (cons 'pred pred)
                                                           (cons 'fields fields)))))]
                            [(eq? head 'define-generic)
                             (let ([nm (cadr form)])
                               (if (symbol? nm)
                                 (list (make-def-entry 'generic nm (list nm) '() comment
                                                       (list (cons 'specs '()))))
                                 '()))]
                            [(eq? head 'define-method)
                             (let ([nm (cadr form)]
                                   [spec (caddr form)])
                               (if (symbol? nm)
                                 (list (make-def-entry 'method nm (list nm) '() comment
                                                       (list (cons 'spec spec))))
                                 '()))]
                            [(eq? head 'inline-stub)
                             (parse-stub-forms form lines (or start-line prev-end))]
                            [else '()])))])
                (loop end-line (append (reverse new-entries) entries))))))))))

(define (merge-generic-entries raw-entries)
  ;; define-generic / define-method を同名 1 エントリへ集約する（初出位置を保持）
  (let ([generic-tbl (make-hash-table 'eq?)]
        [order '()])
    (for-each
     (^[e]
       (let ([k (def-entry-kind e)]
             [nm (def-entry-name e)])
         (cond
           [(memq k '(generic method))
            (let ([cur (hash-table-get generic-tbl nm #f)])
              (if (not cur)
                (let ([init-entry
                       (list nm
                             (def-entry-comment e)
                             (eq? k 'generic)
                             (if (eq? k 'method)
                               (list (cdr (assq 'spec (def-entry-extra e))))
                               '()))])
                  (hash-table-put! generic-tbl nm init-entry)
                  (push! order (cons 'generic-ref nm)))
                (begin
                  (when (and (eq? k 'generic) (not (list-ref cur 2)) (def-entry-comment e))
                    (set! (list-ref cur 1) (def-entry-comment e))
                    (set! (list-ref cur 2) #t))
                  (when (eq? k 'method)
                    (set! (list-ref cur 3)
                          (append (list-ref cur 3)
                                  (list (cdr (assq 'spec (def-entry-extra e)))))))))) ]
           [else
            (push! order (cons 'entry e))])))
     raw-entries)
    (map
     (^[item]
       (if (eq? (car item) 'entry)
         (cdr item)
         (let* ([g (hash-table-get generic-tbl (cdr item))]
                [nm (list-ref g 0)]
                [cmt (list-ref g 1)]
                [specs (list-ref g 3)])
           (make-def-entry 'generic nm (list nm) '() cmt (list (cons 'specs specs))))))
     (reverse order))))

;;; モジュール情報の収集と検証

(define (classify-value mod sym entry)
  (let ([val (global-variable-ref mod sym #f)])
    (cond
      [(or (eq? (def-entry-kind entry) 'macro)
           (is-a? val <syntax>)
           (is-a? val <macro>))
       "マクロ"]
      [(is-a? val <class>)
       "クラス"]
      [(procedure? val)
       "手続き"]
      [else
       "定数"])))

(define (format-slot-line sd init-forms)
  (let* ([sname (slot-definition-name sd)]
         [opts (slot-definition-options sd)]
         [kw (get-keyword :init-keyword opts #f)]
         [has-val? (not (eq? (get-keyword :init-value opts '%%no-init%%) '%%no-init%%))]
         [val (get-keyword :init-value opts #f)]
         [has-thunk? (not (eq? (get-keyword :init-thunk opts '%%no-init%%) '%%no-init%%))]
         [has-init-form? (and init-forms (hash-table-exists? init-forms sname))]
         [init-form (and has-init-form? (hash-table-get init-forms sname))]
         [details
          (filter
           identity
           (list (and kw (string-append "`:init-keyword` " (adoc-code (write-to-string kw))))
                 (cond
                   [has-val? (string-append "初期値 " (adoc-code (write-to-string val)))]
                   [(and has-thunk? has-init-form?)
                    (string-append "初期式 " (adoc-code (write-to-string init-form)))]
                   [has-thunk? "初期式あり（`:init-thunk`）"]
                   [else #f])))])
    (if (null? details)
      (string-append "** " (adoc-code (symbol->string sname)))
      (string-append "** " (adoc-code (symbol->string sname))
                     "（" (string-join details "、") "）"))))

(define (format-class-metadata mod cname init-forms)
  (let* ([cls (global-variable-ref mod cname)]
         [supers (remove (cut eq? <> '<object>)
                         (map class-name (class-direct-supers cls)))]
         [slots (class-direct-slots cls)]
         [super-str (if (null? supers)
                      "なし"
                      (string-join (map (^[s] (adoc-code (symbol->string s))) supers) "、"))]
         [head (list (string-append "* 種別: クラス（親クラス: " super-str "）"))])
    (if (null? slots)
      (append head (list "* スロット: なし（親クラスから継承のみ）"))
      (append head
              (list "* スロット:")
              (map (cut format-slot-line <> init-forms) slots)))))

(define (format-method-spec spec)
  (let1 parts
      (let loop ([rest spec] [acc '()])
        (cond
          [(null? rest) (reverse acc)]
          [(pair? rest)
           (let1 a (car rest)
             (loop (cdr rest)
                   (cons (if (pair? a) (write-to-string a) (x->string a)) acc)))]
          [else (reverse (cons (string-append ". " (x->string rest)) acc))]))
    (string-append "(" (string-join parts " ") ")")))

(define (render-entry mod slug entry exp-set)
  (let* ([kind (def-entry-kind entry)]
         [nm (def-entry-name entry)]
         [comment (escape-comment-for-adoc (def-entry-comment entry))]
         [extra (def-entry-extra entry)])
    (case kind
      [(proc cproc)
       (let ([anc (symbol->anchor slug nm)]
             [sig (format-formals nm (def-entry-formals entry))])
         (string-join
          (list (string-append "[[" anc "]]")
                (string-append "=== " (adoc-code sig))
                ""
                comment)
          "\n"))]
      [(param)
       (let ([anc (symbol->anchor slug nm)]
             [sig (string-append "(" (symbol->string nm) " [value])")])
         (string-join
          (list (string-append "[[" anc "]]")
                (string-append "=== " (adoc-code sig))
                ""
                "* 種別: パラメータ（`make-parameter`）"
                ""
                comment)
          "\n"))]
      [(alias)
       (let ([anc (symbol->anchor slug nm)]
             [target (cdr (assq 'target extra))]
             [kstr (classify-value mod nm entry)])
         (string-join
          (list (string-append "[[" anc "]]")
                (string-append "=== " (adoc-code (symbol->string nm)))
                ""
                (string-append "* 種別: " kstr "（" (adoc-code (symbol->string target)) " の別名）")
                ""
                comment)
          "\n"))]
      [(var const)
       (let ([anc (symbol->anchor slug nm)]
             [kstr (classify-value mod nm entry)])
         (string-join
          (list (string-append "[[" anc "]]")
                (string-append "=== " (adoc-code (symbol->string nm)))
                ""
                (string-append "* 種別: " kstr)
                ""
                comment)
          "\n"))]
      [(class)
       (let* ([anc (symbol->anchor slug nm)]
              [init-forms (cdr (assq 'init-forms extra))]
              [meta (format-class-metadata mod nm init-forms)])
         (string-join
          (append (list (string-append "[[" anc "]]")
                        (string-append "=== " (adoc-code (symbol->string nm)))
                        "")
                  meta
                  (list "" comment))
          "\n"))]
      [(macro)
       (let ([anc (symbol->anchor slug nm)])
         (string-join
          (list (string-append "[[" anc "]]")
                (string-append "=== " (adoc-code (symbol->string nm)))
                ""
                "* 種別: マクロ"
                ""
                comment)
          "\n"))]
      [(generic)
       (let* ([anc (symbol->anchor slug nm)]
              [specs (cdr (assq 'specs extra))]
              [spec-lines (map (^[sp] (string-append "** " (adoc-code (format-method-spec sp)))) specs)])
         (string-join
          (append (list (string-append "[[" anc "]]")
                        (string-append "=== " (adoc-code (symbol->string nm)))
                        ""
                        "* 種別: ジェネリック関数")
                  (if (null? spec-lines)
                    '()
                    (cons "* 定義済みメソッド:" spec-lines))
                  (list "" comment))
          "\n"))]
      [(condition-type)
       (let* ([super (cdr (assq 'super extra))]
              [pred (cdr (assq 'pred extra))]
              [fields (cdr (assq 'fields extra))]
              [head-anc (if (memq nm exp-set) (symbol->anchor slug nm) #f)]
              [meta
               (filter
                identity
                (append
                 (list (string-append "* 種別: コンディション型（親: "
                                      (adoc-code (symbol->string super)) "）"))
                 (list (and (symbol? pred) (memq pred exp-set)
                            (string-append "* 述語: [[" (symbol->anchor slug pred) "]]"
                                           (adoc-code (string-append "(" (symbol->string pred) " obj)")))))
                 (map (^[f]
                        (let ([fname (car f)]
                              [acc (cdr f)])
                          (and (symbol? acc) (memq acc exp-set)
                               (string-append "* アクセサ: [[" (symbol->anchor slug acc) "]]"
                                              (adoc-code (string-append "(" (symbol->string acc) " condition)"))
                                              "（フィールド: " (adoc-code (symbol->string fname)) "）"))))
                      fields)))])
         (string-join
          (append (if head-anc (list (string-append "[[" head-anc "]]")) '())
                  (list (string-append "=== " (adoc-code (symbol->string nm)))
                        "")
                  meta
                  (list "" comment))
          "\n"))]
      [(record-type)
       (let* ([ctor-name (cdr (assq 'ctor-name extra))]
              [ctor-args (cdr (assq 'ctor-args extra))]
              [pred (cdr (assq 'pred extra))]
              [fields (cdr (assq 'fields extra))]
              [head-anc (if (memq nm exp-set) (symbol->anchor slug nm) #f)]
              [meta
               (filter
                identity
                (append
                 (list "* 種別: レコード型")
                 (list (and (symbol? ctor-name) (memq ctor-name exp-set)
                            (string-append "* コンストラクタ: [[" (symbol->anchor slug ctor-name) "]]"
                                           (adoc-code (format-formals ctor-name ctor-args)))))
                 (list (and (symbol? pred) (memq pred exp-set)
                            (string-append "* 述語: [[" (symbol->anchor slug pred) "]]"
                                           (adoc-code (string-append "(" (symbol->string pred) " obj)")))))
                 (append-map
                  (^[f]
                    (let ([fname (list-ref f 0)]
                          [acc (list-ref f 1)]
                          [mut (list-ref f 2)])
                      (filter
                       identity
                       (list (and (symbol? acc) (memq acc exp-set)
                                  (string-append "* アクセサ: [[" (symbol->anchor slug acc) "]]"
                                                 (adoc-code (string-append "(" (symbol->string acc) " record)"))
                                                 "（フィールド: " (adoc-code (symbol->string fname)) "）"))
                             (and (symbol? mut) (memq mut exp-set)
                                  (string-append "* 変更子: [[" (symbol->anchor slug mut) "]]"
                                                 (adoc-code (string-append "(" (symbol->string mut) " record value)"))
                                                 "（フィールド: " (adoc-code (symbol->string fname)) "）"))))))
                  fields)))])
         (string-join
          (append (if head-anc (list (string-append "[[" head-anc "]]")) '())
                  (list (string-append "=== " (adoc-code (symbol->string nm)) "（レコード型）")
                        "")
                  meta
                  (list "" comment))
          "\n"))]
      [else
       (error "unsupported entry kind" kind)])))

(define (extract-adoc-summary adoc-path module-name)
  (let* ([lines (file->string-list adoc-path)]
         [first-line (if (null? lines) "" (car lines))]
         [title (if (string-prefix? "= " first-line)
                  (string-trim-both (string-drop first-line 2))
                  (string-trim-both first-line))]
         [mod-prefix (string-append "`" (symbol->string module-name) "` の")])
    (if (string-prefix? mod-prefix title)
      (string-trim-both (string-drop title (string-length mod-prefix)))
      title)))

;;; マーカー置換

(define (replace-marker-block text begin-marker end-marker new-body path)
  (let* ([lines (string-split text #\newline)]
         ;; 末尾改行由来の最終空要素を扱う
         [has-trailing-nl? (and (not (string-null? text))
                                (char=? (string-ref text (- (string-length text) 1)) #\newline))]
         [core-lines (if has-trailing-nl? (drop-right lines 1) lines)]
         [begin-idxs (filter-map (^[l i] (and (string=? l begin-marker) i))
                                 core-lines (iota (length core-lines)))]
         [end-idxs (filter-map (^[l i] (and (string=? l end-marker) i))
                               core-lines (iota (length core-lines)))])
    (cond
      [(not (= (length begin-idxs) 1))
       (values #f (format "~a: marker ~s must appear exactly once (found ~a)"
                          path begin-marker (length begin-idxs)))]
      [(not (= (length end-idxs) 1))
       (values #f (format "~a: marker ~s must appear exactly once (found ~a)"
                          path end-marker (length end-idxs)))]
      [(>= (car begin-idxs) (car end-idxs))
       (values #f (format "~a: marker ~s appears after ~s"
                          path begin-marker end-marker))]
      [else
       (let* ([bi (car begin-idxs)]
              [ei (car end-idxs)]
              [before (take core-lines (+ bi 1))]
              [after (drop core-lines ei)]
              [body-lines (if (string-null? new-body)
                            '()
                            (string-split new-body #\newline))]
              [result-lines (append before body-lines after)])
         (values (string-append (string-join result-lines "\n") "\n") #f))])))

;;; モジュール処理と索引生成

(define (process-module srcdir mod-spec errors)
  (let* ([mname (list-ref mod-spec 0)]
         [slug (list-ref mod-spec 1)]
         [scm-rel (list-ref mod-spec 2)]
         [adoc-rel (list-ref mod-spec 3)]
         [scm-path (build-path srcdir scm-rel)]
         [adoc-path (build-path srcdir adoc-rel)])
    (unless (file-exists? adoc-path)
      (set! (car errors)
            (cons (format "~a: missing module documentation file ~a" mname adoc-rel)
                  (car errors))))
    ;; モジュールロード
    (eval `(use ,mname) (interaction-environment))
    (let* ([mod (find-module mname)]
           [exps (module-exports mod)]
           [raw-entries (parse-source-file scm-path)]
           [stub-entries
            (if (eq? mname 'sxmml.native)
              (let ([lib-dir (build-path srcdir "src" "lib")])
                (append-map
                 (^[fname] (parse-source-file (build-path lib-dir fname)))
                 (filter (^[fname] (and (string-prefix? "sxmml_" fname)
                                        (string-suffix? "lib.scm" fname)))
                         (scm-files-in lib-dir))))
              '())]
           [entries (merge-generic-entries (append raw-entries stub-entries))]
           [selected (filter (^[e] (any (cut memq <> exps) (def-entry-symbols e))) entries)]
           [covered (make-hash-table 'eq?)]
           [anchor-seen (make-hash-table 'equal?)]
           [index-rows '()])
      ;; 公開シンボルの網羅性・コメント必須・アンカー一意性検査
      (for-each
       (^[e]
         (let ([exp-syms (filter (cut memq <> exps) (def-entry-symbols e))])
           (unless (def-entry-comment e)
             (set! (car errors)
                   (cons (format "~a (~a): missing ;; doc comment for exported definition ~a"
                                 mname scm-rel (def-entry-name e))
                         (car errors))))
           (for-each
            (^[sym]
              (hash-table-put! covered sym #t)
              (let ([anc (symbol->anchor slug sym)]
                    [kstr (classify-value mod sym e)])
                (when (hash-table-exists? anchor-seen anc)
                  (set! (car errors)
                        (cons (format "~a: anchor collision ~a for ~a and ~a"
                                      mname anc (hash-table-get anchor-seen anc) sym)
                              (car errors))))
                (hash-table-put! anchor-seen anc sym)
                (push! index-rows (list sym mname kstr slug anc))))
            exp-syms)))
       selected)
      (for-each
       (^[sym]
         (unless (hash-table-exists? covered sym)
           (set! (car errors)
                 (cons (format "~a (~a): exported symbol ~a has no matching definition form"
                               mname scm-rel sym)
                       (car errors)))))
       (sort exps (^[a b] (string<? (symbol->string a) (symbol->string b)))))
      (let* ([rendered-entries
              (if (null? (car errors))
                (map (cut render-entry mod slug <> exps) selected)
                '())]
             [api-body
              (if (null? rendered-entries)
                "== 公開 API\n\n公開定義はありません。"
                (string-append "== 公開 API\n\n"
                               (string-join rendered-entries "\n\n")))]
             [summary (if (file-exists? adoc-path)
                        (extract-adoc-summary adoc-path mname)
                        "")])
        (list mname slug adoc-rel adoc-path api-body summary (reverse index-rows))))))

(define (render-index-body mod-results)
  (let* ([all-rows (append-map (cut list-ref <> 6) mod-results)]
         [sorted-rows
          (sort all-rows
                (^[a b]
                  (let ([sa (symbol->string (car a))]
                        [sb (symbol->string (car b))])
                    (if (string=? sa sb)
                      (string<? (symbol->string (cadr a)) (symbol->string (cadr b)))
                      (string<? sa sb)))))]
         [proc-count (count (^[r] (string=? (list-ref r 2) "手続き")) all-rows)]
         [class-count (count (^[r] (string=? (list-ref r 2) "クラス")) all-rows)]
         [macro-count (count (^[r] (string=? (list-ref r 2) "マクロ")) all-rows)]
         [const-count (count (^[r] (string=? (list-ref r 2) "定数")) all-rows)]
         [total-count (length all-rows)]
         [count-parts
          (filter
           identity
           (list (format "手続き ~a 件" proc-count)
                 (format "クラス ~a 件" class-count)
                 (format "マクロ ~a 件" macro-count)
                 (and (> const-count 0) (format "定数 ~a 件" const-count))))]
         [summary-line
          (format "全 ~a モジュールの公開定義（~a、合計 ~a 件）を掲載します。"
                  (length mod-results)
                  (string-join count-parts "、")
                  total-count)]
         [toc-rows
          (map (^[mr]
                 (let ([mname (list-ref mr 0)]
                       [slug (list-ref mr 1)]
                       [summary (list-ref mr 5)]
                       [cnt (length (list-ref mr 6))])
                   (format "|xref:~a.adoc[`~a`] |~a |~a"
                           slug mname (adoc-table-cell summary) cnt)))
               mod-results)]
         [idx-rows
          (map (^[r]
                 (let ([sym (list-ref r 0)]
                       [mname (list-ref r 1)]
                       [kstr (list-ref r 2)]
                       [slug (list-ref r 3)]
                       [anc (list-ref r 4)])
                   (format "|~a |`~a` |~a |xref:~a.adoc#~a[項目へ]"
                           (adoc-table-cell (adoc-code (symbol->string sym)))
                           mname
                           kstr
                           slug
                           anc)))
               sorted-rows)])
    (string-join
     (append
      (list summary-line
            ""
            "== モジュール別目次"
            ""
            "[cols=\"2,3,1\",options=\"header\"]"
            "|==="
            "|モジュール |内容 |公開項目数")
      toc-rows
      (list "|==="
            ""
            "== 名前順索引"
            ""
            "[cols=\"2,2,1,1\",options=\"header\"]"
            "|==="
            "|名前 |定義モジュール |種類 |本文")
      idx-rows
      (list "|==="))
     "\n")))

(define (main args)
  (let ([srcdir "."]
        [check-only? #f]
        [show-help? #f])
    (let ([rest
           (guard (e [else
                      (format (current-error-port) "error: ~a~%" (condition-message e))
                      (usage (current-error-port))
                      (exit 2)])
             (parse-options (cdr args)
               (["srcdir=s" (s) (set! srcdir s)]
                ["check" () (set! check-only? #t)]
                ["h|help" () (set! show-help? #t)]
                [else (opt . _)
                      (format (current-error-port) "error: unknown option: ~a~%" opt)
                      (usage (current-error-port))
                      (exit 2)])))])
      (when show-help?
        (usage (current-output-port))
        (exit 0))
      (unless (null? rest)
        (format (current-error-port) "error: unexpected arguments: ~s~%" rest)
        (usage (current-error-port))
        (exit 2))
      (let* ([abs-srcdir (sys-normalize-pathname srcdir :absolute #t :canonicalize #t)]
             [modules (discover-modules abs-srcdir)]
             [index-path (build-path abs-srcdir "doc" "internal-reference" "index.adoc")]
             [errors (list '())])
        (when (null? modules)
          (format (current-error-port) "error: no modules found under ~a~%" abs-srcdir)
          (exit 1))
        (unless (member abs-srcdir *load-path*)
          (set! *load-path* (cons abs-srcdir *load-path*)))
        (let* ([mod-results (map (cut process-module abs-srcdir <> errors) modules)]
               [err-list (reverse (car errors))])
          (unless (null? err-list)
            (for-each (^[msg] (format (current-error-port) "error: ~a~%" msg)) err-list)
            (exit 1))
          (let ([targets '()]
                [marker-errors '()])
            (for-each
             (^[mr]
               (let* ([adoc-rel (list-ref mr 2)]
                      [adoc-path (list-ref mr 3)]
                      [api-body (list-ref mr 4)]
                      [orig (file->string adoc-path)])
                 (receive (updated err)
                     (replace-marker-block orig *api-begin-marker* *api-end-marker*
                                           api-body adoc-rel)
                   (if err
                     (push! marker-errors err)
                     (push! targets (list adoc-rel adoc-path orig updated))))))
             mod-results)
            (if (not (file-exists? index-path))
              (push! marker-errors "doc/internal-reference/index.adoc: file not found")
              (let ([orig (file->string index-path)]
                    [idx-body (render-index-body mod-results)])
                (receive (updated err)
                    (replace-marker-block orig *index-begin-marker* *index-end-marker*
                                          idx-body "doc/internal-reference/index.adoc")
                  (if err
                    (push! marker-errors err)
                    (push! targets (list "doc/internal-reference/index.adoc"
                                         index-path orig updated))))))
            (unless (null? marker-errors)
              (for-each (^[msg] (format (current-error-port) "error: ~a~%" msg))
                        (reverse marker-errors))
              (exit 1))
            (let ([changed (filter (^[t] (not (string=? (list-ref t 2) (list-ref t 3))))
                                   (reverse targets))])
              (cond
                [check-only?
                 (if (null? changed)
                   (exit 0)
                   (begin
                     (format (current-error-port)
                             "error: internal reference is out of date (~a file(s) differ):~%"
                             (length changed))
                     (for-each (^[t] (format (current-error-port) "  ~a~%" (car t))) changed)
                     (exit 1)))]
                [else
                 (for-each
                  (^[t]
                    (with-output-to-file (list-ref t 1)
                      (^[] (display (list-ref t 3)))))
                  changed)
                 (format (current-output-port)
                         "Updated ~a file(s) (checked ~a file(s)).~%"
                         (length changed) (length targets))
                 (exit 0)]))))))))
