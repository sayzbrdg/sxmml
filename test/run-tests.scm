#!/usr/bin/env gosh
;;;
;;; sxmml テスト実行ランナー
;;;
;;; 規約:
;;;   - $(srcdir)/test/test-*.scm を自動検出する（test-helpers.scm を先頭、残りは辞書順）。
;;;   - テスト用補助モジュールおよび本ファイル自身は test- 接頭辞を付けず自動除外する。
;;;   - $(srcdir)/tools/test-measure-optimize.scm が存在するときだけ末尾に追加する。
;;;

(use file.util)
(use gauche.parseopt)
(use gauche.process)
(use srfi.1)
(use srfi.13)

(define (usage port)
  (for-each
   (^[line] (display line port) (newline port))
   '("Usage: gosh test/run-tests.scm [OPTIONS] [TEST ...]"
     ""
     "Options:"
     "  --srcdir=DIR        ソースルートディレクトリ（既定: .）"
     "  --gosh=PATH         テスト実行に使う gosh（既定: 起動中の gosh）"
     "  --log=FILE          各テストの標準出力を書き出すログファイル"
     "  --fail-fast         最初の失敗スイートで停止する"
     "  --list              実行対象の Scheme テスト一覧を表示して終了する"
     "  --emacs             Emacs ERT テスト (test/test-sxmml-mode.el) を実行する"
     "  --emacs-bin=PATH    Emacs 実行ファイル（既定: 環境変数 EMACS または emacs）"
     "  -h, --help          このヘルプを表示して終了する"
     ""
     "TEST には相対パス・絶対パス・ファイル名・拡張子なし・test- 省略のいずれかを指定できる。")))

(define (default-gosh)
  (let1 cmd (os-command-line)
    (if (and (pair? cmd) (string? (car cmd)) (not (string-null? (car cmd))))
      (car cmd)
      "gosh")))

(define (executable-regular-file? path)
  (and (file-is-regular? path) (file-is-executable? path)))

(define (canonical-path path)
  (or (guard (e [else #f]) (sys-realpath path))
      (sys-normalize-pathname path :absolute #t :canonicalize #t)))

(define (discover-scheme-tests srcdir)
  (let* ([test-dir (build-path srcdir "test")]
         [names (if (file-is-directory? test-dir)
                  (filter (^[name]
                            (and (string-prefix? "test-" name)
                                 (string-suffix? ".scm" name)
                                 (file-is-regular? (build-path test-dir name))))
                          (directory-list test-dir :children? #t))
                  '())]
         [has-helpers? (member "test-helpers.scm" names)]
         [others (sort (remove (^[n] (string=? n "test-helpers.scm")) names) string<?)]
         [ordered (if has-helpers? (cons "test-helpers.scm" others) others)]
         [entries (map (^[name]
                         (cons (string-append "test/" name)
                               (build-path test-dir name)))
                       ordered)]
         [tools-test (build-path srcdir "tools" "test-measure-optimize.scm")])
    (if (file-is-regular? tools-test)
      (append entries (list (cons "tools/test-measure-optimize.scm" tools-test)))
      entries)))

(define (strip-leading-dot-slash s)
  (if (string-prefix? "./" s)
    (strip-leading-dot-slash (string-drop s 2))
    s))

(define (entry-matches? entry arg)
  (let* ([rel (car entry)]
         [full (cdr entry)]
         [base (sys-basename rel)]
         [stem (if (string-suffix? ".scm" base) (string-drop-right base 4) base)]
         [short (and (string-prefix? "test-" stem) (string-drop stem 5))]
         [norm (strip-leading-dot-slash arg)])
    (or (string=? norm rel)
        (string=? norm base)
        (string=? norm stem)
        (and short (string=? norm short))
        (and (not (string-null? arg))
             (file-exists? arg)
             (string=? (canonical-path arg)
                       (canonical-path full))))))

(define (select-tests discovered filters)
  (if (null? filters)
    discovered
    (let loop ([rest filters] [acc '()])
      (if (null? rest)
        (reverse acc)
        (let* ([arg (car rest)]
               [matched (find (^[e] (entry-matches? e arg)) discovered)])
          (unless matched
            (format (current-error-port) "error: unknown test target: ~a~%" arg)
            (exit 2))
          (loop (cdr rest)
                (if (any (^[e] (string=? (car e) (car matched))) acc)
                  acc
                  (cons matched acc))))))))

(define (non-empty-env name)
  (let1 v (sys-getenv name)
    (and v (not (string-null? v)) v)))

(define (prepare-scheme-env!)
  (unless (non-empty-env "SXMML_SXLC")
    (cond [(executable-regular-file? (build-path "build" "sxlc"))
           (sys-setenv "SXMML_SXLC"
                       (sys-normalize-pathname (build-path "build" "sxlc")
                                               :absolute #t :canonicalize #t)
                       #t)]
          [(executable-regular-file? "sxlc")
           (sys-setenv "SXMML_SXLC"
                       (sys-normalize-pathname "sxlc" :absolute #t :canonicalize #t)
                       #t)]))
  (unless (non-empty-env "GAUCHE_DYNLOAD_PATH")
    (cond [(file-is-directory? "build")
           (sys-setenv "GAUCHE_DYNLOAD_PATH"
                       (sys-normalize-pathname "build" :absolute #t :canonicalize #t)
                       #t)]
          [(any (^[f] (string-prefix? "sxmml_native." f))
                (directory-list "." :children? #t))
           (sys-setenv "GAUCHE_DYNLOAD_PATH" (current-directory) #t)])))

(define (resolve-command cmd)
  (and (string? cmd)
       (not (string-null? cmd))
       (if (string-scan cmd "/")
         (and (executable-regular-file? cmd) cmd)
         (find-file-in-paths cmd :pred executable-regular-file?))))

(define (exit-code-of raw-status)
  (if (sys-wait-exited? raw-status)
    (sys-wait-exit-status raw-status)
    #f))

(define (run-one-scheme-test gosh srcdir full log-port)
  (let1 cmd (list gosh "-I." (string-append "-I" srcdir) full)
    (if log-port
      (let* ([p (run-process cmd :output :pipe)]
             [out (process-output p)])
        (unwind-protect
            (begin
              (copy-port out log-port)
              (flush log-port))
          (close-input-port out)
          (process-wait p))
        (process-exit-status p))
      (let1 p (run-process cmd :wait #t)
        (process-exit-status p)))))

(define (run-scheme-tests srcdir gosh log-path fail-fast? targets)
  (prepare-scheme-env!)
  (let ([total (length targets)]
        [passed 0]
        [failures '()])
    (define (run-loop log-port)
      (let loop ([rest targets])
        (unless (null? rest)
          (let* ([entry (car rest)]
                 [rel (car entry)]
                 [full (cdr entry)]
                 [raw (run-one-scheme-test gosh srcdir full log-port)]
                 [code (exit-code-of raw)])
            (if (and code (zero? code))
              (begin
                (inc! passed)
                (loop (cdr rest)))
              (begin
                (push! failures (cons rel raw))
                (unless fail-fast?
                  (loop (cdr rest)))))))))
    (if log-path
      (call-with-output-file log-path run-loop :if-exists :supersede)
      (run-loop #f))
    (let1 failed (length failures)
      (if (zero? failed)
        (begin
          (format (current-error-port) "Summary: ~d/~d passed.~%" passed total)
          0)
        (begin
          (format (current-error-port) "Summary: ~d/~d passed, ~d failed:~%"
                  passed total failed)
          (for-each (^[f]
                      (let ([rel (car f)] [raw (cdr f)])
                        (cond [(sys-wait-exited? raw)
                               (format (current-error-port) "  - ~a (exit status ~d)~%"
                                       rel (sys-wait-exit-status raw))]
                              [(sys-wait-signaled? raw)
                               (format (current-error-port) "  - ~a (signal ~d)~%"
                                       rel (sys-wait-termsig raw))]
                              [else
                               (format (current-error-port) "  - ~a (status ~d)~%"
                                       rel raw)])))
                    (reverse failures))
          1)))))

(define (run-emacs-tests srcdir emacs-bin)
  (let* ([elisp-dir (build-path srcdir "emacs")]
         [test-file (build-path srcdir "test" "test-sxmml-mode.el")])
    (unless (file-is-regular? test-file)
      (format (current-error-port) "error: Emacs test file not found: ~a~%" test-file)
      (exit 1))
    (let1 resolved (resolve-command emacs-bin)
      (unless resolved
        (format (current-error-port) "error: emacs command not found: ~a~%" emacs-bin)
        (exit 1))
      (let* ([cmd (list resolved "-Q" "--batch"
                        "-L" elisp-dir
                        "-l" test-file
                        "-f" "ert-run-tests-batch-and-exit")]
             [p (run-process cmd :wait #t)]
             [raw (process-exit-status p)]
             [code (exit-code-of raw)])
        (if code code 1)))))

(define (main args)
  (guard (e [(<parseopt-error> e)
             (format (current-error-port) "error: ~a~%" (condition-message e))
             (usage (current-error-port))
             (exit 2)])
    (let-args (cdr args)
        ([srcdir    "srcdir=s" "."]
         [gosh      "gosh=s" (default-gosh)]
         [log-path  "log=s" #f]
         [fail-fast "fail-fast" #f]
         [list-only "list" #f]
         [emacs?    "emacs" #f]
         [emacs-bin "emacs-bin=s" (or (non-empty-env "EMACS") "emacs")]
         [help?     "h|help" #f]
         [else (opt . _)
               (format (current-error-port) "error: unknown option: ~a~%" opt)
               (usage (current-error-port))
               (exit 2)]
         . rest)
      (when help?
        (usage (current-output-port))
        (exit 0))
      (cond
        [emacs?
         (unless (null? rest)
           (format (current-error-port) "error: --emacs does not take test name arguments~%")
           (exit 2))
         (exit (run-emacs-tests srcdir emacs-bin))]
        [else
         (let* ([discovered (discover-scheme-tests srcdir)]
                [targets (select-tests discovered rest)])
           (when list-only
             (for-each (^[e] (display (car e)) (newline)) targets)
             (exit 0))
           (when (null? targets)
             (format (current-error-port) "error: no test files found under ~a~%" srcdir)
             (exit 1))
           (exit (run-scheme-tests srcdir gosh log-path fail-fast targets)))]))))
