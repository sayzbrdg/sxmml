;;;
;;; sxlcの検査
;;;

(use gauche.test)
(use srfi.13)

(test-start "sxlc")
(use sxmml)
(use sxmml.form)
(use sxmml.backend.pmd)
(use sxmml.backend.pmd-binary)
(use gauche.uvector)
(use gauche.process)
(use file.util)
(use test.helpers)

(let* ([sxlc-command (make-test-sxlc-command)]
       [workdir (sys-mkdtemp (build-path (temporary-directory) "sxmml-test"))])
  ;; name.sxl に forms を書き出し、options を付けて sxlc を実行して出力行を返す
  (define (run-sxlc name forms . options)
    (let1 source (build-path workdir #"~|name|.sxl")
      (with-output-to-file source (^[] (for-each write forms)))
      (process-output->string-list
       `(,@sxlc-command ,@options ,source)
       :error :merge)))
  (define (generated-mode-line name)
    (find #/^;; mode:/ (file->string-list (build-path workdir #"~|name|.mml")
                                          :encoding "shift_jis")))
  ;; sxlc の出力行から、Translate に表示した出力先、-c の後処理に渡った名前、
  ;; filename メタデータの警告の有無を取り出す
  (define (output-report lines)
    (list (and-let1 m (any #/^Translate: .* => (.*)$/ lines) (m 1))
          (and-let1 m (any #/^<(.*)>$/ lines) (m 1))
          (boolean (find #/^warning: metadata 'filename'/ lines))))
  ;; name.sxl を PMD モードで変換し、-c で生成名を表示させて output-report を返す
  (define (run-output-check name forms . options)
    (output-report
     (apply run-sxlc name forms "-m" "pmd" "-c" "printf '<%s>\\n'" options)))
  (define (work-file name) (build-path workdir name))
  ;; name.sxl に text を書いて返す
  (define (source-output name text)
    (rlet1 source (work-file #"~|name|.sxl")
      (with-output-to-file source (^[] (display text)))))
  ;; args を付けて sxlc を実行し、終了値と標準エラー出力の行のリストを返す
  (define (sxlc-status . args)
    (let* ([err (work-file "status.err")]
           [p (run-process `(,@sxlc-command ,@args)
                           :output :null :error err :wait #t)])
      (list (sys-wait-exit-status (process-exit-status p)) (file->string-list err))))
  ;; prefix のコマンドを前に付けて args で sxlc を実行し、終了値と、標準出力と
  ;; 標準エラー出力の行のリストを返す。出力は復号できないバイト列もそのまま読む
  (define (sxlc-run prefix . args)
    (let* ([status 0]
           [lines (process-output->string-list
                   `(,@prefix ,@sxlc-command ,@args)
                   :error :merge
                   :on-abnormal-exit (^p (set! status (process-exit-status p))))])
      (list (sys-wait-exit-status status) lines)))
  ;; sxlc-status の結果から、終了値と、pattern に一致する標準エラー出力の行の有無を返す
  (define (status-and-message result pattern)
    (list (car result) (boolean (any pattern (cadr result)))))
  (define (status-with-location result pattern location)
    (list (car result) (boolean (any pattern (cadr result)))
          (and (= (length (cadr result)) 1)
               (string-prefix? #"sxlc: error: ~|location|: " (caadr result)))))
  (define (command-report command args)
    (let* ([out (work-file "report.out")] [err (work-file "report.err")]
           [p (run-process `(,@command ,@args) :output out :error err :wait #t)])
      (list (sys-wait-exit-status (process-exit-status p))
            (file->string-list out) (file->string-list err))))
  (define (sxlc-report . args)
    (command-report sxlc-command args))
  (define (option-output source report)
    (let1 output (path-swap-extension source "mml")
      (list (car report)
            (and (file-exists? output)
                 (find #/^G / (file->string-list output :encoding "cp932")))
            (find #/^Track (soft|hard):/ (cadr report))
            (caddr report))))
  (unwind-protect
      (begin
        ;; モード初期設定から設定値を使い、実際のトラック構成と生成物を変える。
        (let* ([setup (source-output "options-setup"
                        "(use sxmml)\n(use sxmml.backend.pmd)\n(use sxmml.backend.pmd-source)\n(sxmml-mode-register!\n (make <sxmml-mode> :name 'test-options\n   :setup (lambda ()\n            (sxmml-pmd-setup!)\n            (sxmml-track-rename! 'G (sxmml-option-get 'variant)))\n   :backend (slot-ref (sxmml-mode-find 'pmd) 'backend)\n   :output-extension \"mml\"))\n")]
               [source (source-output "options-mode"
                         "(case (sxmml-option-get 'variant)\n [(soft) (mml soft \"c8\")]\n [(hard) (mml hard \"d8\")])\n")]
               [command (append (drop-right sxlc-command 1)
                                (list "-l" setup (last sxlc-command)))])
          (test* "-Dを-mより前に指定し、初期設定とソースで利用する"
                 '(0 "G l%12o4c" "Track soft: total: 12" ())
                 (option-output source
                   (command-report command (list "-D" "variant" "soft" "-m" "test-options" source))))
          (test* "--defineを-mより後に指定し、同じソースから別の内容を生成する"
                 '(0 "G l%12o4d" "Track hard: total: 12" ())
                 (option-output source
                   (command-report command (list "-m" "test-options" "--define" "variant" "hard" source)))))
        (let* ([body "(mml G (case (sxmml-option-get 'variant) [(soft) \"c8\"] [(hard) \"d8\"]))\n"]
               [source (source-output "options-last" body)]
               [override (source-output "options-override"
                           (string-append "(sxmml-option-set! 'variant 'soft)\n" body))]
               [gain (source-output "options-gain" "(mml G \"v\" (sxmml-option-get 'gain) \"c8\")\n")])
          (test* "同じ設定名のCLI指定は最後の値を使う" '(0 "G l%12o4d")
                 (take (option-output source
                         (sxlc-report "-m" "pmd" "-D" "variant" "soft" "-D" "variant" "hard" source)) 2))
          (test* "ソースからCLIの設定値を変更できる" '(0 "G l%12o4c")
                 (take (option-output override
                         (sxlc-report "-m" "pmd" "-D" "variant" "hard" override)) 2))
          (test* "-Dの値はGaucheの規約どおり先頭のデータを読む" '(0 #t)
                 (let1 r (option-output gain (sxlc-report "-m" "pmd" "-D" "gain" "9 10" gain))
                   (list (car r) (boolean (and (cadr r) (string-scan (cadr r) "v9")))))))
        (dolist [c `(("-Dの値が不足していれば使用法の誤り"
                       ("-D" "gain") ,#/running out the arguments/)
                      ("-Dの値を読めなければ使用法の誤り"
                       ("-D" "gain" "(") ,#/not valid sexp/))]
          (test* (car c) '(2 #t #t)
                 (let1 r (apply sxlc-report (cadr c))
                   (list (car r) (boolean (any (caddr c) (caddr r)))
                         (boolean (any #/^Usage:/ (cadr r)))))))
        (let1 source (source-output "jobs" "(sxmml-mode-register! (make <sxmml-mode> :name 'jobs :backend (lambda (out) (print (list 'jobs (slot-ref out 'jobs))) (make <sxmml-output-result> :output #f :track-names '())))) (sxmml-mode jobs)")
          (define (reported args expected)
            (let1 report (apply sxlc-report (append args (list source)))
              (and (= (car report) 0) (member (format #f "(jobs ~a)" expected) (cadr report)) #t)))
          (test* "利用可能CPU数で自動設定" #t
                 (reported '() (min 4 (max 1 (quotient (sys-available-processors) 2)))))
          (test* "明示した並列上限" #t (reported '("--jobs" "8") 8))
          (test* "圧縮しなくても不正な上限は使用法エラー" '(2 #t)
                 (status-and-message (sxlc-status "-O" "0" "-j" "0" source) #/jobs must be a positive integer/)))
        (let* ([source (source-output "fileless"
                         "(sxmml-mode-register! (make <sxmml-mode> :name 'test-fileless :backend (lambda (out) (format #t \"request: ~s\\n\" (slot-ref out 'optimize)) (make <sxmml-output-result> :output #f :track-names '(lead)))))\n(sxmml-mode test-fileless)\n(define-track (lead unused))\n(mml lead \"c8\")\n(mml unused \"c4\")\n")]
               [r (sxlc-report "-O" "3" "-c" "false" source)])
          (test* "C01 採用したトラックだけを表示する" '(#t #f)
                 (map (^[pattern] (boolean (any pattern (cadr r))))
                      (list #/^Track lead: total: 12$/ #/^Track unused:/)))
          (test* "C02 ファイルなしの結果ではTranslateと後処理を省いて成功する"
                 '(0 #f #f)
                 (list (car r) (boolean (any #/^Translate:/ (cadr r)))
                       (boolean (any #/^Post process:/ (cadr r)))))
          (test* "C04 最適化の整数要求をそのまま渡す" #t
                 (boolean (member "request: 3" (cadr r)))))
        (let* ([actual (work-file "actual ; output.bin")]
               [forms `((sxmml-mode-register!
                         (make <sxmml-mode> :name 'test-actual
                           :backend (lambda (out)
                                      (with-output-to-file ,actual (lambda () (display "data")))
                                      (make <sxmml-output-result> :output ,actual :track-names '()))))
                        (sxmml-mode test-actual))]
               [source (source-output "actual-result" (with-output-to-string (^[] (for-each write forms))))]
               [r (sxlc-report "-o" (work-file "requested.bin") "-c" "printf '<%s>\\n'" source)])
          (let* ([source (source-output "fmp" "(define-track lead :sound-source 'ssg) (mml lead \"c8\")")]
               [path (work-file "fmp.mwi")] [override (work-file "override.dat")])
          (test* "FMP7の既定出力と採用トラック" (list 0 #t '("Track lead: total: 12"))
                 (let1 result (sxlc-report "-m" "fmp7" source)
                   (list (car result) (file-exists? path) (filter #/^Track / (cadr result)))))
          (test* "FMP7の-oには拡張子を付加しない" '(0 #t)
                 (list (car (sxlc-report "-m" "fmp7" "-o" override source)) (file-exists? override))))
        (test* "C03 実際の出力先を表示し、後処理へ一引数で渡す" (list 0 actual actual)
                 (cons (car r) (take (output-report (cadr r)) 2))))
        (let* ([op0 "(0 0 0 0 0 0 0 0 0)"]
               [defs #"(define-opn-voice TONE (0 0) ~op0 ~op0 ~op0 ~op0)\n(define-lfo MOD triangle (list 1 2 3 4))\n(define-envelope ENV default (list 1 2 3 4))\n(define-metadata TITLE \"name test\")\n(define-track A)\n"]
               [normal (source-output "names-comparison" #"~defs(mml A \"@{TONE}M{MOD A}E{ENV}c8\")\n")]
               [normal-out (work-file "names-normal.mml")]
               [generated-out (work-file "names-generated.mml")]
               [a (sxlc-status "-m" "pmd" "-o" normal-out normal)]
               [generated (source-output "names-comparison"
                            #"(define-syntax generated-defs (syntax-rules () [(_) (begin ~defs)]))\n(generated-defs)\n(mml A \"@{TONE}M{MOD A}E{ENV}c8\")\n")]
               [b (sxlc-status "-m" "pmd" "-o" generated-out generated)])
          (test* "利用者マクロの定義をMMLから参照して通常の記述と同じ内容を生成する"
                 '(0 0 () () #t)
                 (list (car a) (car b) (cadr a) (cadr b)
                       (and (file-exists? normal-out) (file-exists? generated-out)
                            (equal? (file->string normal-out :encoding "shift_jis")
                                    (file->string generated-out :encoding "shift_jis"))))))
        (let* ([source (source-output "numeric-track" "; track\n(define-track 0)\n")]
               [r (sxlc-report "-m" "pmd" source)])
          (test* "数値トラック名の診断は位置付きで内部表現やスタックトレースを出さない"
                 (list 1 '() (list #"sxlc: error: ~|source|:2: invalid define-track name: 0 (expected a symbol)"))
                 r))
        (let* ([normal (source-output "rename-comparison" "(mml A \"l8o5cd\")\n")]
               [normal-out (work-file "rename-normal.mml")]
               [renamed-out (work-file "rename-renamed.mml")]
               [a (sxlc-status "-m" "pmd" "-o" normal-out normal)]
               [renamed (source-output "rename-comparison"
                          "(mml A \"l8o5c\")\n(rename-track A melody)\n(mml melody \"d\")\n")]
               [b (sxlc-report "-m" "pmd" "-o" renamed-out renamed)])
          (test* "名前変更前後のMMLを同じpartへ出力しCLIは新名を表示する"
                 '(0 0 () () #t #t #f)
                 (list (car a) (car b) (cadr a) (caddr b)
                       (and (file-exists? normal-out) (file-exists? renamed-out)
                            (equal? (file->string normal-out :encoding "shift_jis")
                                    (file->string renamed-out :encoding "shift_jis")))
                       (boolean (any #/^Track melody:/ (cadr b)))
                       (boolean (any #/^Track A:/ (cadr b))))))
        (let* ([source (source-output "rename-conflict" "; rename\n(rename-track A B)\n")]
               [r (sxlc-report "-m" "pmd" source)])
          (test* "名前変更の重複は位置付き診断と終了値1だけで報告する"
                 (list 1 '() (list #"sxlc: error: ~|source|:2: invalid rename-track destination: B (already registered)"))
                 r))
        (let1 source (source-output "track-report" "(mml G \"c8?\")")
          (test* "既知のエラーを文脈に応じた1行でstderrへ表示する: track-report"
                 (list 1 '() (list #"sxlc: error: ~|source|:1: unknown MML command: \"?\" on G track"))
                 (sxlc-report "-m" "pmd" source)))
        (dolist [case '(("value-report" ("-m" "pmd") "(mml A \"v128c\")"
                         "sxlc: error: invalid FM volume: 128 (expected an integer from 0 to 127)")
                        ("both-report" ("-m" "pmd")
                         "(use sxmml.form) (raise (sxmml-error-with-context (sxmml-error-with-context (make-condition <sxmml-value-error> 'message \"sample error\") (make-condition <sxmml-track-context> 'track-name 'G)) (make-condition <sxmml-source-context> 'source-location \"inner.sxl:7\")))"
                         "sxlc: error: inner.sxl:7: sample error on G track")
                        ("base-report" () ""
                         "sxlc: error: backend is not specified by option or source file"))]
          (test* #"既知のエラーを文脈に応じた1行でstderrへ表示する: ~(car case)"
                 (list 1 '() (list (cadddr case)))
                 (apply sxlc-report (append (cadr case)
                                           (list (source-output (car case) (caddr case)))))))
        (test* "入力I/Oの未知のエラーはGaucheの報告を維持する"
               '(1 #t #t #f)
               (let1 result (sxlc-report "-m" "pmd" (work-file "missing-input.sxl"))
                 (list (car result)
                       (boolean (any #/^\*\*\* / (caddr result)))
                       (boolean (any #/Stack Trace:/ (caddr result)))
                       (boolean (any #/^sxlc: error:/ (caddr result))))))
        (test* "使用法の誤りは診断がstderrでusageがstdoutに出る"
               '(2 #t #t #f)
               (let1 result (sxlc-report "--unknown-sxmml-option")
                 (list (car result)
                       (boolean (any #/^Usage:/ (cadr result)))
                       (pair? (caddr result))
                       (boolean (any #/^Usage:/ (caddr result))))))
        (test* "明示的なhelpはstdoutだけに出て成功する"
               '(0 #t #t ())
               (let1 result (sxlc-report "--help")
                 (list (car result)
                       (boolean (any #/^Usage:/ (cadr result)))
                       (boolean (any #/9: full search/ (cadr result)))
                       (caddr result))))

        (let1 source (source-output "unknown-error" "(error \"user error\")")
          (test* "未知のSchemeエラーはGaucheの見出しとスタックを維持する"
                 '(1 #t #t #f)
                 (let1 result (sxlc-status "-m" "pmd" source)
                   (list (car result)
                         (boolean (any #/\*\*\* ERROR: user error/ (cadr result)))
                         (boolean (any #/Stack Trace:/ (cadr result)))
                         (boolean (any #/\*\*\* SXMML-/ (cadr result)))))))
        ;; -c の後処理へ渡す生成名
        (dolist [name '("semi;name" "space name")]
          (test* #"-c receives \"~|name|.mml\" as one argument"
                 #"<~(build-path workdir name).mml>"
                 (find #/^</ (run-sxlc name '((mml G "c8"))
                                       "-m" "pmd" "-c" "printf '<%s>\\n'"))))
        ;; CLI とソースのモード指定の優先順位
        (test* "sxmml-mode in source selects the mode without -m"
               '("Processing Mode: pmd3-source" ";; mode: PMDver3.3")
               (list (find #/^Processing Mode:/
                           (run-sxlc "source-mode" '((sxmml-mode pmd3) (mml G "c8"))))
                     (generated-mode-line "source-mode")))
        (test* "-m takes precedence over sxmml-mode in source"
               (list #"warning: ~(work-file \"cli-mode.sxl\"):1: sxmml-mode in source is ignored; mode is already set to pmd-source"
                     "Processing Mode: pmd-source" ";; mode: PMDver4.8")
               (let1 lines (run-sxlc "cli-mode" '((sxmml-mode pmd3) (mml G "c8")) "-m" "pmd")
                 (list (find #/^warning:/ lines)
                       (find #/^Processing Mode:/ lines)
                       (generated-mode-line "cli-mode"))))
        (test* "nsdlib の既定名と UTF-8 の生成物" '(0 #t)
               (let1 source (source-output "nsd" "(define-metadata title \"日本語\")")
                 (list (car (sxlc-report "-m" "nsdlib" source))
                       (string-prefix? "#Title \"日本語\"" (file->string (work-file "nsd.nsd"))))))
        (test* "mucom88 の既定名と CP932 の生成物" '(0 #t)
               (let1 source (source-output "muc" "(define-metadata title \"日本語\") (mml G \"v10c8\")")
                 (list (car (sxlc-report "-m" "mucom88" source))
                       (boolean (string-contains (file->string (work-file "muc.muc") :encoding "cp932")
                                                 "#title 日本語\r\n")))))
        (test* "C03 登録済みモードの一覧を正規名順に表示する"
               '(0 ("sxmml available modes:" "" "  fmp7" "  mucom88" "  nsdlib" "  pmd-binary (aliases: pmd4-binary)"
                     "  pmd-source (aliases: pmd, pmd4-source)" "  pmd3-binary"
                     "  pmd3-source (aliases: pmd3)" "") ())
               (sxlc-report "-l"))
        (test* "C04 任意手続きexitをモードとして呼ばず使用法エラーにする" '(2 #t ("undefined mode: exit"))
               (let* ([source (source-output "mode-exit" "(error \"source evaluated\")")]
                      [r (sxlc-report "-m" "exit" source)])
                 (list (car r) (boolean (any #/^Usage:/ (cadr r))) (caddr r))))
        (test* "C05 ソースの未登録モードは位置付き診断で終了値1になる" '(1 #t)
               (let* ([source (source-output "source-mode-missing" "(sxmml-mode nosuch)")]
                      [r (sxlc-report source)])
                 (list (car r) (equal? (caddr r) (list #"sxlc: error: ~|source|:1: undefined mode: nosuch")))))
        (test* "C06 明示的な選択手続きはCLI指定後もモードを変更できる" '(0 #t #t #f)
               (let* ([source (source-output "explicit-mode" "(sxmml-mode-select! 'pmd-binary) (mml G \"c8\")")]
                      [r (sxlc-report "-m" "pmd" source)])
                 (list (car r) (boolean (member "Processing Mode: pmd-binary" (cadr r)))
                       (file-exists? (work-file "explicit-mode.m"))
                       (file-exists? (work-file "explicit-mode.mml")))))
        ;; 出力先の決定 (#4)
        ;; 出力先は -o、ソースの既定値、入力名とモードの既定値の順に選び、
        ;; Translate の表示、生成先、-c に渡す名前が一致すること
        (let* ([soft (work-file "variant-soft.mml")]
               [hard (work-file "variant-hard.mml")]
               [source (source-output "default-options"
                         (with-output-to-string
                           (^[] (for-each write
                                  `((define variant (sxmml-option-get 'variant))
                                    (sxmml-default-output-path-set!
                                     (format #f ,(work-file "variant-~a.mml") variant))
                                    (mml G (case variant
                                             [(soft) "v8c8"]
                                             [(hard) "v12c8"])))))))])
          (test* "設定値softに応じた既定の出力先へ生成し、表示と後処理も同じパスを使う"
                 (list 0 (list soft soft #f) "G l%12v8o4c" #f '())
                 (let1 r (sxlc-report "-m" "pmd" "-D" "variant" "soft"
                                     "-c" "printf '<%s>\\n'" source)
                   (list (car r) (output-report (cadr r))
                         (and (file-exists? soft)
                              (find #/^G / (file->string-list soft :encoding "cp932")))
                         (file-exists? (work-file "default-options.mml")) (caddr r))))
          (test* "同じソースの設定値hardでは別の生成先と音量を使い、softの生成物を保持する"
                 (list 0 (list hard hard #f) "G l%12v12o4c" #t '())
                 (let* ([before (and (file-exists? soft) (file->string soft))]
                        [r (sxlc-report "-m" "pmd" "-D" "variant" "hard"
                                        "-c" "printf '<%s>\\n'" source)])
                   (list (car r) (output-report (cadr r))
                         (and (file-exists? hard)
                              (find #/^G / (file->string-list hard :encoding "cp932")))
                         (boolean (and before (file-exists? soft)
                                       (equal? before (file->string soft))))
                         (caddr r)))))
        (let* ([text "(sxmml-default-output-path-set! (sxmml-source-file))\n(mml G \"c8\")\n"]
               [source (source-output "default-overridden" text)]
               [out (work-file "explicit-default.mml")]
               [r (sxlc-report "-m" "pmd" "-o" out source)])
          (test* "ソースの既定値が入力自身でも-oで別の出力先を指定できる" '(0 () #t #t)
                 (list (car r) (caddr r) (file-exists? out)
                       (equal? (file->string source) text))))
        (let* ([unused (work-file "cleared-unused.mml")]
               [default (work-file "cleared-default.mml")]
               [r (run-output-check "cleared-default"
                    `((sxmml-default-output-path-set! ,unused)
                      (sxmml-default-output-path-set! #f)
                      (mml G "c8")))])
          (test* "ソースの指定を解除すると入力名とモードによる既定の出力先を使う"
                 (list (list default default #f) #t #f)
                 (list r (file-exists? default) (file-exists? unused))))
        (let* ([source (begin (make-directory* (work-file "default-source"))
                             (source-output "default-source/relative"
                               "(sxmml-default-output-path-set! \"relative-default.mml\")\n(mml G \"c8\")\n"))]
               [lines (process-output->string-list
                       `(,@sxlc-command "-m" "pmd" ,source)
                       :directory workdir :error :merge)])
          (test* "ソースの相対出力先は入力の所在でなくカレントディレクトリを基準にする"
                 (list (work-file "relative-default.mml") #t #f)
                 (list (car (output-report lines))
                       (file-exists? (work-file "relative-default.mml"))
                       (file-exists? (work-file "default-source/relative-default.mml")))))
        (let* ([text "(sxmml-default-output-path-set! (sxmml-source-file))\n(mml G \"c8\")\n"]
               [source (source-output "default-same-source" text)]
               [r (sxlc-report "-m" "pmd" source)])
          (test* "ソースの既定値が入力自身なら使用法の誤りとして拒否する" '(2 #t #t #t)
                 (list (car r) (boolean (any #/^Usage:/ (cadr r)))
                       (equal? (caddr r) (list #"output file is the same as the source file: ~source"))
                       (equal? (file->string source) text))))
        (let* ([source (source-output "default-invalid"
                         "(sxmml-default-output-path-set! 17)\n(mml G \"c8\")\n")]
               [r (sxlc-report "-m" "pmd" source)])
          (test* "既定の出力先の値エラーは既知の診断で報告し、生成物を作らない"
                 '(1 () ("sxlc: error: invalid default output path: 17 (expected a string or #f)") #f)
                 (list (car r) (cadr r) (caddr r)
                       (file-exists? (work-file "default-invalid.mml")))))
        (let1 out (work-file "custom-out.mml")
          (test* "-o sets the output file"
                 (list out out #f #t #f)
                 (append (run-output-check "opt-o" '((mml G "c8")) "-o" out)
                         (list (file-exists? out)
                               (file-exists? (work-file "opt-o.mml"))))))
        (test* "-o with a relative path is resolved against the current directory"
               (list (work-file "rel-custom.mml") #t #f)
               (let1 source (work-file "rel-out.sxl")
                 (with-output-to-file source (^[] (write '(mml G "c8"))))
                 (let1 lines (process-output->string-list
                              `(,@sxlc-command
                                "-m" "pmd" "-o" "rel-custom.mml" ,source)
                              :directory workdir :error :merge)
                   (list (car (output-report lines))
                         (file-exists? (work-file "rel-custom.mml"))
                         (file-exists? (work-file "rel-out.mml"))))))
        (let ([meta (work-file "meta.mml")]
              [default (work-file "filename-meta.mml")])
          (test* "filename metadata is ignored with a warning"
                 (list default default #t #t #f)
                 (append (run-output-check "filename-meta"
                                           `((define-metadata filename ,meta) (mml G "c8")))
                         (list (file-exists? default) (file-exists? meta)))))
        (let1 default (work-file "default-out.mml")
          (test* "the output file defaults to the source name with .mml"
                 (list default default #f #t)
                 (append (run-output-check "default-out" '((mml G "c8")))
                         (list (file-exists? default)))))

        (let* (
          [op0 "(0 0 0 0 0 0 0 0 0)"]
          [voice-text (^[alfb op2] #"; voice\n(begin\n  (define-opn-voice V1 ~alfb\n    ~op0 ~op2 ~op0 ~op0)\n  (define %test-after-voice 1))\n")]
          )
          (let1 source (source-output "voice-sxlc-location"
                                     (string-append "(mml G \"c8\")\n" (voice-text "(0 0)" "(-1 0 0 0 0 0 0 0 0)")))
            (test* "sxlc shows the location of a wrong voice"
                   '(1 #t #t)
                   (status-with-location (sxlc-status "-m" "pmd" "-o" (work-file "voice-sxlc-location.mml") source)
                                       (string->regexp
                                      (regexp-quote #"invalid voice @V1 operator(2) AR:")) #"~|source|:4"))))
        (let* ([source (source-output "definition-old"
                         "(define-lfo L1 (1 2 3 4))\n(define-envelope E1 (1 2 3 4))\n(mml G \"M{L1 A}E{E1}c8\")\n")]
               [r (sxlc-report "-m" "pmd" source)]
               [output (work-file "definition-old.mml")]
               [line (and (file-exists? output)
                          (find #/^G / (file->string-list output :encoding "cp932")))])
          (test* "旧定義の位置付き警告を表示してもLFOとエンベロープを正常に生成する"
                 (list 0
                       (list #"warning: ~|source|:1: (define-lfo L1 (value ...)) is deprecated; use (list value ...)"
                             #"warning: ~|source|:2: (define-envelope E1 (value ...)) is deprecated; use (list value ...)")
                       #t #t)
                 (list (car r) (caddr r)
                       (boolean (and line (string-scan line "M1,2,3,4")))
                       (boolean (and line (string-scan line "E1,2,3,4"))))))
        (let* ([source (source-output "definition-non-list"
                         "(define-envelope E1 '(1 . 2))\n(mml G \"c8\")\n")]
               [r (sxlc-report "-m" "pmd" source)])
          (test* "定義値の外形エラーを位置付きで報告し、生成物を作らない"
                 (list 1 '()
                       (list #"sxlc: error: ~|source|:1: invalid envelope values: E1 is (1 . 2) (expected a proper list)")
                       #f)
                 (list (car r) (cadr r) (caddr r)
                       (file-exists? (work-file "definition-non-list.mml")))))
        (dolist [def '((define-lfo lfo) (define-envelope envelope))]
          (let ([macro (car def)])
            (let1 source (source-output #"~|macro|-sxlc-location" #"(mml G \"c8\")\n(~macro X1)\n")
              (test* #"sxlc shows the location of a wrong ~macro"
                     '(1 #t #t)
                     (status-with-location (sxlc-status "-m" "pmd" "-o" (work-file #"~|macro|-sxlc-location.mml") source)
                                         (string->regexp
                                      (regexp-quote #"invalid ~macro form")) #"~|source|:2")))))
        (let1 source (source-output "processor-sxlc-location" "(mml G \"c8\")\n(mml-delay G (0 2 1) \"c8r8\")\n")
          (test* "sxlc shows the location of a wrong mml-delay value"
                 '(1 #t #t)
                 (status-with-location (sxlc-status "-m" "pmd" "-o" (work-file "processor-sxlc-location.mml") source)
                                     (string->regexp
                                      (regexp-quote #"invalid mml-delay value: ticks is 0")) #"~|source|:2")))
        (let1 source (source-output "meta-sxlc-old" "(define-metadata memo (\"a\"))\n(mml G \"c8\")\n")
          (test* "sxlc warns about the old define-metadata form"
                 '(0 #t)
                 (status-and-message (sxlc-status "-m" "pmd" "-o" (work-file "meta-sxlc-old.mml") source)
                                     (string->regexp
                                      (regexp-quote #"warning: ~|source|:1: (define-metadata memo")))))
        (let1 source (source-output "meta-sxlc-wrong" "(mml G \"c8\")\n(define-metadata title)\n")
          (test* "sxlc shows the location of a wrong define-metadata"
                 '(1 #t #t)
                 (status-with-location (sxlc-status "-m" "pmd" "-o" (work-file "meta-sxlc-wrong.mml") source)
                                     (string->regexp
                                      (regexp-quote #"invalid define-metadata form")) #"~|source|:2")))
        ;; sxlc の -O 3 と -O 4 (#69)。標準出力の Optimize level の行と、生成物のトラック A の行
        (let1 converted (^[name text level]
                          (let1 lines (run-sxlc name `((mml A ,text)) "-m" "pmd" "-O" level)
                            (list (find #/^Optimize level:/ lines)
                                  (find #/^A / (file->string-list (work-file #"~|name|.mml")
                                                                  :encoding "shift_jis")))))
          (test* "-O 3 converts with the repeat optimization"
                 (list "Optimize level: 3" (cadr (converted "cli-o2-hand" "[cd:e]4" "2")))
                 (converted "cli-o3" "cdecdecdecd" "3"))
          (dolist (level '("4" "8" "10"))
            (test* #"-O ~level expands small repeats"
                   (list #"Optimize level: ~level" "A l%24[o4a]16")
                   (converted #"cli-o~level" "[aaaaaaaa]2" level)))
          (dolist (level '("8" "9" "10"))
            (test* #"PMD の -O ~level で反復休符を処理する"
                   (if (equal? level "9") "A l%24r%144" "A l%24[r]6")
                   (cadr (converted #"cli-rest~level" "[r]6" level))))
          (let ([forms '((mml A "[r8]4") (mml B "[r8]4"))])
            (define (tracks jobs)
              (let1 name #"cli-o9-j~jobs"
                (run-sxlc name forms "-m" "pmd" "-O" "9" "-j" jobs)
                (filter #/^[AB] / (file->string-list (work-file #"~|name|.mml") :encoding "shift_jis"))))
            (test* "O9の逐次・並列で同じ休符を出力する"
                   '(("A l%12r%48" "B l%12r%48") ("A l%12r%48" "B l%12r%48"))
                   (list (tracks "1") (tracks "2"))))
          (test* "-O 2 is unchanged"
                 '("Optimize level: 2" "A l%24[o4aaaaaaaa]2")
                 (converted "cli-o2" "[aaaaaaaa]2" "2")))
        ;; 終了値の体系 (#37)
        ;; 0 成功、1 変換の失敗、2 使用法の誤り、3 後処理の失敗
        (let1 ok (source-output "status-ok" "(mml G \"c8\")")
          (test* "a successful conversion exits with 0" 0
                 (car (sxlc-status "-m" "pmd" ok)))
          (test* "a successful post process exits with 0" 0
                 (car (sxlc-status "-m" "pmd" "-c" "true" ok)))
          (dolist [c `(("no source file" ())
                       ("an unknown option" ("-x" ,ok))
                       ("a non-integer optimize level" ("-O" "abc" "-m" "pmd" ,ok))
                       ("a missing option argument" ("-m"))
                       ("an unknown mode" ("-m" "nosuch" ,ok))
                       ("a mode that cannot be called" ("-m" "car" ,ok)))]
            (test* #"~(car c) is a usage error with 2" 2
                   (car (apply sxlc-status (cadr c)))))
          ;; -c の字句の誤りは変換の前に検出し、生成物を作らない
          (let1 source (source-output "status-bad-c" "(mml G \"c8\")")
            (test* "a malformed -c is a usage error with 2 before conversion" '(2 #f)
                   (list (car (sxlc-status "-m" "pmd" "-c" "echo 'a" source))
                         (file-exists? (work-file "status-bad-c.mml"))))))
        (dolist [c '(("an MML error" "status-mml" "(mml G \"c0\")" ())
                     ("a read error" "status-read" "(mml G \"c8\"" ())
                     ("a missing mode" "status-no-mode" "(mml G \"c8\")" #f)
                     ("an output error" "status-output" "(mml G \"c8\")" ("-o" "/nonexistent-sxmml-dir/out.mml")))]
          (test* #"~(car c) is a conversion failure with 1" 1
                 (car (apply sxlc-status
                             `(,@(if (cadddr c) '("-m" "pmd") '())
                               ,@(or (cadddr c) '())
                               ,(source-output (cadr c) (caddr c)))))))
        ;; 後処理の失敗 (#32)
        ;; 後処理の失敗は 3 で終了し、標準エラー出力に通知し、生成物は残す
        (let1 source (source-output "post" "(mml G \"c8\")")
          (test* "a failed post process exits with 3 and keeps the output" '(3 #t #t)
                 (append (status-and-message (sxlc-status "-m" "pmd" "-c" "false" source)
                                             #/^post process failed: exit status 1$/)
                         (list (file-exists? (work-file "post.mml")))))
          (test* "the exit status of the post process is reported" '(3 #t)
                 (status-and-message (sxlc-status "-m" "pmd" "-c" "sh -c 'exit 7' sh" source)
                                     #/^post process failed: exit status 7$/))
          (test* "a post process killed by a signal exits with 3" '(3 #t)
                 (status-and-message (sxlc-status "-m" "pmd" "-c" "sh -c 'kill -TERM $$' sh" source)
                                     #/^post process killed by signal 15$/))
          (test* "a post process that cannot be started exits with 3" '(3 #t)
                 (status-and-message (sxlc-status "-m" "pmd" "-c" "no-such-sxmml-command" source)
                                     #/^post process failed: exit status 1$/))
          ;; wslpath がない環境でのみ確かめる
          (unless (find-file-in-paths "wslpath")
            (test* "a failure of wslpath with -w exits with 3" '(3 #t)
                   (status-and-message (sxlc-status "-w" "-m" "pmd" "-c" "true" source)
                                       #/^post process failed: wslpath/))))
        ;; 出力先が入力ファイルと同じ場合 (#40)
        ;; -o の指定でも既定の出力先でも、使用法の誤り 2 で終了し、ソースを変更しないこと
        (let* ([text "(mml G \"c8\")"]
               [check (^[source . args]
                        (append (status-and-message
                                 (apply sxlc-status `(,@args ,source))
                                 #/^output file is the same as the source file: /)
                                (list (equal? (file->string source) text))))])
          (let1 source (source-output "same" text)
            (test* "-o with the source file is a usage error" '(2 #t #t)
                   (check source "-m" "pmd" "-o" source)))
          (let1 source (source-output "same-spelling" text)
            (test* "-o with another spelling of the source file is a usage error" '(2 #t #t)
                   (check source "-m" "pmd" "-o" (string-append workdir "/./same-spelling.sxl"))))
          (let1 source (begin (make-directory* (work-file "real"))
                              (sys-symlink "real" (work-file "link"))
                              (rlet1 f (work-file "real/via-link.sxl")
                                (with-output-to-file f (^[] (display text)))))
            (test* "-o with the source file through a symbolic link is a usage error" '(2 #t #t)
                   (check source "-m" "pmd" "-o" (work-file "link/via-link.sxl"))))
          ;; 既定の出力先は、モードを -m とソースのどちらで指定しても同じく検査すること
          (let1 source (work-file "default-same.mml")
            (with-output-to-file source (^[] (display text)))
            (test* "the default output that is the source file is a usage error" '(2 #t #t)
                   (check source "-m" "pmd")))
          (let* ([mode-text #"(sxmml-mode pmd)~text"]
                 [source (work-file "source-mode-same.mml")])
            (with-output-to-file source (^[] (display mode-text)))
            (test* "the default output is checked with the mode in source" '(2 #t #t)
                   (list (car (sxlc-status source))
                         (boolean (any #/^output file is the same as the source file: /
                                       (cadr (sxlc-status source))))
                         (equal? (file->string source) mode-text)))))
        ;; 入力ファイルより後ろの引数 (#42)
        ;; 入力ファイルは 1 つに限り、後ろの引数は使用法の誤り 2 としてソースを読み込む前に
        ;; 検出し、生成物を作らないこと。オプションに見える引数には書く位置を通知すること
        (let ([source (source-output "extra-a" "(mml G \"c8\")")]
              [other (source-output "extra-b" "(mml G \"d8\")")]
              [outputs (map work-file '("extra-a.mml" "extra-b.mml" "extra-o.mml"))])
          (define (check pattern . args)
            (for-each (^f (when (file-exists? f) (sys-unlink f))) outputs)
            (append (status-and-message (apply sxlc-status args) pattern)
                    (list (any file-exists? outputs))))
          (test* "two source files are a usage error" '(2 #t #f)
                 (check #/^unexpected argument after the source file: / "-m" "pmd" source other))
          (test* "-o after the source file is a usage error" '(2 #t #f)
                 (check #/^options must be placed before the source file$/
                        "-m" "pmd" source "-o" (work-file "extra-o.mml")))
          (test* "-m after the source file is a usage error" '(2 #t #f)
                 (check #/^options must be placed before the source file$/ source "-m" "pmd")))
        ;; 後処理の出力の文字コード (#41)
        ;; -w なしでは後処理の出力を変換せずにそのまま通し、-w ありでは CP932 から変換する。
        ;; どちらも復号できない出力で異常終了しないこと
        (let ([source (source-output "post-output" "(mml G \"c8\")")]
              [utf8 "sh -c \"printf '\\346\\227\\245\\346\\234\\254\\350\\252\\236\\n'\" sh"]
              [cp932 "sh -c \"printf '\\203\\145\\203\\130\\203\\147\\n'\" sh"]
              [broken "sh -c \"printf '\\377\\376\\n'\" sh"]
              ;; 引数のパスをそのまま返す wslpath を先に見つかる場所に置く
              [fake-path (let1 dir (work-file "fake-bin")
                           (make-directory* dir)
                           (with-output-to-file (build-path dir "wslpath")
                             (^[] (display "#!/bin/sh\nprintf '%s\\n' \"$2\"\n")))
                           (sys-chmod (build-path dir "wslpath") #o755)
                           (list "env" #"PATH=~|dir|:~(sys-getenv \"PATH\")"))])
          (test* "UTF-8 output of the post process is passed through without -w" '(0 #t)
                 (let1 r (sxlc-run '() "-m" "pmd" "-c" utf8 source)
                   (list (car r) (boolean (member "日本語" (cadr r))))))
          (test* "undecodable output of the post process does not fail without -w" 0
                 (car (sxlc-run '() "-m" "pmd" "-c" broken source)))
          (test* "CP932 output of the post process is converted with -w" '(0 #t)
                 (let1 r (sxlc-run fake-path "-w" "-m" "pmd" "-c" cp932 source)
                   (list (car r) (boolean (member "テスト" (cadr r))))))
          (test* "undecodable output of the post process does not fail with -w" 0
                 (car (sxlc-run fake-path "-w" "-m" "pmd" "-c" broken source))))
        ;; -c のプレースホルダ置換（{output} / {stem} と {{ / }} エスケープ）
        (let* ([source (source-output "placeholder" "(mml G \"c8\")")]
               [muc (work-file "placeholder.muc")]
               [stem (work-file "placeholder")]
               [captured (^[lines]
                           (filter-map (^[l] (and-let1 m (#/^<(.*)>$/ l) (m 1))) lines))])
          (let1 r (sxlc-report "-m" "mucom88"
                               "-c" "printf '<%s>\\n' -o {stem}.mub -c {output}" source)
            (test* "-c の {stem} と {output} を展開し、末尾へ自動追加しない"
                   (list 0 (list "-o" #"~|stem|.mub" "-c" muc)
                         (format #f "Post process: printf '<%s>\\n' -o ~a -c ~a"
                                 (shell-escape-string #"~|stem|.mub")
                                 (shell-escape-string muc))
                         '())
                   (list (car r) (captured (cadr r))
                         (find #/^Post process:/ (cadr r)) (caddr r))))
          ;; 空白・セミコロンおよび親ディレクトリのドットを含むパスを 1 引数のまま展開する
          (let* ([dir (work-file "dir.v1")]
                 [out (build-path dir "semi; name.muc")]
                 [out-stem (build-path dir "semi; name")])
            (make-directory* dir)
            (let1 r (sxlc-report "-m" "mucom88" "-o" out
                                 "-c" "printf '<%s>\\n' -o {stem}.mub -c {output}" source)
              (test* "空白・;・親ディレクトリのドットを含む出力パスでも {stem}/{output} を 1 引数で渡す"
                     (list 0 (list "-o" #"~|out-stem|.mub" "-c" out)
                           (format #f "Post process: printf '<%s>\\n' -o ~a -c ~a"
                                   (shell-escape-string #"~|out-stem|.mub")
                                   (shell-escape-string out))
                           '())
                     (list (car r) (captured (cadr r))
                           (find #/^Post process:/ (cadr r)) (caddr r)))))
          ;; {stem} の拡張子除去の境界ケース
          (let1 stem-dir (work-file "stem.dir")
            (make-directory* stem-dir)
            (dolist [case '(("noext" "noext")
                            ("song.v2.muc" "song.v2")
                            (".hidden" ".hidden")
                            (".hidden.muc" ".hidden")
                            ("trailing." "trailing"))]
              (let* ([out (build-path stem-dir (car case))]
                     [expected-stem (build-path stem-dir (cadr case))]
                     [r (sxlc-report "-m" "mucom88" "-o" out
                                     "-c" "printf '<%s>\\n' {stem}" source)])
                (test* #"{stem} の拡張子除去: ~(car case)"
                       (list 0 (list expected-stem) '())
                       (list (car r) (captured (cadr r)) (caddr r))))))
          ;; ソースの sxmml-default-output-path-set! で決めた出力先にも追従する
          (let* ([custom (work-file "from-source.muc")]
                 [custom-stem (work-file "from-source")]
                 [src (source-output "placeholder-default"
                                     (format #f "(sxmml-default-output-path-set! ~s)\n(mml G \"c8\")\n" custom))]
                 [r (sxlc-report "-m" "mucom88"
                                 "-c" "printf '<%s>\\n' {stem}.mub {output}" src)])
            (test* "sxmml-default-output-path-set! の出力先が {stem}/{output} に反映される"
                   (list 0 (list #"~|custom-stem|.mub" custom) '())
                   (list (car r) (captured (cadr r)) (caddr r))))
          ;; 単一参照・同一トークン内複数参照・{{ / }} エスケープ
          (let1 r (sxlc-report "-m" "mucom88" "-c" "printf '<%s>\\n' {stem}:{output}" source)
            (test* "同一トークン内の複数プレースホルダを 1 引数へ展開する"
                   (list 0 (list #"~|stem|:~muc") '())
                   (list (car r) (captured (cadr r)) (caddr r))))
          (let1 r (sxlc-report "-m" "mucom88"
                               "-c" "printf '<%s>\\n' '{{literal}}' {{{stem}}}" source)
            (test* "{{ と }} をリテラル展開し、プレースホルダ併用時は末尾追加しない"
                   (list 0 (list "{literal}" #"{~|stem|}") '())
                   (list (car r) (captured (cadr r)) (caddr r))))
          (let1 r (sxlc-report "-m" "mucom88" "-c" "printf '<%s>\\n' '' {output}" source)
            (test* "空トークン引数を保持したままプレースホルダを展開する"
                   (list 0 (list "" muc) '())
                   (list (car r) (captured (cadr r)) (caddr r))))
          (let1 r (sxlc-report "-m" "mucom88" "-c" "printf '<%s>\\n' '{{literal}}'" source)
            (test* "{{ と }} のみでプレースホルダがない場合は従来どおり末尾へ出力名を追加する"
                   (list 0 (list "{literal}" muc)
                         (format #f "Post process: printf '<%s>\\n' '{literal}' ~a"
                                 (shell-escape-string muc))
                         '())
                   (list (car r) (captured (cadr r))
                         (find #/^Post process:/ (cadr r)) (caddr r))))
          ;; -w 時の Windows パスに対する {output} / {stem} 展開
          (let* ([win-dir (work-file "fake-win-bin")]
                 [win-env (begin
                            (make-directory* win-dir)
                            (with-output-to-file (build-path win-dir "wslpath")
                              (^[]
                                (display "#!/bin/sh\n")
                                (display "printf '%s\\n' \"$FAKE_WIN_PATH\"\n")))
                            (sys-chmod (build-path win-dir "wslpath") #o755)
                            (^[win-path]
                              (list "env"
                                    #"PATH=~|win-dir|:~(sys-getenv \"PATH\")"
                                    #"FAKE_WIN_PATH=~win-path")))])
            (dolist [case '(("C:\\dir.v1\\my song.muc" "C:\\dir.v1\\my song")
                            ("C:\\dir.v1\\noext" "C:\\dir.v1\\noext")
                            ("C:\\dir.v1\\.hidden" "C:\\dir.v1\\.hidden")
                            ("C:\\dir.v1\\.hidden.muc" "C:\\dir.v1\\.hidden")
                            ("C:\\.a" "C:\\.a")
                            ("\\\\wsl.localhost\\Ubuntu\\dir.v1\\noext" "\\\\wsl.localhost\\Ubuntu\\dir.v1\\noext")
                            ("\\\\wsl.localhost\\Ubuntu\\.hidden" "\\\\wsl.localhost\\Ubuntu\\.hidden"))]
              (let* ([win-out (car case)]
                     [win-stem (cadr case)]
                     [r (sxlc-run (win-env win-out) "-w" "-m" "mucom88"
                                  "-c" "printf '<%s>\\n' -o {stem}.mub -c {output}" source)])
                (test* #"-w の Windows パスで {stem}/{output} を展開する: ~win-out"
                       (list 0 (list "-o" #"~|win-stem|.mub" "-c" win-out))
                       (list (car r) (captured (cadr r)))))))
          ;; 不正なプレースホルダ・未対応の波括弧・空コマンドは変換前に終了値 2 で拒否し生成物を作らない
          (dolist [case `(("unknown" "echo {foo}" ,#/^unknown placeholder in -c: \{foo\}$/)
                          ("empty" "echo {}" ,#/^unknown placeholder in -c: \{\}$/)
                          ("unclosed" "echo {stem" ,#/^unclosed '\{' in -c command$/)
                          ("nested" "echo {a{b}" ,#/^unclosed '\{' in -c command$/)
                          ("unmatched" "echo stem}" ,#/^unmatched '\}' in -c command$/)
                          ("blank" "" ,#/^empty -c command$/)
                          ("spaces" "   " ,#/^empty -c command$/))]
            (let* ([src (source-output #"bad-ph-~(car case)" "(mml G \"c8\")")]
                   [out (work-file #"bad-ph-~(car case).muc")]
                   [r (sxlc-report "-m" "mucom88" "-c" (cadr case) src)])
              (test* #"-c の不正なプレースホルダは変換前に使用法エラーとなる: ~(car case)"
                     '(2 #t #t #f)
                     (list (car r)
                           (boolean (any #/^Usage:/ (cadr r)))
                           (boolean (any (caddr case) (caddr r)))
                           (file-exists? out))))))
      )
    (remove-directory* workdir)))

(let* ([sxlc-command (make-test-sxlc-command)]
       [workdir (sys-mkdtemp (build-path (temporary-directory) "sxmml-test"))])
  (define (work-file name) (build-path workdir name))
  (define (source-output path forms)
    (with-output-to-file path (^[] (for-each write forms)))
    path)
  (define (run-sxlc source . options)
    (let* ([status 0]
           [lines (process-output->string-list
                   `(,@sxlc-command ,@options ,source)
                   :error :merge
                   :on-abnormal-exit (^p (set! status (process-exit-status p))))])
      (list (sys-wait-exit-status status) lines)))
  (define (output-report result)
    (list (car result)
          (and-let1 m (any #/^Translate: .* => (.*)$/ (cadr result)) (m 1))
          (and-let1 m (any #/^<(.*)>$/ (cadr result)) (m 1))))
  (define post-command "printf '<%s>\\n'")
  ;; ファイル名と内容を比較して、既存ファイルの変更や一時ファイルの残留を検出する。
  (define (snapshot dir)
    (map (^[name] (let1 path (build-path dir name)
                  (cons name (if (file-is-directory? path)
                               (snapshot path)
                               (file->bytevector path)))))
         (sort (directory-list dir :children? #t) string<?)))
  (unwind-protect
      (begin
        (dolist [mode '(pmd-binary pmd3-binary pmd4-binary)]
          (let* ([name (symbol->string mode)]
                 [source (source-output (work-file #"~|name|.sxl") '((mml G "c8")))]
                 [output (work-file #"~|name|.m")])
            (test* #"~mode は既定の .m を生成して同じ名前を表示・後処理へ渡す"
                   (list 0 output output #t)
                   (append (output-report (run-sxlc source "-m" name "-c" post-command))
                           (list (file-exists? output))))
            (let1 explicit (work-file #"~|name| ; output.bin")
              (test* #"~mode は -o の名前を一引数で後処理へ渡す"
                     (list 0 explicit explicit #t)
                     (append (output-report (run-sxlc source "-m" name "-o" explicit
                                                     "-c" post-command))
                             (list (file-exists? explicit)))))
            ;; -m とソース中のモード指定の両方で、既定出力の衝突を検査する。
            (dolist [cli? '(#t #f)]
              (let* ([dir (work-file #"~|name|-same-~cli?")]
                     [input (build-path dir "input.m")])
                (make-directory* dir)
                (source-output input `((sxmml-mode ,mode) (mml G "c8")))
                (let* ([before (snapshot dir)]
                       [result (apply run-sxlc input (if cli? (list "-m" name) '()))])
                  (test* #"~mode は入力と既定出力が同じ場合に上書きしない（-m: ~cli?）"
                         '(2 #t #t)
                         (list (car result)
                               (boolean (any #/^output file is the same as the source file:/
                                             (cadr result)))
                               (equal? before (snapshot dir)))))))))
        (let* ([source (source-output (work-file "metadata.sxl")
                                    `((define-metadata filename ,(work-file "obsolete.m"))
                                      (mml G "c8")))]
               [output (work-file "metadata.m")]
               [result (run-sxlc source "-m" "pmd-binary" "-c" post-command)])
          (test* "filename は警告して無視し、既定の出力先を使う"
                 (list 0 output output #t #t #f)
                 (append (output-report result)
                         (list (boolean (any #/^warning: metadata 'filename' is ignored/
                                             (cadr result)))
                               (file-exists? output)
                               (file-exists? (work-file "obsolete.m"))))))

        (let* ([source (source-output (work-file "switch.sxl")
                                    '((sxmml-mode pmd) (sxmml-mode pmd-binary) (mml G "c8")))]
               [output (work-file "switch.m")])
          (test* "ソースモードからバイナリモードへ切り替えても .m を生成する"
                 (list 0 output output #t #f)
                 (append (output-report (run-sxlc source "-c" post-command))
                         (list (file-exists? output) (file-exists? (work-file "switch.mml"))))))
        (let* ([source (source-output (work-file "priority.sxl")
                                    '((sxmml-mode pmd4-binary) (mml G "c8")))]
               [output (work-file "priority.m")]
               [result (run-sxlc source "-m" "pmd3-binary")])
          (test* "-m のバイナリモードはソース中の指定より優先される"
                 '(0 #t #t)
                 (list (car result)
                       (boolean (member "Processing Mode: pmd3-binary" (cadr result)))
                       (let1 other (work-file "pmd3-binary.m")
                         (and (file-exists? output) (file-exists? other)
                              (equal? (file->bytevector output) (file->bytevector other)))))))
        (let* ([source (source-output (work-file "post-failure.sxl") '((mml G "c8")))]
               [result (run-sxlc source "-m" "pmd-binary" "-c" "false")])
          (test* "後処理の失敗は終了値 3 となり生成物は残る"
                 '(3 #t)
                 (list (car result) (file-exists? (work-file "post-failure.m")))))
        ;; -v / --version、-h、-- の後ろの - 始まりファイル名、Track/loop 表示、ソース内 (exit N)
        (let* ([pkgdir (work-file "pkg-root")]
               [gpd-dir (build-path pkgdir ".packages")]
               [rev-cmd (reverse sxlc-command)]
               [version-cmd (reverse (cons* (car rev-cmd) (string-append "-I" pkgdir) (cdr rev-cmd)))])
          (make-directory* gpd-dir)
          (with-output-to-file (build-path gpd-dir "sxmml.gpd")
            (^[] (write '(define-gauche-package "sxmml" :version "0.9.0-test"))))
          (dolist [flag '("-v" "--version")]
            (let* ([status 0]
                   [lines (process-output->string-list
                           `(,@version-cmd ,flag)
                           :error :merge
                           :on-abnormal-exit (^p (set! status (process-exit-status p))))])
              (test* #"~flag はパッケージ版を表示して終了値 0 で終了する"
                     '(0 #t)
                     (list (sys-wait-exit-status status)
                           (boolean (member "sxmml translator version 0.9.0-test" lines)))))))
        (let* ([status 0]
               [lines (process-output->string-list
                       `(,@sxlc-command "-h")
                       :error :merge
                       :on-abnormal-exit (^p (set! status (process-exit-status p))))])
          (test* "-h は使用法を表示して終了値 0 で終了する"
                 '(0 #t)
                 (list (sys-wait-exit-status status)
                       (boolean (any #/^Usage: sxlc / lines)))))
        (let* ([dash-source (work-file "-dash.sxl")]
               [dash-out (work-file "dash.mml")]
               [status 0])
          (with-output-to-file dash-source (^[] (display "(mml G \"c8\")\n")))
          (let1 p (run-process `(,@sxlc-command "-m" "pmd" "-o" ,dash-out "--" "-dash.sxl")
                               :directory workdir :output :null :error :null :wait #t)
            (set! status (sys-wait-exit-status (process-exit-status p))))
          (test* "-- の後ろに置いた - 始まりの入力ファイルを変換できる"
                 '(0 #t)
                 (list status (file-exists? dash-out))))
        (let* ([source (source-output (work-file "loop-info.sxl")
                                      '((mml G "c8Ld8") (mml A "c8")))]
               [result (run-sxlc source "-m" "pmd")]
               [track-lines (filter #/^Track / (cadr result))])
          (test* "合計 tick が正のトラックだけを名前順に表示し、L があるトラックは loop を添える"
                 '(0 ("Track A: total: 12" "Track G: total: 24 / loop: 12"))
                 (list (car result) track-lines)))
        (let* ([source (source-output (work-file "explicit-exit.sxl") '((exit 5)))]
               [result (run-sxlc source "-m" "pmd")])
          (test* "ソース中の exit 呼び出しの終了値をそのまま返す"
                 5 (car result)))
      )
    (remove-directory* workdir)))

(test-end :exit-on-failure #t)
