;;;
;;; テスト実行ランナー (test/run-tests.scm) の単体テスト
;;;

(use gauche.test)
(use gauche.process)
(use file.util)
(use srfi.1)
(use srfi.13)

(test-start "test/run-tests")

(let* ([repo-root (sys-normalize-pathname
                   (build-path (sys-dirname (current-load-path)) "..")
                   :absolute #t :canonicalize #t)]
       [runner (build-path repo-root "test" "run-tests.scm")]
       [gosh-bin (let1 invoked (car (os-command-line))
                   (sys-normalize-pathname
                    (if (string-scan invoked "/")
                      invoked
                      (or (find-file-in-paths invoked :pred file-is-executable?) invoked))
                    :absolute #t :canonicalize #t))])

  (define (run-runner args :key (cwd repo-root) (unset-env '()) (set-env '()))
    (let* ([keys (delete-duplicates (append unset-env (map car set-env)) string=?)]
           [saved (map (^[k] (cons k (sys-getenv k))) keys)]
           [io-dir (sys-mkdtemp (build-path (temporary-directory) "sxmml-runner-io"))]
           [out-file (build-path io-dir "stdout.txt")]
           [err-file (build-path io-dir "stderr.txt")])
      (unwind-protect
          (begin
            (for-each sys-unsetenv unset-env)
            (for-each (^[kv] (sys-setenv (car kv) (cdr kv) #t)) set-env)
            (let* ([p (run-process `(,gosh-bin ,runner ,@args)
                                   :directory cwd
                                   :output out-file :error err-file :wait #t)]
                   [raw (process-exit-status p)]
                   [st (cond [(sys-wait-exited? raw) (sys-wait-exit-status raw)]
                             [(sys-wait-signaled? raw) (list 'signal (sys-wait-termsig raw))]
                             [else (list 'status raw)])])
              (values st
                      (if (file-exists? out-file) (file->string out-file) "")
                      (if (file-exists? err-file) (file->string err-file) ""))))
        (for-each (^[kv]
                    (if (cdr kv)
                      (sys-setenv (car kv) (cdr kv) #t)
                      (sys-unsetenv (car kv))))
                  saved)
        (remove-directory* io-dir))))

  (define (write-dummy-test path label record-file :key (exit-code 0))
    (make-directory* (sys-dirname path))
    (with-output-to-file path
      (^[]
        (write `(begin
                  (with-output-to-file ,record-file
                    (lambda () (display ,label) (newline))
                    :if-exists :append)
                  (display ,(string-append "Testing " label " ====\n"))
                  (display ,(if (zero? exit-code) "passed.\n" "failed.\n"))
                  (display ,(string-append "Testing " label " ... "
                                           (if (zero? exit-code) "passed.\n" "failed.\n"))
                           (current-error-port))))
        (newline)
        (write `(exit ,exit-code))
        (newline))))

  (define (read-lines-if-exists path)
    (if (file-exists? path)
      (file->string-list path)
      '()))

  ;; 1. 自動検出・実行順・--list・--log・絞り込み（絶対パス・..・空白パス含む）・tools あり/なし
  (let* ([work (sys-mkdtemp (build-path (temporary-directory) "sxmml-runner-test"))]
         [srcdir (build-path work "src dir")]
         [builddir (build-path work "out dir")]
         [record (build-path work "executed.txt")]
         [logfile (build-path builddir "test log.txt")])
    (unwind-protect
        (begin
          (make-directory* (build-path srcdir "test"))
          (make-directory* (build-path srcdir "tools"))
          (make-directory* builddir)
          ;; 補助モジュールとランナー本体（test- 接頭辞なし）は自動除外されるべき
          (with-output-to-file (build-path srcdir "test" "helper-util.scm")
            (^[] (display "(error \"should not run\")\n")))
          (with-output-to-file (build-path srcdir "test" "run-tests.scm")
            (^[] (display "(error \"should not run\")\n")))
          (write-dummy-test (build-path srcdir "test" "test-b.scm") "test-b" record)
          (write-dummy-test (build-path srcdir "test" "test-a.scm") "test-a" record)
          (write-dummy-test (build-path srcdir "test" "test-helpers.scm") "test-helpers" record)
          (write-dummy-test (build-path srcdir "tools" "test-measure-optimize.scm")
                            "measure-optimize" record)

          (receive (st out err) (run-runner `("--srcdir" ,srcdir "--list") :cwd builddir)
            (test* "--list は test-helpers 先頭・辞書順・tools 末尾で列挙する"
                   '(0 ("test/test-helpers.scm"
                        "test/test-a.scm"
                        "test/test-b.scm"
                        "tools/test-measure-optimize.scm"))
                   (list st (remove string-null? (string-split out #\newline)))))

          ;; 空白を含むソース外ディレクトリでの全実行と --log 互換
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--gosh" ,gosh-bin "--log" ,logfile) :cwd builddir)
            (let1 log-lines (read-lines-if-exists logfile)
              (test* "全実行は所定順で実行し終了値0かつログ末尾が passed."
                     '(0 ("test-helpers" "test-a" "test-b" "measure-optimize") "passed.")
                     (list st (read-lines-if-exists record)
                           (and (pair? log-lines) (last log-lines))))))

          ;; 絞り込み指定（相対・./付き・ファイル名・拡張子なし・test-省略・絶対パス・..含むパス・重複排除）
          (remove-files record)
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--gosh" ,gosh-bin
                            "./test/test-b.scm"
                            ,(build-path srcdir "test" ".." "test" "test-a.scm")
                            "test-helpers"
                            "measure-optimize"
                            "a" "test-b")
                          :cwd builddir)
            (test* "引数による絞り込みは絶対パス・..・./付きを含め指定順で重複を除いて実行する"
                   '(0 ("test-b" "test-a" "test-helpers" "measure-optimize"))
                   (list st (read-lines-if-exists record))))

          ;; 既定 --srcdir . で絶対パスを渡しても一致する
          (receive (st out err)
              (run-runner `("--list" ,(build-path srcdir "test" "test-a.scm")) :cwd srcdir)
            (test* "既定 --srcdir . でも絶対パス指定が一致する"
                   '(0 ("test/test-a.scm"))
                   (list st (remove string-null? (string-split out #\newline)))))

          ;; 使用法エラーはすべて終了値 2
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "no-such-suite") :cwd builddir)
            (test* "存在しないテスト名は終了値 2" 2 st))
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--unknown-flag") :cwd builddir)
            (test* "未知オプションは終了値 2" 2 st))
          (receive (st out err)
              (run-runner '("--srcdir") :cwd builddir)
            (test* "値必須オプションの値欠落は終了値 2" 2 st))
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--emacs" "a") :cwd builddir)
            (test* "--emacs と位置引数の併用は終了値 2" 2 st))

          ;; tools/ がない場合は tools/test-measure-optimize.scm を自動スキップ
          (remove-directory* (build-path srcdir "tools"))
          (remove-files record)
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--list") :cwd builddir)
            (test* "tools がないときは test/ のみ列挙する"
                   '(0 ("test/test-helpers.scm" "test/test-a.scm" "test/test-b.scm"))
                   (list st (remove string-null? (string-split out #\newline)))))

          ;; 失敗継続と要約表示、および --fail-fast
          (write-dummy-test (build-path srcdir "test" "test-a.scm") "test-a" record :exit-code 1)
          (remove-files record)
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--gosh" ,gosh-bin "--log" ,logfile) :cwd builddir)
            (test* "デフォルトは失敗後も後続スイートを実行し終了値1と要約・失敗詳細を表示"
                   '(1 ("test-helpers" "test-a" "test-b") #t #t)
                   (list st
                         (read-lines-if-exists record)
                         (boolean (string-contains err "Summary: 2/3 passed, 1 failed:"))
                         (boolean (string-contains err "test/test-a.scm (exit status 1)")))))

          (remove-files record)
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--gosh" ,gosh-bin "--fail-fast") :cwd builddir)
            (test* "--fail-fast は最初の失敗スイートで停止する"
                   '(1 ("test-helpers" "test-a"))
                   (list st (read-lines-if-exists record))))

          ;; テストが 0 件のディレクトリは終了値 1
          (let1 empty-src (build-path work "empty")
            (make-directory* empty-src)
            (receive (st out err)
                (run-runner `("--srcdir" ,empty-src) :cwd builddir)
              (test* "テスト 0 件の srcdir は終了値 1" 1 st))))
      (remove-directory* work)))

  ;; 2. --emacs とモック --emacs-bin（空白パス・空文字・ディレクトリ誤検出防止を含む）
  (let* ([work (sys-mkdtemp (build-path (temporary-directory) "sxmml-runner-emacs"))]
         [srcdir (build-path work "src dir")]
         [args-file (build-path work "emacs-args.txt")]
         [mock-ok (build-path work "mock emacs ok.sh")]
         [mock-ng (build-path work "mock-emacs-ng.sh")])
    (unwind-protect
        (begin
          (make-directory* (build-path srcdir "emacs"))
          (make-directory* (build-path srcdir "test"))
          (with-output-to-file (build-path srcdir "emacs" "sxmml-mode.el")
            (^[] (display ";; dummy\n")))
          (with-output-to-file (build-path srcdir "test" "test-sxmml-mode.el")
            (^[] (display ";; dummy\n")))
          (with-output-to-file mock-ok
            (^[]
              (format #t "#!/bin/sh\n: > '~a'\nfor a in \"$@\"; do printf '%s\\n' \"$a\" >> '~a'; done\nexit 0\n"
                      args-file args-file)))
          (sys-chmod mock-ok #o755)
          (with-output-to-file mock-ng
            (^[] (display "#!/bin/sh\necho 'ert failed' >&2\nexit 1\n")))
          (sys-chmod mock-ng #o755)

          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--emacs" "--emacs-bin" ,mock-ok) :cwd work)
            (let1 passed-args (read-lines-if-exists args-file)
              (test* "--emacs は空白パスでも所定オプションで ERT テストを起動する"
                     (list 0 (list "-Q" "--batch"
                                   "-L" (build-path srcdir "emacs")
                                   "-l" (build-path srcdir "test" "test-sxmml-mode.el")
                                   "-f" "ert-run-tests-batch-and-exit"))
                     (list st passed-args))))

          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--emacs" "--emacs-bin" ,mock-ng) :cwd work)
            (test* "--emacs は ERT 失敗時に終了値 1 とエラー出力を返す"
                   '(1 #t)
                   (list st (boolean (string-contains err "ert failed")))))

          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--emacs" "--emacs-bin"
                            ,(build-path work "no-such-emacs-binary"))
                          :cwd work)
            (test* "--emacs は実行ファイル不在時に終了値 1 とエラー出力で終了する"
                   '(1 #t)
                   (list st (boolean (string-contains err "emacs command not found")))))

          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--emacs" "--emacs-bin" "") :cwd work)
            (test* "--emacs は空文字コマンドを拒否し終了値 1 で終了する"
                   '(1 #t)
                   (list st (boolean (string-contains err "emacs command not found")))))

          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--emacs" "--emacs-bin" ,(build-path srcdir "emacs"))
                          :cwd work)
            (test* "--emacs はディレクトリをコマンドとして誤検出せず終了値 1 で終了する"
                   '(1 #t)
                   (list st (boolean (string-contains err "emacs command not found")))))

          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--emacs" "--emacs-bin" "emacs")
                          :cwd srcdir
                          :set-env `(("PATH" . ".")))
            (test* "PATH に . があっても ./emacs ディレクトリを誤検出しない"
                   '(1 #t)
                   (list st (boolean (string-contains err "emacs command not found")))))

          (remove-files (build-path srcdir "test" "test-sxmml-mode.el"))
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--emacs" "--emacs-bin" ,mock-ok) :cwd work)
            (test* "--emacs はテストファイル不在時に終了値 1 とエラー出力で終了する"
                   '(1 #t)
                   (list st (boolean (string-contains err "test-sxmml-mode.el"))))))
      (remove-directory* work)))

  ;; 3. 単独実行時の環境変数補完（build/ 補完、既存環境変数の優先、カレント直下フォールバック）
  (let* ([work (sys-mkdtemp (build-path (temporary-directory) "sxmml-runner-env"))]
         [env-out (build-path work "env.txt")]
         [build-sxlc (build-path work "build" "sxlc")])
    (unwind-protect
        (begin
          (make-directory* (build-path work "build"))
          (make-directory* (build-path work "test"))
          (with-output-to-file build-sxlc (^[] (display "#!/bin/sh\nexit 0\n")))
          (sys-chmod build-sxlc #o755)
          (with-output-to-file (build-path work "test" "test-env-check.scm")
            (^[]
              (write `(begin
                        (with-output-to-file ,env-out
                          (lambda ()
                            (write (list (sys-getenv "SXMML_SXLC")
                                         (sys-getenv "GAUCHE_DYNLOAD_PATH")))))
                        (display "passed.\n")
                        (exit 0)))
              (newline)))

          (receive (st out err)
              (run-runner `("--srcdir" ,work "--gosh" ,gosh-bin "env-check")
                          :cwd work
                          :unset-env '("SXMML_SXLC" "GAUCHE_DYNLOAD_PATH"))
            (let1 vals (call-with-input-file env-out read)
              (test* "未設定の SXMML_SXLC と GAUCHE_DYNLOAD_PATH を build/ から補完する"
                     (list 0
                           (sys-normalize-pathname build-sxlc :absolute #t :canonicalize #t)
                           (sys-normalize-pathname (build-path work "build")
                                                   :absolute #t :canonicalize #t))
                     (list st (car vals) (cadr vals)))))

          (receive (st out err)
              (run-runner `("--srcdir" ,work "--gosh" ,gosh-bin "env-check")
                          :cwd work
                          :set-env '(("SXMML_SXLC" . "/custom/sxlc")
                                     ("GAUCHE_DYNLOAD_PATH" . "/custom/lib")))
            (let1 vals (call-with-input-file env-out read)
              (test* "設定済みの SXMML_SXLC と GAUCHE_DYNLOAD_PATH を上書きしない"
                     '(0 "/custom/sxlc" "/custom/lib")
                     (list st (car vals) (cadr vals)))))

          ;; build/ がないソース外ビルド配置（カレント直下に sxlc と sxmml_native.so）
          (remove-directory* (build-path work "build"))
          (let ([direct-sxlc (build-path work "sxlc")]
                [direct-so (build-path work "sxmml_native.so")])
            (with-output-to-file direct-sxlc (^[] (display "#!/bin/sh\nexit 0\n")))
            (sys-chmod direct-sxlc #o755)
            (with-output-to-file direct-so (^[] (display "")))
            (receive (st out err)
                (run-runner `("--srcdir" ,work "--gosh" ,gosh-bin "env-check")
                            :cwd work
                            :unset-env '("SXMML_SXLC" "GAUCHE_DYNLOAD_PATH"))
              (let1 vals (call-with-input-file env-out read)
                (test* "build/ がなければカレント直下の sxlc と共有ライブラリから補完する"
                       (list 0
                             (sys-normalize-pathname direct-sxlc :absolute #t :canonicalize #t)
                             (sys-normalize-pathname work :absolute #t :canonicalize #t))
                       (list st (car vals) (cadr vals)))))))
      (remove-directory* work))))

(test-end :exit-on-failure #t)
