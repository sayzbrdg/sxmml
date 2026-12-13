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

  (define (run-runner args :key (cwd repo-root))
    (let* ([io-dir (sys-mkdtemp (build-path (temporary-directory) "sxmml-runner-io"))]
           [out-file (build-path io-dir "stdout.txt")]
           [err-file (build-path io-dir "stderr.txt")])
      (unwind-protect
          (let* ([p (run-process `(,gosh-bin ,runner ,@args)
                                 :directory cwd
                                 :output out-file :error err-file :wait #t)]
                 [raw (process-exit-status p)]
                 [st (cond [(sys-wait-exited? raw) (sys-wait-exit-status raw)]
                           [(sys-wait-signaled? raw) (list 'signal (sys-wait-termsig raw))]
                           [else (list 'status raw)])])
            (values st
                    (if (file-exists? out-file) (file->string out-file) "")
                    (if (file-exists? err-file) (file->string err-file) "")))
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

  ;; 自動検出・実行順・--list・--log・絞り込み（test- 省略名とパス）・tools あり/なし・失敗継続/--fail-fast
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
          ;; 補助モジュールとランナー本体（test- 接頭辞なし）は自動除外される
          (with-output-to-file (build-path srcdir "test" "helper-util.scm")
            (^[] (display "(error \"should not run\")\n")))
          (with-output-to-file (build-path srcdir "test" "run-tests.scm")
            (^[] (display "(error \"should not run\")\n")))
          (write-dummy-test (build-path srcdir "test" "test-b.scm") "test-b" record)
          (write-dummy-test (build-path srcdir "test" "test-a.scm") "test-a" record)
          (write-dummy-test (build-path srcdir "test" "test-helpers.scm") "test-helpers" record)
          (with-output-to-file (build-path srcdir "tools" "gen-internal-ref.scm")
            (^[] (display "(error \"should not run\")\n")))
          (write-dummy-test (build-path srcdir "tools" "test-measure-optimize.scm")
                            "measure-optimize" record)
          (write-dummy-test (build-path srcdir "tools" "test-gen-internal-ref.scm")
                            "gen-internal-ref" record)

          (receive (st out err) (run-runner `("--srcdir" ,srcdir "--list") :cwd builddir)
            (test* "--list は test-helpers 先頭・辞書順・tools/test-* 末尾辞書順で列挙する"
                   '(0 ("test/test-helpers.scm"
                        "test/test-a.scm"
                        "test/test-b.scm"
                        "tools/test-gen-internal-ref.scm"
                        "tools/test-measure-optimize.scm"))
                   (list st (remove string-null? (string-split out #\newline)))))

          ;; 空白を含むソース外ディレクトリでの全実行と --log 互換
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--gosh" ,gosh-bin "--log" ,logfile) :cwd builddir)
            (let1 log-lines (read-lines-if-exists logfile)
              (test* "全実行は所定順で実行し終了値0かつログ末尾が passed."
                     '(0 ("test-helpers" "test-a" "test-b" "gen-internal-ref" "measure-optimize") "passed.")
                     (list st (read-lines-if-exists record)
                           (and (pair? log-lines) (last log-lines))))))

          ;; 絞り込み指定（test- 省略名とパス：相対・./付き・..含む絶対パス・重複排除）
          (remove-files record)
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--gosh" ,gosh-bin
                            "./test/test-b.scm"
                            ,(build-path srcdir "test" ".." "test" "test-a.scm")
                            "helpers"
                            "measure-optimize"
                            "a" "test/test-b.scm")
                          :cwd builddir)
            (test* "引数による絞り込みは省略名とパスで指定順・重複排除して実行する"
                   '(0 ("test-b" "test-a" "test-helpers" "measure-optimize"))
                   (list st (read-lines-if-exists record))))

          ;; 既定 --srcdir . で絶対パスを渡しても一致する
          (receive (st out err)
              (run-runner `("--list" ,(build-path srcdir "test" "test-a.scm")) :cwd srcdir)
            (test* "既定 --srcdir . でも絶対パス指定が一致する"
                   '(0 ("test/test-a.scm"))
                   (list st (remove string-null? (string-split out #\newline)))))

          ;; 使用法エラーはすべて終了値 2（ベース名のみの指定も対象外）
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "no-such-suite") :cwd builddir)
            (test* "存在しないテスト名は終了値 2" 2 st))
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "test-a") :cwd builddir)
            (test* "パスでも省略名でもない指定は終了値 2" 2 st))
          (receive (st out err)
              (run-runner `("--srcdir" ,srcdir "--unknown-flag") :cwd builddir)
            (test* "未知オプションは終了値 2" 2 st))
          (receive (st out err)
              (run-runner '("--srcdir") :cwd builddir)
            (test* "値必須オプションの値欠落は終了値 2" 2 st))

          ;; tools/ がない場合は tools/test-measure-optimize.scm を自動スキップ
          (remove-directory* (build-path srcdir "tools"))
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
      (remove-directory* work))))

(test-end :exit-on-failure #t)
