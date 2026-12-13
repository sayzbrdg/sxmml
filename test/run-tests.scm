#!/usr/bin/env gosh
;;;
;;; sxmml テスト実行ランナー
;;;
;;; 規約:
;;;   - $(srcdir)/test/test-*.scm を自動検出する（test-helpers.scm を先頭、残りは辞書順）。
;;;   - テスト用補助モジュールおよび本ファイル自身は test- 接頭辞を付けず自動除外する。
;;;   - $(srcdir)/tools/test-*.scm が存在するときだけ末尾に辞書順で追加する。
;;;   - 各テストファイルは (test-end :exit-on-failure #t) で終了し、失敗時に非 0 で終了する。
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
     "  --srcdir=DIR    ソースルートディレクトリ（既定: .）"
     "  --gosh=PATH     テスト実行に使う gosh（既定: 起動中の gosh）"
     "  --log=FILE      各テストの標準出力を書き出すログファイル"
     "  --fail-fast     最初の失敗スイートで停止する"
     "  --list          実行対象の Scheme テスト一覧を表示して終了する"
     "  -h, --help      このヘルプを表示して終了する"
     ""
     "TEST には test- と .scm を省いた名前、またはテストファイルのパスを指定する。")))

(define (default-gosh)
  (let1 cmd (os-command-line)
    (if (and (pair? cmd) (string? (car cmd)) (not (string-null? (car cmd))))
      (car cmd)
      "gosh")))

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
         [tools-dir (build-path srcdir "tools")]
         [tools-names (if (file-is-directory? tools-dir)
                        (sort
                         (filter (^[name]
                                   (and (string-prefix? "test-" name)
                                        (string-suffix? ".scm" name)
                                        (file-is-regular? (build-path tools-dir name))))
                                 (directory-list tools-dir :children? #t))
                         string<?)
                        '())]
         [tools-entries (map (^[name]
                               (cons (string-append "tools/" name)
                                     (build-path tools-dir name)))
                             tools-names)])
    (append entries tools-entries)))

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
    (or (and short (string=? norm short))
        (string=? norm rel)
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

(define (run-one-scheme-test gosh srcdir full log-port)
  (let* ([cmd (list gosh "-I." (string-append "-I" srcdir) full)]
         [p (if log-port
              (run-process cmd :output log-port :wait #t)
              (run-process cmd :wait #t))])
    (when log-port (flush log-port))
    (process-exit-status p)))

(define (run-scheme-tests srcdir gosh log-path fail-fast? targets)
  (let ([total (length targets)]
        [passed 0]
        [failures '()])
    (define (run-loop log-port)
      (let loop ([rest targets])
        (unless (null? rest)
          (let* ([entry (car rest)]
                 [rel (car entry)]
                 [full (cdr entry)]
                 [raw (run-one-scheme-test gosh srcdir full log-port)])
            (if (and (sys-wait-exited? raw) (zero? (sys-wait-exit-status raw)))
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
         [help?     "h|help" #f]
         [else (opt . _)
               (format (current-error-port) "error: unknown option: ~a~%" opt)
               (usage (current-error-port))
               (exit 2)]
         . rest)
      (when help?
        (usage (current-output-port))
        (exit 0))
      (let* ([discovered (discover-scheme-tests srcdir)]
             [targets (select-tests discovered rest)])
        (when list-only
          (for-each (^[e] (display (car e)) (newline)) targets)
          (exit 0))
        (when (null? targets)
          (format (current-error-port) "error: no test files found under ~a~%" srcdir)
          (exit 1))
        (exit (run-scheme-tests srcdir gosh log-path fail-fast targets))))))
