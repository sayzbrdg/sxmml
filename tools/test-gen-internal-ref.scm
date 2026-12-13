;;;
;;; 内部リファレンス自動生成ツール (tools/gen-internal-ref.scm) のテスト
;;;

(use gauche.test)
(use gauche.process)
(use file.util)
(use srfi.1)
(use srfi.13)

(test-start "tools/gen-internal-ref")

(let* ([repo-root (sys-normalize-pathname
                   (build-path (sys-dirname (current-load-path)) "..")
                   :absolute #t :canonicalize #t)]
       [tool (build-path repo-root "tools" "gen-internal-ref.scm")]
       [gosh-bin (let1 invoked (car (os-command-line))
                   (sys-normalize-pathname
                    (if (string-scan invoked "/")
                      invoked
                      (or (find-file-in-paths invoked :pred file-is-executable?) invoked))
                    :absolute #t :canonicalize #t))])

  (define (run-gen srcdir extra-args)
    (let* ([io-dir (sys-mkdtemp (build-path (temporary-directory) "sxmml-genref-io"))]
           [out-file (build-path io-dir "stdout.txt")]
           [err-file (build-path io-dir "stderr.txt")])
      (unwind-protect
          (let* ([cmd `(,gosh-bin ,(string-append "-I" srcdir) ,tool "--srcdir" ,srcdir ,@extra-args)]
                 [p (run-process cmd :output out-file :error err-file :wait #t)]
                 [raw (process-exit-status p)]
                 [st (cond [(sys-wait-exited? raw) (sys-wait-exit-status raw)]
                           [(sys-wait-signaled? raw) (list 'signal (sys-wait-termsig raw))]
                           [else (list 'status raw)])])
            (values st
                    (if (file-exists? out-file) (file->string out-file) "")
                    (if (file-exists? err-file) (file->string err-file) "")))
        (remove-directory* io-dir))))

  (define (write-text path text)
    (make-directory* (sys-dirname path))
    (with-output-to-file path (^[] (display text))))

  ;; フィクスチャを用いた単体テスト
  (let ([work (sys-mkdtemp (build-path (temporary-directory) "sxmml-genref-test"))])
    (unwind-protect
        (begin
          ;; sxmml/alpha.scm: 手続き・パラメータ・別名・クラス・マクロ・コンディション・レコード・メソッド
          (write-text
           (build-path work "sxmml" "alpha.scm")
           (string-join
            '(";;; ライセンスヘッダ相当"
              ""
              "(define-module sxmml.alpha"
              "  (use gauche.record)"
              "  (export alpha-fn alpha-param alpha-alias <alpha-base> <alpha-sub>"
              "          alpha-macro"
              "          <alpha-err> alpha-err? alpha-err-info"
              "          make-alpha-rec alpha-rec? alpha-rec-val"
              "          alpha-generic))"
              "(select-module sxmml.alpha)"
              ""
              ";;; 非公開ヘルパーは対象外"
              ""
              "(define (%private-helper x) x)"
              ""
              ";; 変換関数 `a->b` の説明。"
              ";;"
              ";; 2 段落目の補足。"
              "(define (alpha-fn x :optional (y #f)) (list x y))"
              ""
              ";; 動的パラメータの説明。"
              "(define alpha-param (make-parameter 10))"
              ""
              ";; `alpha-fn` の別名。"
              "(define alpha-alias alpha-fn)"
              ""
              ";; 基底クラスの説明。"
              "(define-class <alpha-base> ()"
              "  ([name :init-keyword :name :init-value #f]"
              "   [items :init-form (list)]"
              "   [flag :init-form #f]))"
              ""
              ";; 派生クラスの説明。"
              "(define-class <alpha-sub> (<alpha-base>)"
              "  ([extra :init-keyword :extra]))"
              ""
              ";; マクロの説明。`(alpha-macro expr)` の形で呼ぶ。"
              "(define-syntax alpha-macro"
              "  (syntax-rules ()"
              "    [(_ x) x]))"
              ""
              ";; コンディション型の説明。"
              "(define-condition-type <alpha-err> <error> alpha-err?"
              "  (info alpha-err-info))"
              ""
              ";; レコード型の説明。"
              "(define-record-type <alpha-rec> (make-alpha-rec val) alpha-rec?"
              "  (val alpha-rec-val))"
              ""
              ";; ジェネリック関数の説明。"
              "(define-method alpha-generic ((obj <object>)) #f)"
              "(define-method alpha-generic ((obj <alpha-base>)) 'base)"
              "")
            "\n"))

          ;; sxmml/native.scm + src/lib/sxmml_mocklib.scm: define-cproc 抽出の検証
          (write-text
           (build-path work "sxmml" "native.scm")
           (string-join
            '("(define-module sxmml.native"
              "  (export mock-native-op))"
              "(select-module sxmml.native)"
              "(eval '(define (mock-native-op items flag) (list items flag)) (current-module))"
              "")
            "\n"))
          (write-text
           (build-path work "src" "lib" "sxmml_mocklib.scm")
           (string-join
            '("(in-module sxmml.native)"
              "(inline-stub"
              " (.include \"mock.h\")"
              " ;; ネイティブ処理の説明。"
              " (define-cproc mock-native-op (items::<vector> flag::<boolean>)"
              "   (return SCM_UNDEFINED)))"
              "")
            "\n"))

          ;; sxmml/backend/beta.scm: バックエンドモジュール
          (write-text
           (build-path work "sxmml" "backend" "beta.scm")
           (string-join
            '("(define-module sxmml.backend.beta"
              "  (export beta-run!))"
              "(select-module sxmml.backend.beta)"
              ""
              ";; 出力を実行する。"
              "(define (beta-run! env) env)"
              "")
            "\n"))

          ;; 手書きテンプレート（マーカー付き）
          (write-text
           (build-path work "doc" "internal-reference" "alpha.adoc")
           (string-join
            '("= `sxmml.alpha` の試験モジュール"
              ":toc: left"
              ""
              "手書きの前半解説。"
              ""
              "// BEGIN AUTO-GENERATED API"
              "// END AUTO-GENERATED API"
              ""
              "== 内部設計"
              ""
              "手書きの後半解説。"
              "")
            "\n"))
          (write-text
           (build-path work "doc" "internal-reference" "native.adoc")
           (string-join
            '("= `sxmml.native` の試験 C 接続"
              ":toc: left"
              ""
              "// BEGIN AUTO-GENERATED API"
              "// END AUTO-GENERATED API"
              "")
            "\n"))
          (write-text
           (build-path work "doc" "internal-reference" "beta.adoc")
           (string-join
            '("= `sxmml.backend.beta` の試験バックエンド"
              ":toc: left"
              ""
              "// BEGIN AUTO-GENERATED API"
              "// END AUTO-GENERATED API"
              "")
            "\n"))
          (write-text
           (build-path work "doc" "internal-reference" "index.adoc")
           (string-join
            '("= 試験用内部リファレンス"
              ":toc: left"
              ""
              "冒頭の手書き導入文。"
              ""
              "// BEGIN AUTO-GENERATED INDEX"
              "// END AUTO-GENERATED INDEX"
              "")
            "\n"))

          ;; 1. 生成の実行
          (receive (st out err) (run-gen work '())
            (test* "正常フィクスチャで生成が成功する" 0 st))

          (let ([alpha-doc (file->string (build-path work "doc" "internal-reference" "alpha.adoc"))]
                [native-doc (file->string (build-path work "doc" "internal-reference" "native.adoc"))]
                [index-doc (file->string (build-path work "doc" "internal-reference" "index.adoc"))])
            (test* "手書き前半・後半が保持され非公開ヘルパーは出力されない"
                   '(#t #t #f)
                   (list (boolean (string-contains alpha-doc "手書きの前半解説。"))
                         (boolean (string-contains alpha-doc "手書きの後半解説。"))
                         (boolean (string-contains alpha-doc "%private-helper"))))

            (test* "手続き・パラメータ・別名・クラス・マクロ・コンディション・レコード・ジェネリックが出力される"
                   '(#t #t #t #t #t #t #t #t #t #t #t #t)
                   (list (boolean (string-contains alpha-doc "[[ref-alpha-alpha-fn]]"))
                         (boolean (string-contains alpha-doc "(alpha-fn x :optional (y #f))"))
                         (boolean (string-contains alpha-doc "変換関数 `++a->b++` の説明。\n\n2 段落目の補足。"))
                         (boolean (string-contains alpha-doc "(alpha-param [value])"))
                         (boolean (string-contains alpha-doc "alpha-alias"))
                         (boolean (string-contains alpha-doc "[[ref-alpha-class-alpha-sub]]"))
                         (boolean (string-contains alpha-doc "<alpha-base>"))
                         (boolean (string-contains alpha-doc "`:init-keyword`"))
                         (boolean (string-contains alpha-doc "初期式 `++#f++`"))
                         (boolean (string-contains alpha-doc "[[ref-alpha-alpha-err-p]]"))
                         (boolean (string-contains alpha-doc "[[ref-alpha-make-alpha-rec]]"))
                         (boolean (string-contains alpha-doc "alpha-generic"))))

            (test* "sxmml.native の define-cproc から引数とコメントを抽出する"
                   '(#t #t #t)
                   (list (boolean (string-contains native-doc "[[ref-native-mock-native-op]]"))
                         (boolean (string-contains native-doc "(mock-native-op items flag)"))
                         (boolean (string-contains native-doc "ネイティブ処理の説明。"))))

            (test* "index.adoc に導入文・種別件数・目次・公開シンボル索引が出力される"
                   '(#t #t #t #t #t #t #f)
                   (list (boolean (string-contains index-doc "冒頭の手書き導入文。"))
                         (boolean (string-contains index-doc "全 3 モジュールの公開定義（手続き 11 件、クラス 3 件、マクロ 1 件、合計 15 件）"))
                         (boolean (string-contains index-doc "xref:alpha.adoc[`sxmml.alpha`]"))
                         (boolean (string-contains index-doc "xref:beta.adoc[`sxmml.backend.beta`]"))
                         (boolean (string-contains index-doc "xref:alpha.adoc#ref-alpha-alpha-rec-val["))
                         (boolean (string-contains index-doc "xref:beta.adoc#ref-beta-beta-run-bang["))
                         (boolean (string-contains index-doc "定数")))))

          ;; 2. 生成直後の --check は成功する
          (receive (st out err) (run-gen work '("--check"))
            (test* "生成直後の --check は終了値 0" 0 st))

          ;; 3. 自動生成領域に差分があると --check は終了値 1 かつファイルを書き換えない
          (let* ([beta-path (build-path work "doc" "internal-reference" "beta.adoc")]
                 [orig (file->string beta-path)]
                 [tampered (regexp-replace #/出力を実行する。/ orig "古い説明。")])
            (write-text beta-path tampered)
            (receive (st out err) (run-gen work '("--check"))
              (test* "差分ありの --check は終了値 1 でファイルを変更しない"
                     (list 1 tampered)
                     (list st (file->string beta-path))))
            (write-text beta-path orig))

          ;; 4. マーカー欠損時はエラー終了値 1 とマーカー診断を返す
          (let* ([beta-path (build-path work "doc" "internal-reference" "beta.adoc")]
                 [orig (file->string beta-path)])
            (write-text beta-path "= `sxmml.backend.beta` の試験バックエンド\n\nマーカーなし\n")
            (receive (st out err) (run-gen work '("--check"))
              (test* "マーカー欠損時は終了値 1 で診断を出す"
                     '(1 #t)
                     (list st (boolean (string-contains err "BEGIN AUTO-GENERATED API")))))
            (write-text beta-path orig))

          ;; 5. 公開定義の直前 ;; コメント欠落（空行あり・空 ;; のみ）はエラー終了値 1 と欠落診断を返す
          (let* ([beta-scm (build-path work "sxmml" "backend" "beta.scm")]
                 [orig (file->string beta-scm)])
            (write-text beta-scm
                        (string-join
                         '("(define-module sxmml.backend.beta"
                           "  (export beta-run!))"
                           "(select-module sxmml.backend.beta)"
                           ""
                           ";; 空行を挟んだコメントはドキュメントコメントにならない"
                           ""
                           "(define (beta-run! env) env)"
                           "")
                         "\n"))
            (receive (st out err) (run-gen work '("--check"))
              (test* "公開定義の直前 ;; 欠落（空行挟み）は終了値 1 で診断を出す"
                     '(1 #t)
                     (list st (boolean (string-contains err "missing ;; doc comment")))))
            (write-text beta-scm
                        (string-join
                         '("(define-module sxmml.backend.beta"
                           "  (export beta-run!))"
                           "(select-module sxmml.backend.beta)"
                           ""
                           ";;"
                           "(define (beta-run! env) env)"
                           "")
                         "\n"))
            (receive (st out err) (run-gen work '("--check"))
              (test* "空の ;; 行のみのコメントも未記載エラーになる"
                     '(1 #t)
                     (list st (boolean (string-contains err "missing ;; doc comment")))))
            ;; 6. アンカー衝突検出（foo? と foo-p）
            (write-text beta-scm
                        (string-join
                         '("(define-module sxmml.backend.beta"
                           "  (export beta? beta-p))"
                           "(select-module sxmml.backend.beta)"
                           ""
                           ";; 述語。"
                           "(define (beta? x) x)"
                           ";; 衝突する名前。"
                           "(define (beta-p x) x)"
                           "")
                         "\n"))
            (receive (st out err) (run-gen work '("--check"))
              (test* "アンカー衝突時は終了値 1 で診断を出す"
                     '(1 #t)
                     (list st (boolean (string-contains err "anchor collision")))))
            (write-text beta-scm orig))

          ;; 7. CLI オプション（--help は終了値 0、未知オプションは終了値 2）
          (receive (st out err) (run-gen work '("--help"))
            (test* "--help は終了値 0 で使い方を表示する"
                   '(0 #t)
                   (list st (boolean (string-contains out "Usage:")))))
          (receive (st out err) (run-gen work '("--no-such-option"))
            (test* "未知オプションは終了値 2" 2 st)))
      (remove-directory* work)))

  ;; 現行リポジトリ全体に対する同期チェック（読み取り専用）
  (receive (st out err) (run-gen repo-root '("--check"))
    (test* "現行リポジトリの内部リファレンスがソースと同期している" 0 st)))

(test-end :exit-on-failure #t)
