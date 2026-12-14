;;;
;;; sxmml.environmentの検査
;;;

(use gauche.test)

(test-start "sxmml.environment")
(use sxmml.environment)
(test-module 'sxmml.environment)
(use sxmml)
(use sxmml.form)
(use sxmml.backend.pmd)
(use sxmml.backend.pmd-source)
(use gauche.process)
(use file.util)
(use test.helpers)
(use util.match)

(test* "ソースで既定の出力先を指定していなければ#fを返す" #f
       (parameterize ([sxmml-environment (make <sxmml-environment>)])
         (sxmml-default-output-path-get)))
(test* "指定した既定の出力先を正規化せずに取得する" "./song-hard.mml"
       (parameterize ([sxmml-environment (make <sxmml-environment>)])
         (sxmml-default-output-path-set! "./song-hard.mml")
         (sxmml-default-output-path-get)))
(test* "既定の出力先は最後の指定を取得する" "song-hard.mml"
       (parameterize ([sxmml-environment (make <sxmml-environment>)])
         (sxmml-default-output-path-set! "song-soft.mml")
         (sxmml-default-output-path-set! "song-hard.mml")
         (sxmml-default-output-path-get)))
(test* "#fで既定の出力先の指定を解除する" #f
       (parameterize ([sxmml-environment (make <sxmml-environment>)])
         (sxmml-default-output-path-set! "song-hard.mml")
         (sxmml-default-output-path-set! #f)
         (sxmml-default-output-path-get)))
(test* "既定の出力先が文字列でも#fでもなければ値エラーにする"
       '(#t "invalid default output path: 17 (expected a string or #f)")
       (parameterize ([sxmml-environment (make <sxmml-environment>)])
         (guard (e [else (list (sxmml-value-error? e) (condition-message e))])
           (sxmml-default-output-path-set! 17))))

;; 利用者定義の設定は、現在の楽曲環境ごとに保持する。
(test* "未登録の設定と登録済みの#fを区別する" '(#t #f)
       (parameterize ([sxmml-environment (make <sxmml-environment>)])
         (let1 absent (sxmml-option-get 'missing)
           (sxmml-option-set! 'enabled #f)
           (list (undefined? absent) (sxmml-option-get 'enabled)))))
(test* "同じ設定名へ異なる種類の値を登録し直せる" '(9 10)
       (parameterize ([sxmml-environment (make <sxmml-environment>)])
         (sxmml-option-set! 'mix 8)
         (sxmml-option-set! 'mix '(9 10))
         (sxmml-option-get 'mix)))
(test* "設定名の大文字と小文字を区別する" '(soft hard)
       (parameterize ([sxmml-environment (make <sxmml-environment>)])
         (sxmml-option-set! 'mix 'soft)
         (sxmml-option-set! 'MIX 'hard)
         (list (sxmml-option-get 'mix) (sxmml-option-get 'MIX))))
(test* "別の楽曲環境の設定は共有せず、元の環境へ戻ると元の値を取得する"
       '((#t hard) soft)
       (parameterize ([sxmml-environment (make <sxmml-environment>)])
         (sxmml-option-set! 'mix 'soft)
         (let1 inner
             (parameterize ([sxmml-environment (make <sxmml-environment>)])
               (let1 absent (sxmml-option-get 'mix)
                 (sxmml-option-set! 'mix 'hard)
                 (list (undefined? absent) (sxmml-option-get 'mix))))
           (list inner (sxmml-option-get 'mix)))))
(test* "モードを変更しても利用者定義の設定を保持する" '(hard hard)
       (parameterize ([sxmml-environment (make <sxmml-environment>)])
         (sxmml-option-set! 'variant 'hard)
         (sxmml-mode-select! 'pmd)
         (let1 first (sxmml-option-get 'variant)
           (sxmml-mode-select! 'pmd3)
           (list first (sxmml-option-get 'variant)))))
(test* "設定の取得名がsymbolでなければ値エラーにする"
       '(#t "invalid option name: \"mix\" (expected a symbol)")
       (guard (e [else (list (sxmml-value-error? e) (condition-message e))])
         (sxmml-option-get "mix")))
(test* "設定の登録名がsymbolでなければ値エラーにする"
       '(#t "invalid option name: \"mix\" (expected a symbol)")
       (guard (e [else (list (sxmml-value-error? e) (condition-message e))])
         (sxmml-option-set! "mix" 8)))

(for-each
 (match-lambda
   [(kind set-proc get-proc bad message)
    (test* #"~|kind|の非リスト登録を拒否し、元の定義を保持する"
           (list #t message '(1 2 3 4))
           (parameterize ([sxmml-environment (make <sxmml-environment>)])
             (set-proc 'X1 'default '(1 2 3 4))
             (let1 e (guard (e [else e]) (set-proc 'X1 'default bad) #f)
               (list (and e (sxmml-value-error? e))
                     (and e (condition-message e))
                     (slot-ref (get-proc 'X1) 'value)))))])
 `(("LFO" ,sxmml-lfo-set! ,sxmml-lfo-get 17
    "invalid LFO values: X1 is 17 (expected a proper list)")
   ("エンベロープ" ,sxmml-envelope-set! ,sxmml-envelope-get (1 . 2)
    "invalid envelope values: X1 is (1 . 2) (expected a proper list)")))

(let* ([workdir (sys-mkdtemp (build-path (temporary-directory) "sxmml-test"))])
  (define (work-file name) (build-path workdir name))
  ;; name.sxl に text を書いて返す
  (define (source-output name text)
    (rlet1 source (work-file #"~|name|.sxl")
      (with-output-to-file source (^[] (display text)))))
  (unwind-protect
      (begin
        (let ()
          (define (named-load label text table)
            (let1 source (source-output label text)
              (parameterize ([sxmml-environment (make <sxmml-environment>)])
                (let ([result #f])
                  (let1 warnings
                      (call-with-output-string
                       (^p (with-error-to-port p
                             (^[] (set! result
                                       (guard (e [else e])
                                         (load source)
                                         (slot-ref (sxmml-environment) table)))))))
                    (list source result warnings))))))
          (define (named-object r id)
            (and (hash-table? (cadr r)) (hash-table-get (cadr r) id #f)))
          (define (lfo-report r id)
            (and-let1 obj (named-object r id)
              (list (slot-ref obj 'id) (slot-ref obj 'type) (slot-ref obj 'value) (caddr r))))
          (define (name-error macro value expected)
            #"invalid ~|macro| name: ~|value| (expected ~|expected|)")
          (dolist [case '((define-lfo lfo triangle) (define-envelope envelope default))]
            (let* ([macro (car case)] [table (cadr case)] [type (caddr case)]
                   [r (named-load #"~|macro|-generated"
                        #"(let ([depth 7])\n (define-syntax inner-name (syntax-rules () [(_) (~|macro| FIXED ~|type| (list 1 2 depth 4))]))\n (define-syntax outer-name (syntax-rules () [(_) (inner-name)]))\n (outer-name))\n" table)])
              (test* #"利用者マクロから~|macro|の固定名と種類を登録する"
                     (list 'FIXED type '(1 2 7 4) "") (lfo-report r 'FIXED))
              (test* #"~|macro|の数値名0をsymbolで登録する"
                     '(|0| default (1 2 3 4) "")
                     (lfo-report (named-load #"~|macro|-number" #"(~|macro| 0 (list 1 2 3 4))\n" table) '|0|))))
          (dolist [case `((define-lfo lfo "\"L1\"" #f "a symbol or number")
                          (define-envelope envelope "#t" #f "a symbol or number")
                          (define-lfo lfo "|a b|" #f "a non-empty name without whitespace or braces")
                          (define-envelope envelope "|a{b}|" #f "a non-empty name without whitespace or braces")
                          (define-lfo lfo "L1" "\"triangle\"" "a symbol"))]
            (let* ([macro (car case)] [table (cadr case)] [name (caddr case)]
                   [type (list-ref case 3)] [expected (list-ref case 4)]
                   [type-text (or type "")]
                   [r (named-load #"~|macro|-invalid-~|name|"
                        #"; name\n(begin\n (~|macro| ~|name| ~|type-text| (1 2 3 4))\n 1)\n" table)]
                   [e (cadr r)]
                   [shown (format #f "~s" (read-from-string (or type name)))])
              (test* #"~|macro|の不正な名前または種類を位置付きで拒否する: ~|name| ~|type|"
                     (list #t (if type
                                #"invalid ~|macro| type: ~|shown| (expected ~|expected|)"
                                (name-error macro shown expected)) #"~(car r):3")
                     (if (sxmml-error? e)
                       (list (sxmml-form-syntax-error? e) (condition-message e)
                             (and (sxmml-source-context? e) (sxmml-source-context-location e)))
                       '(registered)))))
          (let1 r (named-load "key-generated"
                    "(define-syntax generated-title (syntax-rules () [(_) (define-metadata TITLE \"song\")]))\n(generated-title)\n" 'metadata)
            (test* "利用者マクロのメタデータキーを小文字のsymbolにする"
                   "song" (named-object r 'title)))
          (let1 r (named-load "key-old-generated"
                    "; memo\n(define-syntax generated-memo (syntax-rules () [(_) (define-metadata MEMO (\"a\"))]))\n(generated-memo)\n" 'metadata)
            (test* "利用者マクロの旧メタデータ書式も正規化したキーで一度警告する"
                   (list '("a") (list #"warning: ~(car r):3: (define-metadata memo (\"...\" ...)) is deprecated; use (list \"...\" ...) or '(\"...\" ...)"))
                   (list (named-object r 'memo)
                         (filter #/^warning:/ (string-split (caddr r) "\n")))))
          (dolist [key '("0" "\"title\"" "#t" "(a b)")]
            (let* ([r (named-load #"key-invalid-~|key|"
                        #"; key\n(begin\n (define-metadata ~|key| \"song\")\n 1)\n" 'metadata)]
                   [e (cadr r)])
              (test* #"不正なメタデータキーを位置付きで拒否する: ~|key|"
                     (list #t #"invalid define-metadata key: ~|key| (expected a symbol)" #"~(car r):3")
                     (if (sxmml-error? e)
                       (list (sxmml-form-syntax-error? e) (condition-message e)
                             (and (sxmml-source-context? e) (sxmml-source-context-location e)))
                       '(registered)))))
          (let* ([r (named-load "track-generated"
                     "(define-syntax generated-track (syntax-rules () [(_) (define-track FIXED)]))\n(generated-track)\n" 'track)]
                 [ctx (named-object r 'FIXED)])
            (test* "利用者マクロの単一トラック名はsymbolになりpartは未指定となる"
                   '(FIXED #f)
                   (and ctx (list (slot-ref ctx 'track) (slot-ref ctx 'part)))))
          (let* ([r (named-load "tracks-generated"
                     "(define recorded-order '())\n(define-syntax generated-tracks (syntax-rules () [(_) (define-track (FIRST SECOND) :volume-delta (let1 exists (boolean (sxmml-track-get 'SECOND)) (set! recorded-order (cons exists recorded-order)) (if exists 1 2)))]))\n(generated-tracks)\n" 'track)]
                 [first (named-object r 'FIRST)] [second (named-object r 'SECOND)])
            (test* "利用者マクロの複数トラック名を保ちパラメータを指定順に評価する"
                   '(FIRST SECOND #f #f (#f #f))
                   (and first second
                        (list (slot-ref first 'track) (slot-ref second 'track)
                              (slot-ref first 'part) (slot-ref second 'part)
                              (reverse (eval 'recorded-order (interaction-environment)))))))
          (dolist [case '(("0" "0") ("\"G\"" "\"G\"") ("(G 0)" "0"))]
            (let* ([name (car case)] [r (named-load #"track-invalid-~|name|"
                                        #"; track\n(begin\n (define-track ~|name|)\n 1)\n" 'track)]
                   [e (cadr r)])
              (test* #"不正なトラック名を位置付きで拒否する: ~|name|"
                     (list #t #"invalid define-track name: ~(cadr case) (expected a symbol)" #"~(car r):3")
                     (if (sxmml-error? e)
                       (list (sxmml-form-syntax-error? e) (condition-message e)
                             (and (sxmml-source-context? e) (sxmml-source-context-location e)))
                       '(registered)))))
          (let* ([r (named-load "track-space" "(define-track |a b|)\n" 'track)]
                 [ctx (named-object r '|a b|)])
            (test* "トラック名にはMML用定義名の文字制限を適用しない"
                   '|a b| (and ctx (slot-ref ctx 'track))))
          (test* "直接のLFO・エンベロープ登録とメタデータ設定は名前制限を追加しない"
                 '(|a b| |a b| "song")
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (sxmml-lfo-set! '|a b| 'default '(1 2 3 4))
                   (sxmml-envelope-set! '|a b| 'default '(1 2 3 4))
                   (sxmml-metadata-set! '|a b| "song")
                   (list (slot-ref (sxmml-lfo-get '|a b|) 'id)
                         (slot-ref (sxmml-envelope-get '|a b|) 'id)
                         (sxmml-metadata-get '|a b|)))))
        (let ()
          (define (with-tracks thunk)
            (parameterize ([sxmml-environment (make <sxmml-environment>)]) (thunk)))
          (define (caught thunk) (guard (e [else e]) (thunk) #f))
          (define (track-load label text)
            (let1 source (source-output label text)
              (with-tracks
               (^[] (list source (caught (^[] (load source))) (sxmml-environment))))))
          (define (loaded-track r name)
            (hash-table-get (slot-ref (caddr r) 'track) name #f))
          (define (diagnostic r predicate)
            (let1 e (cadr r)
              (and (sxmml-error? e)
                   (list (predicate e) (condition-message e)
                         (and (sxmml-source-context? e) (sxmml-source-context-location e))))))
          (test* "単一トラックの明示partと設定を使用する"
                 '(melody A 3)
                 (let* ([r (track-load "track-part" "(define-track melody :part 'A :volume-delta 3)\n")]
                        [ctx (loaded-track r 'melody)])
                   (and ctx (map (cut slot-ref ctx <>) '(track part volume-delta)))))
          (test* "登録手続きの既定partは未指定で未登録contextは変更しない"
                 '(#f #f)
                 (with-tracks
                  (^[] (sxmml-track-set! 'melody)
                    (list (slot-ref (sxmml-track-get 'melody) 'part)
                          (slot-ref (make <sxmml-mml-context>) 'part)))))
          (test* "登録手続きでは異なる名前とpartを明示できる"
                 'A
                 (with-tracks
                  (^[] (sxmml-track-set! 'melody :part 'A)
                    (slot-ref (sxmml-track-get 'melody) 'part))))
          (test* "使用中partへの新規登録を拒否し既存contextとIRを保持する"
                 '(#t "invalid track melody part: A (already assigned to track A)" #t #t #f)
                 (with-tracks
                  (^[] (sxmml-track-set! 'A :part 'A)
                    (sxmml-ir-register! '(sample) 'A)
                    (let* ([ctx (sxmml-track-get 'A)] [ir (slot-ref ctx 'compiled-data)]
                           [e (caught (^[] (sxmml-track-set! 'melody :part 'A)))])
                      (list (sxmml-value-error? e) (and (sxmml-error? e) (condition-message e))
                            (eq? ctx (sxmml-track-get 'A)) (eq? ir (slot-ref ctx 'compiled-data))
                            (sxmml-track-get 'melody))))))
          (let1 r (track-load "track-part-conflict"
                    "(define-track A :part 'A)\n; duplicate\n(define-track melody :part 'A)\n")
            (test* "マクロのpart重複に定義位置を付ける"
                   (list #t "invalid track melody part: A (already assigned to track A)" #"~(car r):3")
                   (diagnostic r sxmml-value-error?)))
          (test* "同名同partの再定義は設定とMMLを引き継がない"
                 '(#f A 1 ())
                 (with-tracks
                  (^[] (sxmml-track-set! 'A :part 'A :volume-delta 4)
                    (sxmml-ir-register! '(sample) 'A)
                    (let1 old (sxmml-track-get 'A)
                      (sxmml-track-set! 'A :part 'A)
                      (let1 ctx (sxmml-track-get 'A)
                        (cons (eq? old ctx) (map (cut slot-ref ctx <>) '(part volume-delta compiled-data))))))))
          (test* "同名再定義で空きpartへ移り旧partを解放する"
                 '(B #f melody)
                 (with-tracks
                  (^[] (sxmml-track-set! 'melody :part 'A)
                    (sxmml-track-set! 'melody :part 'B)
                    (list (slot-ref (sxmml-track-get 'melody) 'part)
                          (sxmml-track-find 'A) (sxmml-track-find 'B)))))
          (test* "使用中partへの再定義を拒否し元の対応とIRを保持する"
                 '(#t #t #t A B)
                 (with-tracks
                  (^[] (sxmml-track-set! 'melody :part 'A)
                    (sxmml-track-set! 'harmony :part 'B)
                    (sxmml-ir-register! '(sample) 'melody)
                    (let* ([ctx (sxmml-track-get 'melody)] [ir (slot-ref ctx 'compiled-data)]
                           [e (caught (^[] (sxmml-track-set! 'melody :part 'B)))])
                      (list (sxmml-value-error? e) (eq? ctx (sxmml-track-get 'melody))
                            (eq? ir (slot-ref ctx 'compiled-data))
                            (slot-ref ctx 'part) (slot-ref (sxmml-track-get 'harmony) 'part))))))
          (test* "名前変更はcontextと全状態を保持し新名へMMLを追加できる"
                 '(#t #f melody P #t #t 8 6)
                 (with-tracks
                  (^[] (sxmml-track-set! 'A :part 'P :volume-delta 4)
                    (mml A "l8o5>c")
                    (let* ([ctx (sxmml-track-get 'A)] [ir (slot-ref ctx 'compiled-data)]
                           [slots '(part default-length volume-delta current-octave current-transpose
                                    current-ticks loop-exists compiled-data
                                    repeat-stack ticks-statistics)]
                           [state (map (cut slot-ref ctx <>) slots)])
                      (sxmml-track-rename! 'A 'melody)
                      (let1 preserved (equal? state (map (cut slot-ref ctx <>) slots))
                        (mml melody "d")
                        (list (eq? ctx (sxmml-track-get 'melody)) (sxmml-track-get 'A)
                              (slot-ref ctx 'track) (slot-ref ctx 'part) preserved
                              (eq? ir (car (slot-ref ctx 'compiled-data)))
                              (slot-ref ctx 'default-length) (slot-ref ctx 'current-octave)))))))
          (test* "利用者マクロで生成した名前をsymbolとして名前変更する"
                 '(#f melody #f)
                 (let* ([r (track-load "rename-generated"
                             "(define-track A)\n(define-syntax generated-rename (syntax-rules () [(_) (rename-track A melody)]))\n(generated-rename)\n")]
                        [ctx (loaded-track r 'melody)])
                   (and ctx (list (loaded-track r 'A) (slot-ref ctx 'track) (slot-ref ctx 'part)))))
          (test* "登録済み変更先への名前変更は両contextを保持して拒否する"
                 '(#t "invalid rename-track destination: B (already registered)" #t #t)
                 (with-tracks
                  (^[] (define-track (A B))
                    (let* ([a (sxmml-track-get 'A)] [b (sxmml-track-get 'B)]
                           [e (caught (^[] (sxmml-track-rename! 'A 'B)))])
                      (list (sxmml-value-error? e) (and (sxmml-error? e) (condition-message e))
                            (eq? a (sxmml-track-get 'A)) (eq? b (sxmml-track-get 'B)))))))
          (test* "未登録の変更元は参照エラーになり登録表を変更しない"
                 '(#t "undefined track: A" ())
                 (with-tracks
                  (^[] (let1 e (caught (^[] (sxmml-track-rename! 'A 'melody)))
                    (list (sxmml-reference-error? e) (and (sxmml-error? e) (condition-message e))
                          (sxmml-track-list))))))
          (test* "同名への名前変更も登録済み変更先として拒否する"
                 '(#t "invalid rename-track destination: A (already registered)" #t)
                 (with-tracks
                  (^[] (define-track A)
                    (let* ([ctx (sxmml-track-get 'A)]
                           [e (caught (^[] (sxmml-track-rename! 'A 'A)))])
                      (list (sxmml-value-error? e) (and (sxmml-error? e) (condition-message e))
                            (eq? ctx (sxmml-track-get 'A)))))))
          (dolist [case '(("arity" "(rename-track A)" "invalid rename-track form: expected (rename-track old-name new-name)")
                          ("source" "(rename-track 0 melody)" "invalid rename-track source: 0 (expected a symbol)")
                          ("destination" "(rename-track A \"melody\")" "invalid rename-track destination: \"melody\" (expected a symbol)"))]
            (let1 r (track-load #"rename-~(car case)" #"; rename\n(begin\n ~(cadr case)\n 1)\n")
              (test* #"名前変更マクロの誤りを位置付きで拒否する: ~(car case)"
                     (list #t (caddr case) #"~(car r):3")
                     (diagnostic r sxmml-form-syntax-error?))))
          (dolist [case '((0 melody "invalid rename-track source: 0 (expected a symbol)")
                          (A "melody" "invalid rename-track destination: \"melody\" (expected a symbol)"))]
            (test* #"名前変更手続きの名前の型を検査する: ~(car case)" '(#t #t ())
                   (with-tracks
                    (^[] (let1 e (caught (^[] (sxmml-track-rename! (car case) (cadr case))))
                      (list (sxmml-value-error? e)
                            (and (sxmml-error? e) (equal? (condition-message e) (caddr case)))
                            (sxmml-track-list)))))))
          (test* "削除したトラックのpartを別名で再利用できる"
                 '(#f harmony)
                 (with-tracks
                  (^[] (sxmml-track-set! 'melody :part 'A)
                    (sxmml-track-delete! 'melody)
                    (sxmml-track-set! 'harmony :part 'A)
                    (list (sxmml-track-get 'melody) (sxmml-track-find 'A)))))
          (test* "全消去後に名前とpartを再利用できる"
                 '(#f A #f)
                 (with-tracks
                  (^[] (sxmml-track-set! 'A :part 'P)
                    (sxmml-track-set! 'B :part 'Q)
                    (sxmml-track-clear!)
                    (sxmml-track-set! 'A :part 'Q)
                    (list (sxmml-track-get 'B) (sxmml-track-find 'Q) (sxmml-track-find 'P)))))
          (test* "直接編集でpartが重複しても検索時に拒否しない"
                 #t
                 (with-tracks
                  (^[] (define-track A :part 'A) (define-track B)
                    (slot-set! (sxmml-track-get 'B) 'part 'A)
                    (boolean (memq (sxmml-track-find 'A) '(A B))))))
          (test* "64組の異なるトラック名とpartを登録して検索できる"
                 #t
                 (with-tracks
                  (^[] (let1 pairs (map (^n (cons (string->symbol #"track~|n|")
                                                  (string->symbol #"part~|n|"))) (iota 64))
                    (for-each (^p (sxmml-track-set! (car p) :part (cdr p))) pairs)
                    (and (= 64 (length (sxmml-track-list)))
                         (every (^p (eq? (car p) (sxmml-track-find (cdr p)))) pairs))))))
          (let1 r (track-load "tracks-part"
                    "; tracks\n(begin\n (define-track (A B) :part (error \"評価しない\"))\n 1)\n")
            (test* "複数トラック形式のpart指定は登録前に構文エラーとする"
                   (list (list #t "invalid define-track form: :part requires a single track" #"~(car r):3") 0)
                   (list (diagnostic r sxmml-form-syntax-error?)
                         (hash-table-num-entries (slot-ref (caddr r) 'track)))))
          (let1 r (track-load "tracks-no-args"
                    "; tracks\n(begin\n (define-track)\n 1)\n")
            (test* "引数なしのdefine-trackは位置付きのフォーム構文エラーになる"
                   (list (list #t "invalid define-track form: expected (define-track track [option ...]) or (define-track (track ...) [option ...])" #"~(car r):3") 0)
                   (list (diagnostic r sxmml-form-syntax-error?)
                         (hash-table-num-entries (slot-ref (caddr r) 'track)))))
          (test* "複数登録の後続失敗時も先行成功分と既存所有者を保持する"
                 '(#t #t #f opn)
                 (with-tracks
                  (^[] (sxmml-track-set! 'melody :part 'A)
                    (let* ([ctx (sxmml-track-get 'melody)]
                           [e (caught (^[] (eval '(define-track (B A) :sound-source (if (sxmml-track-get 'B) 17 'opn)) (interaction-environment))))])
                      (list (sxmml-value-error? e) (eq? ctx (sxmml-track-get 'melody))
                            (sxmml-track-get 'A) (and-let1 b (sxmml-track-get 'B) (slot-ref b 'sound-source))))))))
        (test* "解像度の初期値と設定後の取得ができる"
               '(24 48)
               (parameterize ([sxmml-environment (make <sxmml-environment>)])
                 (let1 initial (sxmml-resolution-get)
                   (sxmml-resolution-set! 48)
                   (list initial (sxmml-resolution-get)))))
        (dolist [bad '(0 -1 1.5 24.0 "24" #f)]
          (test* #"不正な解像度は値エラーになる: ~bad"
                 (test-error <sxmml-value-error>
                             (format "invalid resolution: ~s (expected a positive integer)" bad))
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (sxmml-resolution bad))))
        (test* "空のdefine-trackはフォーム構文エラーになる"
               (test-error <sxmml-form-syntax-error> "define-track requires at least one track name")
               (eval '(define-track ()) (interaction-environment)))

        (test* "sxmml-output-file is not exported"
               #f
               (boolean (memq 'sxmml-output-file
                              (module-exports (find-module 'sxmml.environment)))))
        ;; 新書式は値の式を一度評価し、旧書式は要素の評価と位置付き警告を維持する。
        (let ()
          (define (load-result label text table)
            (let1 source (source-output label text)
              (parameterize ([sxmml-environment (make <sxmml-environment>)]
                             [sxmml-source-file source])
                (let ([result #f])
                  (let1 warnings
                      (call-with-output-string
                       (^p (with-error-to-port p
                             (^[] (set! result
                                       (guard (e [else e])
                                         (load source)
                                         (hash-table-get (slot-ref (sxmml-environment) table) 'X1 #f)))))))
                    (list source result (filter #/^warning:/ (string-split warnings "\n"))))))))
          (define (report r)
            (let1 obj (cadr r)
              (if (is-a? obj <condition>)
                (list 'error (condition-message obj) (caddr r))
                (list (slot-ref obj 'type) (slot-ref obj 'value) (caddr r)))))
          (define (old-warning macro id location)
            #"warning: ~|location|(~|macro| ~|id| (value ...)) is deprecated; use (list value ...)")
          (dolist [def '((define-lfo lfo "LFO") (define-envelope envelope "envelope"))]
            (match-let1 (macro table kind) def
              (let1 r (load-result #"~|macro|-evaluated"
                         #"(define %test-depth 3)\n(~macro X1 (1 2 %test-depth (+ 1 3)))\n" table)
                (test* #"~|macro|の旧書式は要素を評価し、定義位置で警告する"
                       (list 'default '(1 2 3 4) (list (old-warning macro 'X1 #"~(car r):2: ")))
                       (report r)))
              (let1 r (load-result #"~|macro|-type"
                         #"(define sw 1)\n(~macro X1 sw (1 2 3 4))\n" table)
                (test* #"~|macro|の種類はリテラルとして保持する"
                       (list 'sw '(1 2 3 4) (list (old-warning macro 'X1 #"~(car r):2: ")))
                       (report r)))
              (let1 r (load-result #"~|macro|-empty" #"(~macro X1 ())\n" table)
                (test* #"~|macro|の空の旧書式も登録して警告する"
                       (list 'default '() (list (old-warning macro 'X1 #"~(car r):1: ")))
                       (report r)))
              (dolist [case '(("no-frame" "") ("not-list" " 1") ("two-frames" " (1 2) (3 4)")
                              ("non-symbol-type" " 1 (1 2)") ("too-many" " sw (1 2) 3"))]
                (let* ([r (load-result #"~|macro|-~(car case)"
                                      #"; def\n(begin\n  (~macro X1~(cadr case))\n  1)\n" table)]
                       [value-error? (equal? (car case) "not-list")]
                       [predicate (if value-error? sxmml-value-error? sxmml-form-syntax-error?)]
                       [message (cond [value-error? #"invalid ~kind values: X1 is 1 (expected a proper list)"]
                                      [(equal? (car case) "non-symbol-type")
                                       #"invalid ~macro type: 1 (expected a symbol)"]
                                      [else #"invalid ~macro form: expected (~macro id [type] value)"])])
                  (test* #"~|macro|の不正な指定を分類し、定義位置を付ける: ~(car case)"
                         (list #t message #"~(car r):3")
                         (let1 e (cadr r)
                           (list (predicate e) (condition-message e) (sxmml-source-context-location e))))))
              (let1 r (load-result #"~|macro|-undefined"
                                   #"; def\n(begin\n  (~macro X1 (list 1 %test-undefined-value))\n  1)\n" table)
                (test* #"~|macro|内の未定義変数はGaucheのエラーとして通過する"
                       '(#t #f #f)
                       (let1 e (cadr r)
                         (list (condition-has-type? e <unbound-variable-error>)
                               (sxmml-error? e) (sxmml-source-context? e)))))
              (test* #"~|macro|の位置なしの旧書式は位置なしで警告する"
                     (list '(5 6) (list (old-warning macro 'X2 "")))
                     (parameterize ([sxmml-environment (make <sxmml-environment>)])
                       (let* ([obj #f]
                              [warnings (call-with-output-string
                                         (^p (with-error-to-port p
                                               (^[] (eval (list macro 'X2 '(5 6)) (interaction-environment))
                                                    (set! obj (hash-table-get
                                                               (slot-ref (sxmml-environment) table) 'X2))))))])
                         (list (slot-ref obj 'value)
                               (filter #/^warning:/ (string-split warnings "\n"))))))))
          (let1 r (load-result "lfo-list"
                     "(define %test-definition-evals 0)\n(let ([depth 7])\n (define-lfo X1 (list 1 2 (begin (inc! %test-definition-evals) depth) (* depth 2))))\n" 'lfo)
            (test* "LFOのlist指定を一度評価し、局所変数と計算結果を登録する"
                   '((default (1 2 7 14) ()) 1)
                   (list (report r) (eval '%test-definition-evals (interaction-environment)))))
          (for-each
           (match-lambda
             [(label table text expected)
              (test* label expected (report (load-result label text table)))])
           '(("エンベロープのquote指定を警告なしで登録する" envelope
              "(define-envelope X1 default '(1 2 3 4))\n" (default (1 2 3 4) ()))
             ("LFOの準quoteとunquoteを警告なしで評価する" lfo
              "(let ([depth 7]) (define-lfo X1 triangle `(1 2 ,depth ,(* depth 2))))\n"
              (triangle (1 2 7 14) ()))
             ("エンベロープの局所変数を警告なしで参照する" envelope
              "(let ([parameters '(1 2 3 4)]) (define-envelope X1 parameters))\n"
              (default (1 2 3 4) ()))))
          (let1 r (load-result "lfo-shadow-list"
                     "(let ([list 1])\n (define-lfo X1 (list 2 3 4)))\n" 'lfo)
            (test* "利用者のlist束縛は標準手続きと区別して旧書式として扱う"
                   (list 'default '(1 2 3 4) (list (old-warning 'define-lfo 'X1 #"~(car r):2: ")))
                   (report r)))
          (let1 source (source-output "lfo-expansion-warning"
                        "(define (%test-old-definition)\n (define-lfo X1 (1 2 3 4)))\n")
            (test* "旧書式の警告は未実行でも展開時に出て、2回実行しても増えない" '(1 1)
                   (parameterize ([sxmml-environment (make <sxmml-environment>)])
                     (let* ([before #f]
                            [warnings (call-with-output-string
                                       (^p (with-error-to-port p
                                             (^[] (load source)
                                               (set! before (length (filter #/^warning:/
                                                                            (string-split (get-output-string p) "\n"))))
                                               (eval '(%test-old-definition) (interaction-environment))
                                               (eval '(%test-old-definition) (interaction-environment))))))])
                       (list before (length (filter #/^warning:/ (string-split warnings "\n"))))))))
          (let* ([r (load-result "envelope-procedure-form"
                      "(define %test-procedure-calls 0)\n(define (make-parameters a b) (inc! %test-procedure-calls) (list a b))\n(define-envelope X1 (make-parameters 1 2))\n" 'envelope)]
                 [data (slot-ref (cadr r) 'value)])
            (test* "一般の手続き呼び出し形は旧書式として警告し、手続きを呼ばない"
                   (list 0 #t '(1 2) (list (old-warning 'define-envelope 'X1 #"~(car r):3: ")))
                   (list (eval '%test-procedure-calls (interaction-environment))
                         (procedure? (car data)) (cdr data) (caddr r)))))
        (let ()
          (define (register-mode name . params)
            (rlet1 info (apply make <sxmml-mode> :name name :backend (^[] #f) params)
              (sxmml-mode-register! info)))
          (define (mode-load label form fixed)
            (let1 source (source-output label #"; mode\n(begin\n  ~|form|\n  1)\n")
              (parameterize ([sxmml-environment (make <sxmml-environment>)]
                             [sxmml-mode-fixed fixed])
                (when fixed (sxmml-mode-select! 'pmd))
                (let* ([result #f]
                       [warnings (call-with-output-string
                                   (^p (with-error-to-port p
                                         (^[] (set! result (guard (e [else e])
                                                              (load source)
                                                              (sxmml-mode-get)))))))])
                  (list source result warnings)))))
          (test* "E01 必須項目だけで登録し既定値を使う" '(#t () #f #f 0)
                 (let* ([calls 0] [info (make <sxmml-mode> :name 'test-minimal
                                            :backend (^[] (inc! calls)))])
                   (sxmml-mode-register! info)
                   (list (eq? info (sxmml-mode-find 'test-minimal))
                         (slot-ref info 'aliases) (slot-ref info 'setup)
                         (slot-ref info 'output-extension) calls)))
          (test* "E02 別名も同じ情報を指し登録時は初期設定しない" '(#t #t #t 0)
                 (let* ([calls 0] [info (register-mode 'test-alias :aliases '(test-a test-b)
                                                       :setup (^[] (inc! calls)))])
                   (list (eq? info (sxmml-mode-find 'test-alias))
                         (eq? info (sxmml-mode-find 'test-a))
                         (eq? info (sxmml-mode-find 'test-b)) calls)))
          (test* "E03 一覧に別名による重複を含めない" 1
                 (let1 info (register-mode 'test-list :aliases '(test-list-a test-list-b))
                   (count (cut eq? info <>) (sxmml-mode-list))))
          (test* "E04 登録表を共有し選択は楽曲環境ごとに保持する" '(#f #t #t)
                 (let1 info (register-mode 'test-shared)
                   (parameterize ([sxmml-environment (make <sxmml-environment>)])
                     (let1 before (sxmml-mode-get)
                       (sxmml-mode-select! 'test-shared)
                       (list before (eq? info (sxmml-mode-find 'test-shared))
                             (eq? info (sxmml-mode-get)))))))
          (test* "E05 未登録名の検索は偽" #f (sxmml-mode-find 'test-missing))
          (test* "E06 選択判定は別名を解決し未登録と未選択は偽" '(#f #t #t #f #f)
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (register-mode 'test-selected :aliases '(test-selected-a))
                   (let1 before (sxmml-mode-selected? 'test-selected)
                     (sxmml-mode-select! 'test-selected-a)
                     (list before (sxmml-mode-selected? 'test-selected)
                           (sxmml-mode-selected? 'test-selected-a)
                           (sxmml-mode-selected? 'pmd) (sxmml-mode-selected? 'test-missing)))))
          (dolist [case (list
                         (list "E07" "invalid mode: 3 (expected a <sxmml-mode> instance)" (^[] 3))
                         (list "E08" "invalid mode name: 3 (expected a symbol)"
                               (^[] (make <sxmml-mode> :name 3 :backend (^[] #f))))
                         (list "E09" "invalid mode name: #f (expected a symbol)"
                               (^[] (make <sxmml-mode> :backend (^[] #f))))
                         (list "E10" "invalid mode aliases: 3 (expected a list of symbols)"
                               (^[] (make <sxmml-mode> :name 'test-invalid :aliases 3 :backend (^[] #f))))
                         (list "E11" "invalid mode aliases: (bad 3) (expected a list of symbols)"
                               (^[] (make <sxmml-mode> :name 'test-invalid :aliases '(bad 3) :backend (^[] #f))))
                         (list "E12" "invalid mode setup: 3 (expected a procedure or #f)"
                               (^[] (make <sxmml-mode> :name 'test-invalid :setup 3 :backend (^[] #f))))
                         (list "E13" "invalid mode backend: 3 (expected a procedure)"
                               (^[] (make <sxmml-mode> :name 'test-invalid :backend 3)))
                         (list "E14" "invalid mode backend: #f (expected a procedure)"
                               (^[] (make <sxmml-mode> :name 'test-invalid)))
                         (list "E15" "invalid mode output extension: 3 (expected a string or #f)"
                               (^[] (make <sxmml-mode> :name 'test-invalid :backend (^[] #f)
                                          :output-extension 3))))]
            (test* #"~(car case) 不正な登録情報を値エラーにする"
                   (list #t (cadr case) #f #f)
                   (let1 e (guard (e [else e]) (sxmml-mode-register! ((caddr case))))
                     (list (sxmml-value-error? e) (condition-message e)
                           (sxmml-mode-find 'test-invalid) (sxmml-mode-find 'bad)))))
          (test* "E16 名前衝突の登録で一部の名前だけを残さない"
                 '(#t "invalid mode name: test-owned-a (already registered for test-owned)" #f #f)
                 (begin
                   (register-mode 'test-owned :aliases '(test-owned-a))
                   (let1 e (guard (e [else e])
                             (register-mode 'test-conflict :aliases '(test-free test-owned-a)))
                     (list (sxmml-value-error? e) (condition-message e)
                           (sxmml-mode-find 'test-conflict) (sxmml-mode-find 'test-free)))))
          (dolist [case `(("E17" ,(^[] (sxmml-mode-find 3)))
                         ("E18" ,(^[] (sxmml-mode-select! 3)))
                         ("E19" ,(^[] (sxmml-mode-selected? 3))))]
            (test* #"~(car case) 手続きの名前引数はシンボルに限る"
                   (test-error <sxmml-value-error> "invalid mode name: 3 (expected a symbol)")
                   ((cadr case))))
          (test* "E20 未登録名の選択で既存状態を変更しない"
                 '(#t "undefined mode: test-missing" #t #t)
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (sxmml-mode-select! 'pmd)
                   (let* ([info (sxmml-mode-get)] [track (sxmml-track-get 'G)]
                          [e (guard (e [else e]) (sxmml-mode-select! 'test-missing))])
                     (list (sxmml-reference-error? e) (condition-message e)
                           (eq? info (sxmml-mode-get)) (eq? track (sxmml-track-get 'G))))))
          (test* "E21 初期設定から新しい選択情報を取得する" #t
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (let* ([seen #f] [info (register-mode 'test-setup
                                                        :setup (^[] (set! seen (sxmml-mode-get))))])
                     (sxmml-mode-select! 'test-setup)
                     (eq? info seen))))
          (test* "E22 同名と別名の再選択でも初期設定する" '(3 #f ())
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (let1 calls 0
                     (register-mode 'test-repeat :aliases '(test-repeat-a) :setup (^[] (inc! calls)))
                     (sxmml-mode-select! 'test-repeat)
                     (sxmml-mode-select! 'test-repeat)
                     (sxmml-mode-select! 'test-repeat-a)
                     (sxmml-mode-select! 'pmd)
                     (mml G "c8")
                     (let1 before (sxmml-track-get 'G)
                       (sxmml-mode-select! 'pmd4-source)
                       (list calls (eq? before (sxmml-track-get 'G))
                             (slot-ref (sxmml-track-get 'G) 'compiled-data))))))
          (test* "E23 初期設定なしなら既存トラックを保持する" #t
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (sxmml-track-set! 'keep)
                   (register-mode 'test-no-setup)
                   (let1 before (sxmml-track-get 'keep)
                     (sxmml-mode-select! 'test-no-setup)
                     (eq? before (sxmml-track-get 'keep)))))
          (test* "E24 初期設定の失敗で選択と成功済み登録を保持する" '(#t test-failure #t)
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (register-mode 'test-failure :setup (^[] (sxmml-track-set! 'retained)
                                                            (error <sxmml-value-error> "setup failed")))
                   (let1 e (guard (e [else e]) (sxmml-mode-select! 'test-failure))
                     (list (sxmml-value-error? e) (slot-ref (sxmml-mode-get) 'name)
                           (boolean (sxmml-track-get 'retained))))))
          (test* "E25 未知の初期設定エラーを包み直さない" '(#t #f "setup bug")
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (register-mode 'test-unknown :setup (^[] (error "setup bug")))
                   (let1 e (guard (e [else e]) (sxmml-mode-select! 'test-unknown))
                     (list (condition-has-type? e <error>) (sxmml-error? e) (condition-message e)))))
          (test* "E26 マクロの名前を評価せず利用者マクロの衛生性を保つ" 'pmd-source
                 (let1 r (mode-load "mode-hygiene"
                           "(let ([pmd 3] [sxmml-mode-select! 3] [%sxmml-mode-select 3]) (define-syntax choose (syntax-rules () [(_) (sxmml-mode pmd)])) (choose))" #f)
                   (slot-ref (cadr r) 'name)))
          (dolist [case '(("E27" "(sxmml-mode)" #f "invalid sxmml-mode form: expected (sxmml-mode mode)")
                         ("E28" "(sxmml-mode pmd 1)" #t "invalid sxmml-mode form: expected (sxmml-mode mode)")
                         ("E29" "(sxmml-mode 3)" #f "invalid sxmml-mode name: 3 (expected a symbol)"))]
            (test* #"~(car case) マクロの書式と名前を位置付きで検査する"
                   (list #t (cadddr case) #t)
                   (let* ([r (mode-load (car case) (cadr case) (caddr case))] [e (cadr r)])
                     (list (sxmml-form-syntax-error? e) (condition-message e)
                           (equal? (sxmml-source-context-location e) #"~(car r):3")))))
          (test* "E30 CLI固定時は正しい名前形式を検索せず警告する" '(pmd-source #t)
                 (let1 r (mode-load "mode-fixed" "(sxmml-mode test-missing)" #t)
                   (list (slot-ref (cadr r) 'name)
                         (equal? (caddr r) #"warning: ~(car r):3: sxmml-mode in source is ignored; mode is already set to pmd-source\n"))))
          (test* "E31 未登録モードに参照エラーとフォーム位置を付ける"
                 '(#t "undefined mode: test-missing" #t)
                 (let* ([r (mode-load "mode-missing" "(sxmml-mode test-missing)" #f)] [e (cadr r)])
                   (list (sxmml-reference-error? e) (condition-message e)
                         (equal? (sxmml-source-context-location e) #"~(car r):3")))))
        ;; define-metadata の値は式として評価する。括弧の中が全て文字列の旧書式は、
        ;; 展開時に位置付きの警告を 1 回出して文字列のリストとして受け付ける (#13)
        (let* ([meta-load (^[name text :optional (after #f)]
                            (let1 source (source-output name text)
                              (parameterize ([sxmml-environment (make <sxmml-environment>)]
                                             [sxmml-source-file source])
                                (let* ([result #f]
                                       [err (call-with-output-string
                                              (^p (with-error-to-port p
                                                    (^[] (set! result
                                                               (guard (e [else e])
                                                                 (load source)
                                                                 (when after (after))
                                                                 (slot-ref (sxmml-environment) 'metadata)))))))])
                                  (list source result
                                        (filter #/^warning:/ (string-split err "\n")))))))]
               [value-of (^[r key] (hash-table-get (cadr r) key #f))]
               [old-warning (^[location key]
                              #"warning: ~|location|(define-metadata ~key (\"...\" ...)) is deprecated; use (list \"...\" ...) or '(\"...\" ...)")])
          (dolist [case '(("variable" "(define %test-title \"曲\")\n(define-metadata title %test-title)\n" title "曲")
                          ("list" "(define-metadata memo (list \"a\" \"b\"))\n" memo ("a" "b"))
                          ("quote" "(define-metadata memo '(\"a\" \"b\"))\n" memo ("a" "b"))
                          ("number" "(define-metadata title 1)\n" title 1)
                          ("key" "(define-metadata Title \"x\")\n" title "x"))]
            (let1 r (meta-load #"meta-~(car case)" (cadr case))
              (test* #"define-metadata evaluates its value: ~(car case)"
                     (list (cadddr case) '())
                     (list (value-of r (caddr case)) (caddr r)))))
          (let1 r (meta-load "meta-old" "; meta\n;\n(define-metadata memo (\"a\" \"b\"))\n")
            (test* "the old define-metadata form is accepted with a warning"
                   (list '("a" "b") (list (old-warning #"~(car r):3: " "memo")))
                   (list (value-of r 'memo) (caddr r))))
          (dolist [case `(("not-called" #f) ("called-twice" ,(^[] (%test-meta) (%test-meta))))]
            (let1 r (meta-load #"meta-old-~(car case)" "(define (%test-meta) (define-metadata memo (\"a\")))\n"
                               (cadr case))
              (test* #"the old define-metadata form warns once at expansion: ~(car case)"
                     1
                     (length (caddr r)))))
          (test* "the old define-metadata form without a location warns without it"
                 (list (old-warning "" "memo"))
                 (filter #/^warning:/
                         (string-split (call-with-output-string
                                         (^p (with-error-to-port p
                                               (^[] (parameterize ([sxmml-environment (make <sxmml-environment>)])
                                                      (eval (list 'define-metadata 'memo (list "a")) (interaction-environment)))))))
                                       "\n")))
          ;; 式が混ざった括弧は旧書式ではないので、式として評価して誤りになる
          (let1 r (meta-load "meta-mixed" "(define-metadata memo (\"a\" (string-append \"b\" \"c\")))\n")
            (test* "a mixed define-metadata value is evaluated, not taken as the old form"
                   '(#t ())
                   (list (and (condition-has-type? (cadr r) <error>) (not (sxmml-error? (cadr r)))) (caddr r))))
          ;; 空の括弧も旧書式ではない。Gauche は () を評価すると () を返すので、空のリストになる
          (let1 r (meta-load "meta-empty" "(define-metadata memo ())\n")
            (test* "an empty define-metadata value is evaluated, not taken as the old form"
                   '(() ())
                   (list (value-of r 'memo) (caddr r))))
          (dolist [case '(("no-value" "") ("too-many" " \"a\" \"b\""))]
            (let1 r (meta-load #"meta-~(car case)" #"; meta\n(begin\n  (define-metadata title~(cadr case))\n  1)\n")
              (test* #"a wrong define-metadata form fails with its location: ~(car case)"
                     (list #t #"invalid define-metadata form: expected (define-metadata key value)" #"~(car r):3" #t)
                     (let1 e (cadr r)
                       (list (sxmml-form-syntax-error? e) (condition-message e)
                             (sxmml-source-context-location e) (sxmml-form-syntax-error? e))))))
          (let1 r (meta-load "meta-undefined" "; meta\n(begin\n  (define-metadata title %test-undefined-meta)\n  1)\n")
            (test* "metadata内の未定義変数を変換しない"
                   '(#t #f #f)
                   (let1 e (cadr r)
                     (list (condition-has-type? e <unbound-variable-error>)
                             (sxmml-error? e) (sxmml-source-context? e)))))

          )
      )
    (remove-directory* workdir)))

(test-end :exit-on-failure #t)
