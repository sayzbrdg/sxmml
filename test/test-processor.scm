;;;
;;; sxmml.processorの検査
;;;

(use gauche.test)

(test-start "sxmml.processor")
(use sxmml.processor)
(test-module 'sxmml.processor)
(use sxmml)
(use sxmml.form)
(use sxmml.backend.pmd)
(use sxmml.backend.pmd-source)
(use gauche.process)
(use file.util)
(use test.helpers)

(let* ([workdir (sys-mkdtemp (build-path (temporary-directory) "sxmml-test"))])
  (define (work-file name) (build-path workdir name))
  ;; name.sxl に text を書いて返す
  (define (source-output name text)
    (rlet1 source (work-file #"~|name|.sxl")
      (with-output-to-file source (^[] (display text)))))
  (define (delay-state track)
    (let* ([ir (sxmml-ir-flatten (slot-ref (sxmml-track-get track) 'compiled-data))]
           [notes (filter (cut is-a? <> <sxmml-mml-note>) ir)])
      (list (map (cut slot-ref <> 'value) notes)
            (map (cut slot-ref <> 'ticks) notes)
            (slot-ref (sxmml-track-get track) 'current-ticks))))
  (unwind-protect
      (begin
        ;; mml-repeat の回数と、mml-delay・mml-echo の括弧の中の値は式として評価し、
        ;; 実行時に検査する。形は展開時に検査する。誤りにはマクロの開始位置を付ける (#52)
        (let* ([track-lines (^[name forms]
                              (let1 source (work-file #"processor-~|name|.sxl")
                                (with-output-to-file source (^[] (for-each write forms)))
                                (parameterize ([sxmml-environment (make <sxmml-environment>)]
                                               [sxmml-source-file source])
                                  (sxmml-mode-select! 'pmd-source)
                                  (load source)
                                  ((slot-ref (sxmml-mode-get) 'backend)
                                   (make-sxmml-output-environment (sxmml-environment)
                                     :output (path-swap-extension source "mml") :optimize 1 :source source))
                                  (filter #/^[A-L] / (string-split (file->string (path-swap-extension source "mml"))
                                                                   "\r\n")))))]
               [load-error (^[name text]
                             (let1 source (source-output name text)
                               (parameterize ([sxmml-environment (make <sxmml-environment>)]
                                              [sxmml-source-file source])
                                 (sxmml-mode-select! 'pmd-source)
                                 (guard (e [else (cons source e)])
                                   (load source)
                                   (cons source #f)))))]
               [error-report (^[r] (let1 e (cdr r)
                                     (list (sxmml-error? e) (condition-message e)
                                           (sxmml-source-context-location e)
                                           (cond [(sxmml-value-error? e) 'value]
                                                 [(sxmml-form-syntax-error? e) 'form]
                                                 [(sxmml-reference-error? e) 'reference]))))]
          ;; 3 行目の begin の中に form を置いた入力
               [in-begin (^[form] #"; processor\n(begin\n  ~form\n  1)\n")]
               [delay-line "G l%12o4cr%6)%2c%6(%2"]
               [delay-neg-line "G l%12o4cr%6(%2c%6)%2"]
               [echo-line "G l%12o4c%6)%2g%6(%2d%6)%2c%6)d%6r%6(%3"]
               [echo-neg-line "G l%12o4c%6(%2g%6)%2d%6(%2c%6(d%6r%6)%3"])
        (test* "先行音に音符がないエコーは位置付きの値エラーになる"
               '(#t #t)
               (let1 r (load-error "echo-no-note" (in-begin "(mml-echo G (\"r\" 2 1) \"c8\")"))
                 (list (sxmml-value-error? (cdr r))
                       (equal? (sxmml-source-context-location (cdr r)) #"~(car r):3"))))
        (test* "非文字列の先行音を指定したエコーは位置付きの値エラーになる"
               '(#t "invalid MML input: 123 (expected a string)" #t value)
               (let1 r (load-error "echo-non-string-first" (in-begin "(mml-echo G (123 -2 -1) \"c8\")"))
                 (let1 rep (error-report r)
                   (list (car rep) (cadr rep) (equal? (caddr rep) #"~(car r):3") (cadddr rep)))))
        (test* "未登録トラックのエコーは位置付きの参照エラーになる"
               '(#t "undefined track: X" #t reference)
               (let1 r (load-error "echo-undefined-track" (in-begin "(mml-echo X (\"g\" -2 -1) \"c8\")"))
                 (let1 rep (error-report r)
                   (list (car rep) (cadr rep) (equal? (caddr rep) #"~(car r):3") (cadddr rep)))))

          (dolist [case `(("repeat" ((mml-repeat G 2 ((mml G "c8d8")))) ((mml G "[c8d8]2")))
                          ("repeat-2" ((mml-repeat G 3 ((mml G "c")) ((mml G "d")))) ((mml G "[c:d]3")))
                          ("repeat-3" ((mml-repeat G 2 ((mml G "c")) ((mml G "d")) ((mml G "e"))))
                           ((mml G "[c:d]2e")))
                          ("repeat-tracks" ((mml-repeat (A B) 2 ((mml (A B) "c")))) ((mml (A B) "[c]2")))
                          ("repeat-break-list" ((mml-repeat (A B C) 4 ((mml (A B C) "cdefg")) ((mml (A B C) "ab")) ((B C))))
                           ((mml A "[cdefgab]4") (mml (B C) "[cdefg:ab]4")))
                          ("repeat-break-track" ((mml-repeat (A B) 4 ((mml (A B) "l8 cdefg")) ((mml (A B) "ab")) (B (mml B "a16"))))
                           ((mml A "[l8cdefg ab]4") (mml B "[l8cdefg:ab]4 a16")))
                          ("repeat-variable" ((define %test-count 2) (mml-repeat G %test-count ((mml G "c8d8"))))
                           ((mml G "[c8d8]2")))
                          ("repeat-expression" ((mml-repeat (A B) (+ 1 2) ((mml (A B) "c")) ((mml (A B) "d"))))
                           ((mml (A B) "[c:d]3"))))]
            (test* #"mml-repeat gives the same result as the written repeat: ~(car case)"
                   (track-lines #"~(car case)-hand" (caddr case))
                   (track-lines (car case) (cadr case))))
          (dolist [case `(("delay" ((mml-delay G (6 2 1) "c8r8")) (,delay-line))
                          ("delay-negative" ((mml-delay G (6 -2 -1) "c8r8")) (,delay-neg-line))
                          ("delay-tracks" ((mml-delay (A G) (6 2 1) "c8r8")) ("A l%12o4cr%6)%2c%6(%2" ,delay-line))
                          ("delay-evaluated" ((define %test-ticks 6) (mml-delay G (%test-ticks (+ 1 1) 1) "c8r8"))
                           (,delay-line))
                          ("echo" ((mml-echo G ("g" 2 1) "c8d8r8")) (,echo-line))
                          ("echo-negative" ((mml-echo G ("g" -2 -1) "c8d8r8")) (,echo-neg-line))
                          ("echo-evaluated" ((define %test-note "g") (mml-echo G (%test-note (+ 1 1) 1) "c8d8r8"))
                           (,echo-line)))]
            (test* #"mml-delay and mml-echo take their values: ~(car case)"
                   (caddr case)
                   (track-lines (car case) (cadr case))))
          (test* "mml-repeat without a location takes an evaluated count"
                 2
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (sxmml-mode-select! 'pmd-source)
                   (eval '(mml-repeat G (+ 1 1) ((mml G "c"))) (interaction-environment))
                   (slot-ref (find (cut is-a? <> <sxmml-mml-repeat-end>)
                                   (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data)))
                             'value)))
          (test* "R01 回数式を終了直前に一度評価し本文のスコープを保つ"
                 '((front back count after) (2 2) (((48 . 0)) ((48 . 0))))
                 (let1 source (source-output "repeat-count-once"
                                "(define %repeat-events '())\n(mml-repeat (A B)\n  (begin (set! %repeat-events (append %repeat-events '(count))) %repeat-count)\n  ((define %repeat-count 1)\n   (set! %repeat-events (append %repeat-events '(front)))\n   (mml (A B) \"c8\"))\n  ((set! %repeat-count 2)\n   (set! %repeat-events (append %repeat-events '(back)))\n   (mml (A B) \"d8\"))\n  (() (set! %repeat-events (append %repeat-events '(after)))\n      (set! %repeat-count 3)))\n")
                   (parameterize ([sxmml-environment (make <sxmml-environment>)])
                     (sxmml-mode-select! 'pmd-source)
                     (load source)
                     (list (eval '%repeat-events (interaction-environment))
                           (map (^[track]
                                  (slot-ref (find (cut is-a? <> <sxmml-mml-repeat-end>)
                                                  (sxmml-ir-flatten (slot-ref (sxmml-track-get track) 'compiled-data))) 'value))
                                '(A B))
                           (map (^[track] (slot-ref (sxmml-track-get track) 'current-ticks)) '(A B))))))
          (test* "R02 反復の生成識別子は利用者の束縛に捕捉されない"
                 '((<sxmml-mml-repeat-start>) (<sxmml-mml-note> 48 12) (<sxmml-mml-repeat-end> 2))
                 (let1 source (source-output "repeat-hygiene"
                                "(let ((ctx 7) (count 2)\n      (sxmml-command-repeat-start! #f)\n      (sxmml-command-repeat-break! #f)\n      (sxmml-command-repeat-end! #f)\n      (sxmml-ir-register! #f))\n  (mml-repeat G count ((mml G (if (= ctx 7) \"c8\" \"d8\")))))\n")
                   (parameterize ([sxmml-environment (make <sxmml-environment>)])
                     (sxmml-mode-select! 'pmd-source)
                     (load source)
                     (map (^[ir]
                            (cons (class-name (class-of ir))
                                  (cond [(is-a? ir <sxmml-mml-note>)
                                         (list (slot-ref ir 'value) (slot-ref ir 'ticks))]
                                        [(is-a? ir <sxmml-mml-repeat-end>) (list (slot-ref ir 'value))]
                                        [else '()])))
                          (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data))))))
          (let1 r (load-error "repeat-undefined-track" (in-begin "(mml-repeat X 2 ())"))
            (test* "R03 未登録トラックにフォーム位置とトラック情報を付ける"
                   (list #t "undefined track: X" #"~(car r):3" 'X)
                   (let1 e (cdr r)
                     (list (sxmml-reference-error? e) (condition-message e)
                           (sxmml-source-context-location e) (sxmml-track-context-track e)))))
          (test* "D01 delayの3値と本文を一度評価し各トラックで加工する"
                 '(#(1 1 1 1) ((48 48) (12 6) ((24 . 0))) ((60 60 60 60) (24 6 6 6) ((48 . 0))))
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (sxmml-track-set! 'A :default-length 8 :current-octave 4)
                   (sxmml-track-set! 'B :default-length 4 :current-octave 5)
                   (let* ([calls (make-vector 4 0)]
                          [once (^[index value]
                                  (vector-set! calls index (+ 1 (vector-ref calls index))) value)])
                     (mml-delay (A B) ((once 0 6) (once 1 2) (once 2 1)) (once 3 "cr"))
                     (list calls (delay-state 'A) (delay-state 'B)))))
          (test* "E01 echoは音符直後の反復開始前で音量を戻し反復のドリフトを防ぐ"
                 '("G l%12o4c%6(%2g%6)%2[d%6(%2c%6)%2]2")
                 (track-lines "echo-repeat-start-restore" '((mml-echo G ("g" -2 -1) "c8[d8]2"))))
          (for-each
           (^[case]
             (apply (^[id label mml expected]
                      (test* #"~|id| ~|label|"
                             (list expected)
                             (track-lines #"echo-rest-~|id|" `((mml-echo G ("g" -2 -1) ,mml)))))
                    case))
           '(("E03" "echoは先頭休符を加工せずそのまま残し音量ドリフトを防ぐ"
              "r8c8" "G l%12ro4c%6(%2g%6)%2")
             ("E04" "echoは連続休符の2つ目以降をそのまま残し音量ドリフトを防ぐ"
              "c8r8r8" "G l%12o4c%6(%2g%6(c%6r%6)%3r")
             ("E05" "echoは反復終了直後の休符をそのまま残し音量ドリフトを防ぐ"
              "[c8d8]2r8" "G l%12[o4c%6(%2g%6)%2d%6(%2c%6)%2]2r")
             ("E06" "echoは反復脱出直後の休符をそのまま残し音量ドリフトを防ぐ"
              "[c8:r8]2" "G l%12[o4c%6(%2g%6)%2:r]2")
             ("E07" "echoは反復開始直後の休符をそのまま残し音量ドリフトを防ぐ"
              "c8[r8d8]2" "G l%12o4c%6(%2g%6)%2[rd%6(%2c%6)%2]2")))
          (test* "E02 echoの利用者の束縛を保ち生成識別子を捕捉させない"
                 '((48 55) (6 6) ((12 . 0)))
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (sxmml-track-set! 'G)
                   (let ([firstnote "g"] [voldown 2] [restdown 1] [body "c8"]
                         [write-to-string #f] [list #f] [sxmml-compile-track-mml #f]
                         [%ir-self-echo #f] [sxmml-ir-register! #f])
                     (mml-echo G (firstnote voldown restdown) body))
                   (delay-state 'G)))
          (test* "D02 delayの利用者の束縛を保ち生成識別子を捕捉させない"
                 '((48 48) (12 6) ((24 . 0)))
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (sxmml-track-set! 'G)
                   (let ([text "c8r8"] [ticks 6] [voldown 2] [restdown 1]
                         [write-to-string #f] [list #f] [sxmml-compile-track-mml #f]
                         [%ir-self-delay #f] [sxmml-ir-register! #f])
                     (mml-delay G (ticks voldown restdown) text))
                   (delay-state 'G)))
          (let1 r (load-error "delay-shared-value" (in-begin "(mml-delay (A B) ((error <sxmml-value-error> \"sample delay input\") 2 1) \"c8r8\")"))
            (test* "D03 delayの共有値の既知エラーへフォーム位置を付ける"
                   (list #t "sample delay input" #"~(car r):3" 'value)
                   (error-report r)))
          (test* "D04 delayは指定順で先行登録を終えてから後続で失敗する"
                 '(#t "undefined track: X" #t X ((48 48) (12 6) ((24 . 0))))
                 (let1 source (source-output "delay-partial" (in-begin "(mml-delay (A X) (6 2 1) \"c8r8\")"))
                   (parameterize ([sxmml-environment (make <sxmml-environment>)])
                     (sxmml-track-set! 'A)
                     (let1 e (guard (e [else e]) (load source) #f)
                       (list (sxmml-reference-error? e) (condition-message e)
                             (equal? (sxmml-source-context-location e) #"~|source|:3")
                             (sxmml-track-context-track e) (delay-state 'A))))))
          ;; mml-delay が再発音を追加しない条件と端数 tick の処理
          (let ()
            (define (delay-ir ticks voldown restdown text)
              (parameterize ([sxmml-environment (make <sxmml-environment>)])
                (sxmml-track-set! 'G)
                (eval `(mml-delay G (,ticks ,voldown ,restdown) ,text) (interaction-environment))
                (map (^[obj]
                       (cond [(is-a? obj <sxmml-mml-note>)
                              (list 'note (slot-ref obj 'value) (slot-ref obj 'ticks))]
                             [(is-a? obj <sxmml-mml-rest>)
                              (list 'rest (slot-ref obj 'ticks))]
                             [(is-a? obj <sxmml-mml-volume-change>)
                              (list 'vol (slot-ref obj 'value))]
                             [else (class-name (class-of obj))]))
                     (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data)))))
            (test* "D05 休符の長さが間隔と等しい場合は再発音を追加しない"
                   '((note 48 12) (rest 12))
                   (delay-ir 12 -2 -1 "c8r8"))
            (test* "D06 休符の長さが間隔より短い場合は再発音を追加しない"
                   '((note 48 12) (rest 6))
                   (delay-ir 12 -2 -1 "c8r16"))
            (test* "D07 先行する音符がない休符は再発音を追加しない"
                   '((rest 24) (note 48 12))
                   (delay-ir 6 -2 -1 "r4c8"))
            (test* "D08 連続する休符の2つ目は直前の休符より後に音符がないためそのまま残す"
                   '((note 48 12) (rest 6) (vol -2) (note 48 6) (vol -1) (vol 3) (rest 12))
                   (delay-ir 6 -2 -1 "c8r8r8"))
            (test* "D09 先行休符より後の音符を対象に後続休符を再発音する"
                   '((note 48 12) (rest 6) (note 50 12) (rest 6) (vol -2) (note 50 6) (vol -1) (vol 3))
                   (delay-ir 6 -2 -1 "c8r16d8r8"))
            (test* "D10 間隔で割り切れない休符は端数tickの再発音を作り終端で音量を戻す"
                   '((note 48 12) (rest 10) (vol -2) (note 48 10) (vol -1) (note 48 6) (vol -1) (vol 4))
                   (delay-ir 10 -2 -1 "c8r%26")))
          (for-each
           (^[case]
             (test* #"利用者マクロのidentifierを受け取る: ~(car case)"
                    (track-lines #"name-direct-~(car case)" (caddr case))
                    (track-lines #"name-macro-~(car case)"
                                 `((define-syntax user-processor
                                     (syntax-rules () [(_) ,(cadr case)]))
                                   (user-processor)))))
           '((repeat (mml-repeat G 2 ((mml G "c8"))) ((mml G "[c8]2")))
             (echo (mml-echo G ("g" 2 1) "c8d8r8") ((mml-echo G ("g" 2 1) "c8d8r8")))
             (delay (mml-delay G (6 2 1) "c8r8") ((mml-delay G (6 2 1) "c8r8")))))
          (for-each
           (^[case]
             (eval '(define %processor-name-events '()) (interaction-environment))
             (let1 source (source-output #"name-invalid-~(car case)" (in-begin (cadr case)))
               (parameterize ([sxmml-environment (make <sxmml-environment>)])
                 (sxmml-mode-select! 'pmd-source)
                 (let1 e (guard (e [else e]) (load source) #f)
                   (test* #"不正な名前は評価・登録前に拒否する: ~(car case)"
                          (list #t (caddr case) #t '() '() 0)
                          (list (sxmml-form-syntax-error? e) (condition-message e)
                                (equal? (sxmml-source-context-location e) #"~|source|:3")
                                (eval '%processor-name-events (interaction-environment))
                                (slot-ref (sxmml-track-get 'G) 'compiled-data)
                                (length (slot-ref (sxmml-track-get 'G) 'repeat-stack))))))))
           '((delay "(mml-delay (G 0) ((begin (set! %processor-name-events '(value)) 6) 2 1) (begin (set! %processor-name-events '(body)) \"c8r8\"))"
                    "invalid mml-delay track name: 0 (expected a symbol)")
             (echo "(mml-echo (G) (\"g\" 2 1) (begin (set! %processor-name-events '(body)) \"c8\"))"
                   "invalid mml-echo track name: (G) (expected a symbol)")
             (repeat "(mml-repeat 0 2 ((set! %processor-name-events '(body)) (mml G \"c8\")))"
                     "invalid mml-repeat track name: 0 (expected a symbol)")
             (break "(mml-repeat (G) 2 ((set! %processor-name-events '(front)) (mml G \"c8\")) ((set! %processor-name-events '(back))) ((0)))"
                    "invalid mml-repeat track name: 0 (expected a symbol)")))
          (test* "対象名と脱出対象名が不正なら対象名を先に拒否し本文を実行しない"
                 '(#t "invalid mml-repeat track name: 0 (expected a symbol)" ())
                 (begin
                   (eval '(define %processor-priority-events '()) (interaction-environment))
                   (let1 r (load-error "name-priority"
                            (in-begin "(mml-repeat (G 0) 2 ((set! %processor-priority-events '(body))) () ((1)))"))
                     (list (sxmml-form-syntax-error? (cdr r)) (condition-message (cdr r))
                           (eval '%processor-priority-events (interaction-environment))))))
          (test* "型が正しい未登録名は実行時の参照エラーと先行登録を保つ"
                 '(#t "undefined track: X" ((48 48) (12 6) ((24 . 0))))
                 (let1 source (source-output "name-undefined" (in-begin "(mml-delay (G X) (6 2 1) \"c8r8\")"))
                   (parameterize ([sxmml-environment (make <sxmml-environment>)])
                     (sxmml-mode-select! 'pmd-source)
                     (let1 e (guard (e [else e]) (load source) #f)
                       (list (sxmml-reference-error? e) (condition-message e) (delay-state 'G))))))
          (test* "直接登録された数値名もマクロの構文では拒否する"
                 '(#t "invalid mml-delay track name: 0 (expected a symbol)" ())
                 (let1 source (source-output "name-numeric" (in-begin "(mml-delay 0 (6 2 1) \"c8r8\")"))
                   (parameterize ([sxmml-environment (make <sxmml-environment>)])
                     (hash-table-put! (slot-ref (sxmml-environment) 'track) 0
                                      (make <sxmml-mml-context> :track 0 :part 'G))
                     (let1 e (guard (e [else e]) (load source) #f)
                       (list (sxmml-form-syntax-error? e) (and e (condition-message e))
                             (slot-ref (sxmml-track-get 0) 'compiled-data))))))
          ;; 値の誤りは実行時の値エラーとして通知する
          (dolist [case '(("repeat-zero" "(mml-repeat G 0 ((mml G \"c\")))" "repeat count: 0 (expected a positive exact integer)")
                          ("repeat-negative" "(mml-repeat G -1 ((mml G \"c\")))" "repeat count: -1 (expected a positive exact integer)")
                          ("repeat-fraction" "(mml-repeat G 2.5 ((mml G \"c\")) ((mml G \"d\")))" "repeat count: 2.5 (expected a positive exact integer)")
                          ("repeat-inexact" "(mml-repeat (A B) 2.0 ((mml (A B) \"c\")))" "repeat count: 2.0 (expected a positive exact integer)")
                          ("repeat-string" "(mml-repeat G \"2\" ((mml G \"c\")))" "repeat count: \"2\" (expected a positive exact integer)")
                          ("delay-ticks" "(mml-delay G (0 2 1) \"c8r8\")" "mml-delay value: ticks is 0 (expected a positive integer)")
                          ("delay-inexact-ticks" "(mml-delay (A B) (6.0 2 1) \"c8r8\")" "mml-delay value: ticks is 6.0 (expected a positive integer)")
                          ("delay-voldown" "(mml-delay G (6 1.5 1) \"c8r8\")" "mml-delay value: voldown is 1.5 (expected an integer)")
                          ("delay-restdown" "(mml-delay G (6 2 \"a\") \"c8r8\")" "mml-delay value: restdown is \"a\" (expected an integer)")
                          ("delay-inexact-voldown" "(mml-delay G (6 2.0 1) \"c8r8\")" "mml-delay value: voldown is 2.0 (expected an integer)")
                          ("echo-voldown" "(mml-echo G (\"g\" 1.5 1) \"c8\")" "mml-echo value: voldown is 1.5 (expected an integer)")
                          ("echo-inexact-restdown" "(mml-echo G (\"g\" 2 1.0) \"c8\")" "mml-echo value: restdown is 1.0 (expected an integer)")
                          ("echo-restdown" "(mml-echo G (\"g\" 2 \"a\") \"c8\")" "mml-echo value: restdown is \"a\" (expected an integer)"))]
            (let1 r (load-error #"processor-~(car case)" (in-begin (cadr case)))
              (test* #"a wrong value fails with its location: ~(car case)"
                     (list #t #"invalid ~(caddr case)" #"~(car r):3" 'value)
                     (error-report r))))
          ;; 形の誤りは展開時に構文エラーとして通知する
          (dolist [case '(("repeat-no-body" "(mml-repeat G 2)" "mml-repeat" "(mml-repeat track count (body1 ...) [(body2 ...) [(body3 ...)]])")
                          ("repeat-not-body" "(mml-repeat G 2 1)" "mml-repeat" "(mml-repeat track count (body1 ...) [(body2 ...) [(body3 ...)]])")
                          ("repeat-too-many" "(mml-repeat G 2 () () () ())" "mml-repeat" "(mml-repeat track count (body1 ...) [(body2 ...) [(body3 ...)]])")
                          ("repeat-no-tracks" "(mml-repeat () 2 ((mml G \"c\")))" "mml-repeat" "(mml-repeat track count (body1 ...) [(body2 ...) [(body3 ...)]])")
                          ("repeat-2-no-tracks" "(mml-repeat () 2 ((mml G \"c\")) ((mml G \"d\")))" "mml-repeat" "(mml-repeat track count (body1 ...) [(body2 ...) [(body3 ...)]])")
                          ("repeat-3-no-tracks" "(mml-repeat () 2 ((mml G \"c\")) ((mml G \"d\")) ())" "mml-repeat" "(mml-repeat track count (body1 ...) [(body2 ...) [(body3 ...)]])")
                          ("delay-no-tracks" "(mml-delay () (6 2 1) \"c8r8\")" "mml-delay" "(mml-delay track (ticks voldown restdown) body ...)")
                          ("delay-two-values" "(mml-delay G (6 2) \"c8r8\")" "mml-delay" "(mml-delay track (ticks voldown restdown) body ...)")
                          ("delay-not-list" "(mml-delay G 6 \"c8r8\")" "mml-delay" "(mml-delay track (ticks voldown restdown) body ...)")
                          ("delay-no-values" "(mml-delay G)" "mml-delay" "(mml-delay track (ticks voldown restdown) body ...)")
                          ("echo-two-values" "(mml-echo G (\"g\" 2) \"c8\")" "mml-echo" "(mml-echo track (firstnote voldown restdown) body ...)")
                          ("echo-no-values" "(mml-echo G)" "mml-echo" "(mml-echo track (firstnote voldown restdown) body ...)"))]
            (let1 r (load-error #"processor-~(car case)" (in-begin (cadr case)))
              (test* #"a wrong form fails at expansion with its location: ~(car case)"
                     (list #t #"invalid ~(caddr case) form: expected ~(cadddr case)" #"~(car r):3" 'form)
                     (error-report r))))
          (let1 r (load-error "processor-undefined-count" (in-begin "(mml-repeat G %test-undefined-count ((mml G \"c\")))"))
            (test* "回数式の未定義変数をGaucheのエラーとして通す"
                   '(#t #f #f)
                   (let1 e (cdr r)
                     (list (condition-has-type? e <unbound-variable-error>)
                             (sxmml-error? e) (sxmml-source-context? e)))))
          (let1 r (load-error "processor-delay-track" (in-begin "(mml-delay X (6 2 1) \"c8r8\")"))
            (test* "an undefined track of mml-delay fails with its location"
                   (list #t #"undefined track: X" #"~(car r):3" 'reference)
                   (error-report r)))
          )
      )
    (remove-directory* workdir)))

(let ()
  (define (summarize ir)
    (map (^[obj]
           (cond [(is-a? obj <sxmml-mml-note>)
                  (list 'note (slot-ref obj 'value) (slot-ref obj 'ticks))]
                 [(is-a? obj <sxmml-mml-rest>)
                  (list 'rest (slot-ref obj 'ticks))]
                 [(is-a? obj <sxmml-mml-volume-change>)
                  (list 'volume-change (slot-ref obj 'value))]
                 [(is-a? obj <sxmml-mml-repeat-start>) 'start]
                 [(is-a? obj <sxmml-mml-repeat-break>) 'break]
                 [(is-a? obj <sxmml-mml-repeat-end>) (list 'end (slot-ref obj 'value))]
                 [else (class-name (class-of obj))]))
         ir))
  (define (echo-repeat break?)
    (let* ([tail (list (make <sxmml-mml-note> :value 2 :ticks 12)
                       (make <sxmml-mml-repeat-end> :value 2)
                       (make <sxmml-mml-note> :value 4 :ticks 12))]
           [input (cons (make <sxmml-mml-repeat-start>)
                        (cons (make <sxmml-mml-note> :value 0 :ticks 12)
                              (if break? (cons (make <sxmml-mml-repeat-break>) tail) tail)))])
      (summarize ((with-module sxmml.processor %ir-self-echo) input "o0c" 2 1))))
  (test* "echoは脱出なしの反復後も直前の音高と音量復帰位置を保つ"
         '(start (note 0 6) (volume-change 2) (note 0 6)
                 (volume-change -2) (note 2 6) (volume-change 2) (note 0 6)
                 (volume-change -2) (end 2)
                 (note 4 6) (volume-change 2) (note 2 6) (volume-change -2))
         (echo-repeat #f))
  (test* "echoは脱出時の音高0を反復後へ引き継ぐ"
         '(start (note 0 6) (volume-change 2) (note 0 6)
                 (volume-change -2) break (note 2 6) (volume-change 2) (note 0 6)
                 (volume-change -2) (end 2)
                 (note 4 6) (volume-change 2) (note 0 6) (volume-change -2))
         (echo-repeat #t))
  (let ()
    (define-class <test-echo-note> (<sxmml-mml-note>)
      ([tag :init-keyword :tag]
       [extra :init-keyword :extra]))
    (define-class <test-echo-rest> (<sxmml-mml-rest>)
      ([tag :init-keyword :tag]
       [extra :init-keyword :extra]))
    (let* ([note (make <test-echo-note> :value 48 :ticks 12 :tag 'n1)]
           [rest (make <test-echo-rest> :value #f :ticks 12 :tag 'r1)]
           [out ((with-module sxmml.processor %ir-self-echo) (list note rest) "o4g" 2 1)])
      (test* "echoは平坦なIRリストを返し入力の音符と休符を破壊しない"
             '(#t 12 12 #t 6 #t n1 #f #t 6 #t r1 #f)
             (let ([out-note (car out)]
                   [out-rest (list-ref out 5)])
               (list (every (^[x] (not (pair? x))) out)
                     (slot-ref note 'ticks)
                     (slot-ref rest 'ticks)
                     (not (eq? out-note note))
                     (slot-ref out-note 'ticks)
                     (eq? (class-of out-note) <test-echo-note>)
                     (slot-ref out-note 'tag)
                     (slot-bound? out-note 'extra)
                     (not (eq? out-rest rest))
                     (slot-ref out-rest 'ticks)
                     (eq? (class-of out-rest) <test-echo-rest>)
                     (slot-ref out-rest 'tag)
                     (slot-bound? out-rest 'extra)))))
    (let* ([note (make <sxmml-mml-note> :value 48 :ticks 12)]
           [rest (make <test-echo-rest> :value #f :ticks 12 :tag 'r2)]
           [out ((with-module sxmml.processor %ir-self-delay) (list note rest) 6 -2 -1)])
      (test* "delayは平坦なIRリストを返し入力の休符を破壊せず派生スロットを保つ"
             '(#t 12 #t 6 #t r2 #f)
             (let ([out-rest (cadr out)])
               (list (every (^[x] (not (pair? x))) out)
                     (slot-ref rest 'ticks)
                     (not (eq? out-rest rest))
                     (slot-ref out-rest 'ticks)
                     (eq? (class-of out-rest) <test-echo-rest>)
                     (slot-ref out-rest 'tag)
                     (slot-bound? out-rest 'extra)))))
    (let* ([input (list (make <sxmml-mml-repeat-start>)
                        (make <sxmml-mml-note> :value 0 :ticks 12)
                        (make <sxmml-mml-repeat-break>)
                        (make <sxmml-mml-repeat-start>)
                        (make <sxmml-mml-note> :value 2 :ticks 12)
                        (make <sxmml-mml-repeat-break>)
                        (make <sxmml-mml-note> :value 4 :ticks 12)
                        (make <sxmml-mml-repeat-end> :value 2)
                        (make <sxmml-mml-repeat-end> :value 2)
                        (make <sxmml-mml-note> :value 5 :ticks 12))]
           [out ((with-module sxmml.processor %ir-self-echo) input "o0a" 2 1)])
      (test* "echoは入れ子反復の脱出後に外側の脱出音高0を引き継ぐ"
             '(start (note 0 6) (volume-change 2) (note 9 6) (volume-change -2)
                     break start (note 2 6) (volume-change 2) (note 0 6) (volume-change -2)
                     break (note 4 6) (volume-change 2) (note 2 6) (volume-change -2)
                     (end 2) (end 2)
                     (note 5 6) (volume-change 2) (note 0 6) (volume-change -2))
             (summarize out)))
    (let* ([input (list (make <sxmml-mml-note> :value 0 :ticks 12)
                        (make <sxmml-mml-repeat-end> :value 2)
                        (make <sxmml-mml-note> :value 2 :ticks 12))]
           [out ((with-module sxmml.processor %ir-self-echo) input "o0g" 2 1)])
      (test* "echoは開始なしの反復終了断片でも例外を起こさず直前音高を保つ"
             '((note 0 6) (volume-change 2) (note 7 6) (volume-change -2)
               (end 2)
               (note 2 6) (volume-change 2) (note 0 6) (volume-change -2))
             (summarize out)))
    (let* ([input (list (make <sxmml-mml-note> :value 0 :ticks 12)
                        (make <sxmml-mml-repeat-break>)
                        (make <sxmml-mml-note> :value 2 :ticks 12))]
           [out ((with-module sxmml.processor %ir-self-echo) input "o0g" 2 1)])
      (test* "echoは開始なしの反復脱出断片でも例外を起こさず音量を戻して直前音高を保つ"
             '((note 0 6) (volume-change 2) (note 7 6) (volume-change -2)
               break
               (note 2 6) (volume-change 2) (note 0 6) (volume-change -2))
             (summarize out)))
    (let* ([input (list (make <sxmml-mml-repeat-start>)
                        (make <sxmml-mml-note> :value 0 :ticks 12)
                        (make <sxmml-mml-repeat-break>)
                        (make <sxmml-mml-note> :value 2 :ticks 12)
                        (make <sxmml-mml-repeat-break>)
                        (make <sxmml-mml-note> :value 4 :ticks 12)
                        (make <sxmml-mml-repeat-end> :value 2)
                        (make <sxmml-mml-note> :value 5 :ticks 12))]
           [out ((with-module sxmml.processor %ir-self-echo) input "o0g" 2 1)])
      (test* "echoは同一反復内に脱出が複数あっても最初の脱出音高を保つ"
             '(start (note 0 6) (volume-change 2) (note 7 6) (volume-change -2)
                     break (note 2 6) (volume-change 2) (note 0 6) (volume-change -2)
                     break (note 4 6) (volume-change 2) (note 2 6) (volume-change -2)
                     (end 2)
                     (note 5 6) (volume-change 2) (note 0 6) (volume-change -2))
             (summarize out)))))

(test-end :exit-on-failure #t)
