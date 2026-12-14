;;;
;;; sxmml.voiceの検査
;;;

(use gauche.test)

(test-start "sxmml.voice")
(use sxmml.voice)
(test-module 'sxmml.voice)
(use sxmml)
(use sxmml.form)
(use sxmml.backend.pmd)
(use gauche.process)
(use file.util)
(use test.helpers)

;; 音色の登録 (#27)
;; sxmml-opn-voice-set! は実行時に検査して登録し、define-opn-voice はその呼び出しに展開する
(let* ([op0 '(0 0 0 0 0 0 0 0 0)]
       [ops (make-list 4 op0)]
       [voice-value (^[env id] (slot-ref (hash-table-get (sxmml-voice-table-find env 'opn) id) 'value))])
  (define (with-new-environment thunk)
    (parameterize ([sxmml-environment (make <sxmml-environment>)])
      (thunk)))
  (test* "sxmml-opn-voice-set! registers a voice"
         `((1 2) ,@(make-list 4 (make-list 12 0)))
         (with-new-environment
          (^[] (apply sxmml-opn-voice-set! 'v '(1 2) ops)
               (voice-value (sxmml-environment) 'v))))
  ;; 10 値は dt2 と seg、11 値は dt2 を 0 として補う
  (let ([op10 '(1 2 3 4 5 6 2 8 3 1)]
        [op11 '(1 2 3 4 5 6 3 8 2 11 0)]
        [expected '((0 0) (1 2 3 4 5 6 2 8 3 0 0 1) (1 2 3 4 5 6 3 8 2 0 11 0)
                    (0 0 0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0 0 0))])
    (test* "operators of 10 and 11 values are padded at dt2 and seg"
           expected
           (with-new-environment
            (^[] (sxmml-opn-voice-set! 'v '(0 0) op10 op11 op0 op0)
                 (voice-value (sxmml-environment) 'v))))
    (test* "define-opn-voice pads operators of 10 and 11 values at dt2 and seg"
           expected
           (with-new-environment
            (^[] (eval `(define-opn-voice v (0 0) ,op10 ,op11 ,op0 ,op0) (interaction-environment))
                 (voice-value (sxmml-environment) 'v)))))
  (dolist [case `(("a non-symbol voice id" "invalid voice id: 0 (expected a symbol)" (0 (0 0) ,@ops))
                  ("an invalid al/fb" "invalid voice @v al/fb: (0) (expected a list of 2 values)" (v (0) ,@ops))
                  ("an invalid operator" "invalid voice @v operator(2): (0 0 0) (expected a list of 9 to 12 values)"
                   (v (0 0) ,op0 (0 0 0) ,op0 ,op0))
                  ("a negative value" "invalid voice @v operator(2) AR: -1 (expected an integer from 0 to 31)"
                   (v (0 0) ,op0 (-1 0 0 0 0 0 0 0 0) ,op0 ,op0))
                  ("an inexact value" "invalid voice @v operator(2) AR: 1.5 (expected an integer from 0 to 31)"
                   (v (0 0) ,op0 (1.5 0 0 0 0 0 0 0 0) ,op0 ,op0))
                  ("a non-number value" "invalid voice @v operator(2) AR: x (expected an integer from 0 to 31)"
                   (v (0 0) ,op0 (x 0 0 0 0 0 0 0 0) ,op0 ,op0))
                  ("a negative al/fb" "invalid voice @v FB: -1 (expected an integer from 0 to 7)" (v (0 -1) ,@ops)))]
    (test* #"~(car case) fails" (test-error <sxmml-value-error> (cadr case))
           (with-new-environment (^[] (apply sxmml-opn-voice-set! (caddr case))))))
  (let ([upper '(31 31 31 15 15 127 3 15 7 3 15 1)]
        [ranges '((AL 0 7) (FB 1 7) (AR 0 31) (DR 1 31) (SR 2 31)
                  (RR 3 15) (SL 4 15) (TL 5 127) (KS 6 3) (ML 7 15)
                  (DT 8 7) (DT2 9 3) (SEG 10 15) (AM 11 1))])
    (define (registered alfb op)
      (with-new-environment
       (^[] (apply sxmml-opn-voice-set! 'v alfb (make-list 4 op))
            (voice-value (sxmml-environment) 'v))))
    (define (field-value field index value)
      (let1 common? (memq field '(AL FB))
        (registered (map (^[i] (if (and common? (= i index)) value 0)) (iota 2))
                    (map (^[i] (if (and (not common?) (= i index)) value 0)) (iota 12)))))
    (test* "FM音色の全項目の上限を保持して登録する"
           (cons '(7 7) (make-list 4 upper))
           (registered '(7 7) upper))
    (dolist [r ranges]
      (let ([field (car r)] [index (cadr r)] [high (caddr r)])
        (test* #"FM音色~|field|の上限超過を登録時に拒否する"
               (test-error <sxmml-value-error>
                           (format "invalid voice @v~a ~a: ~a (expected an integer from ~a to ~a)"
                                   (if (memq field '(AL FB)) "" " operator(1)")
                                   field (+ high 1) (if (eq? field 'DT) -3 0) high))
               (field-value field index (+ high 1)))))
    (test* "DTの負数表記の下限を越える値を拒否する"
           (test-error <sxmml-value-error>
                       "invalid voice @v operator(1) DT: -4 (expected an integer from -3 to 7)")
           (field-value 'DT 8 -4))
    (dolist [pair '((-1 5) (-2 6) (-3 7))]
      (test* #"DT=~(car pair)を非負表現へ正規化する"
             (cadr pair)
             (list-ref (cadr (field-value 'DT 8 (car pair))) 8)))
    (dotimes [dt 8]
      (test* #"既存のDT=~|dt|の値を維持する"
             dt (list-ref (cadr (field-value 'DT 8 dt)) 8)))
    (test* "マクロで評価した負のDTも共通登録で正規化する"
           5
           (with-new-environment
            (^[] (eval `(define-opn-voice v (0 0)
                          (0 0 0 0 0 0 0 0 (- 0 1)) ,op0 ,op0 ,op0)
                       (interaction-environment))
                 (list-ref (cadr (voice-value (sxmml-environment) 'v)) 8))))
    (test* "正の不正確な整数も音色パラメータとして拒否する"
           (test-error <sxmml-value-error>
                       "invalid voice @v operator(1) AR: 2.0 (expected an integer from 0 to 31)")
           (field-value 'AR 0 2.0)))
  ;; 同じ id の定義の判定は実行時に行う。前の環境で展開した定義も、実行した環境に登録する
  (let ([env1 (make <sxmml-environment>)]
        [env2 (make <sxmml-environment>)])
    (parameterize ([sxmml-environment env1])
      (eval `(define-opn-voice V (1 0) ,@ops) (interaction-environment))
      (eval `(define (%test-define-voice-v) (define-opn-voice V (2 0) ,@ops)) (interaction-environment)))
    (test* "a voice is registered when the definition runs"
           '((1 0) (2 0))
           (parameterize ([sxmml-environment env2])
             ((eval '%test-define-voice-v (interaction-environment)))
             (list (car (voice-value env1 'V)) (car (voice-value env2 'V))))))
  (test* "the later definition of the same id in begin replaces the former"
         '(2 0)
         (with-new-environment
          (^[] (eval `(begin (define-opn-voice W (1 0) ,@ops) (define-opn-voice W (2 0) ,@ops))
                     (interaction-environment))
               (car (voice-value (sxmml-environment) 'W))))))

(let* ([workdir (sys-mkdtemp (build-path (temporary-directory) "sxmml-test"))])
  (define (work-file name) (build-path workdir name))
  ;; name.sxl に text を書いて返す
  (define (source-output name text)
    (rlet1 source (work-file #"~|name|.sxl")
      (with-output-to-file source (^[] (display text)))))
  (unwind-protect
      (begin
        (let ([op0 "(0 0 0 0 0 0 0 0 0)"])
          (define (named-voice label text)
            (let1 source (source-output label text)
              (parameterize ([sxmml-environment (make <sxmml-environment>)])
                (guard (e [else (cons source e)])
                  (load source)
                  (cons source (sxmml-voice-table-find (sxmml-environment) 'opn))))))
          (define (voice-with-name r id)
            (and (hash-table? (cdr r)) (hash-table-get (cdr r) id #f)))
          (let* ([r (named-voice "voice-generated-name"
                     #"(let ([level 3])\n (define-syntax inner-voice (syntax-rules () [(_) (define-opn-voice FIXED (level 0) ~op0 ~op0 ~op0 ~op0)]))\n (define-syntax outer-voice (syntax-rules () [(_) (inner-voice)]))\n (outer-voice))\n")]
                 [v (voice-with-name r 'FIXED)])
            (test* "利用者マクロの固定音色名をsymbolにして値の式のスコープを保つ"
                   '(FIXED (3 0))
                   (and v (list (slot-ref v 'id) (car (slot-ref v 'value))))))
          (let* ([r (named-voice "voice-decimal-name"
                     #"(define-opn-voice 1.5 (0 0) ~op0 ~op0 ~op0 ~op0)\n")]
                 [v (voice-with-name r '|1.5|)])
            (test* "小数の音色名も従来どおりsymbolにする" '|1.5| (and v (slot-ref v 'id))))
          (dolist [case '(("\"V1\"" "a symbol or number") ("#t" "a symbol or number")
                          ("(a b)" "a symbol or number") ("||" "a non-empty name without whitespace or braces")
                          ("|a b|" "a non-empty name without whitespace or braces")
                          ("|a{b}|" "a non-empty name without whitespace or braces"))]
            (let* ([name (car case)]
                   [r (named-voice #"voice-name-~name"
                        #"; voice\n(begin\n (define-opn-voice ~name (0 0) ~op0 ~op0 ~op0 ~op0)\n 1)\n")]
                   [e (cdr r)] [shown (format #f "~s" (read-from-string name))])
              (test* #"不正な音色名を位置付きで拒否する: ~name"
                     (list #t #"invalid define-opn-voice name: ~shown (expected ~(cadr case))" #"~(car r):3")
                     (if (sxmml-error? e)
                       (list (sxmml-form-syntax-error? e) (condition-message e)
                             (and (sxmml-source-context? e) (sxmml-source-context-location e)))
                       '(registered)))))
          (test* "音色の直接登録にはMMLの定義名制限を追加しない"
                 '|a b|
                 (parameterize ([sxmml-environment (make <sxmml-environment>)])
                   (apply sxmml-opn-voice-set! '|a b| '(0 0) (make-list 4 (make-list 9 0)))
                   (slot-ref (hash-table-get (sxmml-voice-table-find (sxmml-environment) 'opn) '|a b|) 'id))))
        ;; define-opn-voice の枠の中の要素は式として評価する。定義の誤りは、展開時でも
        ;; 実行時でも、フォームの開始位置を独立したconditionとして付ける (#28)
        (let* ([op0 "(0 0 0 0 0 0 0 0 0)"]
               ;; 3 行目の begin の中の定義。op2 と al/fb を差し替えられる
               [voice-text (^[alfb op2] #"; voice\n(begin\n  (define-opn-voice V1 ~alfb\n    ~op0 ~op2 ~op0 ~op0)\n  (define %test-after-voice 1))\n")]
               [load-result (^[name text]
                              (let1 source (source-output name text)
                                (parameterize ([sxmml-environment (make <sxmml-environment>)]
                                               [sxmml-source-file source])
                                  (guard (e [else (cons source e)])
                                    (load source)
                                    (cons source (hash-table-get (sxmml-voice-table-find (sxmml-environment) 'opn) 'V1 #f))))))]
               [error-report (^[r] (let1 e (cdr r)
                                     (list (sxmml-error? e) (condition-message e)
                                           (sxmml-source-context-location e))))])
          (let1 r (load-result "voice-evaluated"
                               #"(define %test-al 3)\n(define-opn-voice V1 (%test-al 0) (1 (+ 1 2) 0 0 0 0 0 0 0) ~op0 ~op0 ~op0)\n")
            (test* "elements of define-opn-voice are evaluated"
                   '((3 0) (1 3 0 0 0 0 0 0 0 0 0 0))
                   (let1 v (slot-ref (cdr r) 'value) (list (car v) (cadr v)))))
          (let1 r (load-result "voice-wrong-operator" (voice-text "(0 0)" "(0 0 0)"))
            (test* "a wrong operator in begin fails with its location"
                   (list #t #"invalid voice @V1 operator(2): (0 0 0) (expected a list of 9 to 12 values)" #"~(car r):3" #t)
                   (append (error-report r) (list (sxmml-form-syntax-error? (cdr r))))))
          ;; 要素の数の誤りは展開時に構文エラーとして通知する
          (dolist [case `(("voice-wrong-alfb" "(0)" ,op0 "al/fb: (0) (expected a list of 2 values)")
                          ("voice-8-values" "(0 0)" "(0 0 0 0 0 0 0 0)" "operator(2): (0 0 0 0 0 0 0 0) (expected a list of 9 to 12 values)")
                          ("voice-13-values" "(0 0)" "(0 0 0 0 0 0 0 0 0 0 0 0 0)"
                           "operator(2): (0 0 0 0 0 0 0 0 0 0 0 0 0) (expected a list of 9 to 12 values)"))]
            (let1 r (load-result (car case) (voice-text (cadr case) (caddr case)))
              (test* #"a wrong number of values fails at expansion with its location: ~(car case)"
                     (list #t #"invalid voice @V1 ~(cadddr case)" #"~(car r):3" #t)
                     (append (error-report r) (list (sxmml-form-syntax-error? (cdr r)))))))
          (dolist [case `(("voice-three-operators" ,#"; voice\n(begin\n  (define-opn-voice V1 (0 0)\n    ~op0 ~op0 ~op0)\n  1)\n")
                          ("voice-variable-operator" ,(voice-text "(0 0)" "op")))]
            (let1 r (load-result (car case) (cadr case))
              (test* #"a wrong define-opn-voice form fails with its location: ~(car case)"
                     (list #t #"invalid define-opn-voice form: expected (define-opn-voice id (al fb) op1 op2 op3 op4)" #"~(car r):3")
                     (error-report r))))
          (let1 r (load-result "voice-wrong-value" (voice-text "(0 0)" "(-1 0 0 0 0 0 0 0 0)"))
            (test* "a wrong voice value fails with its location"
                   (list #t #"invalid voice @V1 operator(2) AR: -1 (expected an integer from 0 to 31)" #"~(car r):3"
                          #t)
                   (append (error-report r)
                           (list (sxmml-value-error? (cdr r))))))
          (let1 r (load-result "voice-unused-range" (voice-text "(0 0)" "(32 0 0 0 0 0 0 0 0)"))
            (test* "参照されない音色の範囲違反も位置付きで拒否する"
                   (list #t "invalid voice @V1 operator(2) AR: 32 (expected an integer from 0 to 31)"
                         #"~(car r):3")
                   (if (sxmml-error? (cdr r)) (error-report r) '(registered))))
          (let1 r (load-result "voice-undefined-element" (voice-text "(0 0)" "(%test-undefined-element 0 0 0 0 0 0 0 0)"))
            (test* "音色要素の未定義変数をGaucheのエラーとして通す"
                   '(#t #f #f)
                   (let1 e (cdr r)
                     (list (condition-has-type? e <unbound-variable-error>)
                             (sxmml-error? e) (sxmml-source-context? e)))))
          )
      )
    (remove-directory* workdir)))

(parameterize ([sxmml-environment (make <sxmml-environment>)])
  (define (lookup kind id)
    (hash-table-get (sxmml-voice-table-find (sxmml-environment) kind) id))
  (test* "未知の種類の検索は表を作らない" '(#f 0)
         (list (sxmml-voice-table-find (sxmml-environment) 'custom)
               (hash-table-num-entries (slot-ref (sxmml-environment) 'voice))))
  (let ([v (make <sxmml-voice> :id 'tone :value 7)])
    (sxmml-voice-set! 'custom v)
    (sxmml-pcm-voice-set! 'tone 2)
    (sxmml-pcm-voice-set! 'tone 3)
    (test* "独自種類と同名のPCMを個別に登録できる" (list v 3)
           (list (lookup 'custom 'tone) (slot-ref (lookup 'pcm 'tone) 'value))))
  (let ([calls 0])
    (define-pcm-voice 0 (begin (inc! calls) 25))
    (test* "PCMの数値名と値式" '(1 25)
           (list calls (slot-ref (lookup 'pcm '|0|) 'value))))
  (let1 calls 0
    (define-waveform 7 (begin (inc! calls) (make-list 64 12)))
    (test* "波形の数値名と値式を一度だけ評価する" (list 1 (make-list 64 12))
           (list calls (slot-ref (lookup 'waveform '|7|) 'value))))
  (let ([op (^[dt] (list 31 31 31 15 15 127 3 15 dt 3 1))])
    (define-opm-voice tone '(7 7) (op -1) (op -2) (op -3) (op 7))
    (let1 original (lookup 'opm 'tone)
      (test* "OPMのDT1、DT2、SEGとAM" '((5 3 0 1) (6 3 0 1) (7 3 0 1) (7 3 0 1))
             (map (cut list-tail <> 8) (cdr (slot-ref original 'value))))
      (dolist [invalid (list (cdr (op 0)) (cons 32 (cdr (op 0))))]
        (test* "不正なOPM音色は同名定義を置換しない" original
               (guard (e [(is-a? e <sxmml-value-error>) (lookup 'opm 'tone)])
                 (sxmml-opm-voice-set! 'tone '(0 0) invalid (op 0) (op 0) (op 0)))))
      (test* "OPM音色AMの上限超過を登録時に拒否する"
             (test-error <sxmml-value-error>
                         "invalid voice @tone operator(1) AM: 2 (expected an integer from 0 to 1)")
             (sxmml-opm-voice-set! 'tone '(0 0)
                                   '(31 31 31 15 15 127 3 15 0 3 2)
                                   (op 0) (op 0) (op 0)))
      (test* "OPM音色の不正なal/fbと非シンボルidを拒否する"
             '(#t #t)
             (list (guard (e [(sxmml-value-error? e)
                              (equal? (condition-message e)
                                      "invalid voice @tone al/fb: (0) (expected a list of 2 values)")])
                     (sxmml-opm-voice-set! 'tone '(0) (op 0) (op 0) (op 0) (op 0)) #f)
                   (guard (e [(sxmml-value-error? e)
                              (equal? (condition-message e)
                                      "invalid voice id: 0 (expected a symbol)")])
                     (sxmml-opm-voice-set! 0 '(0 0) (op 0) (op 0) (op 0) (op 0)) #f)))))
  (dolist [case (list (list "非シンボルkind" "invalid voice kind: \"opn\" (expected a symbol)"
                            "opn" (make <sxmml-voice> :id 'a :value 1))
                      (list "非voiceオブジェクト" "invalid voice definition: 17"
                            'custom 17)
                      (list "非シンボルvoice id" "invalid voice id: 0 (expected a symbol)"
                            'custom (make <sxmml-voice> :id 0 :value 1)))]
    (test* #"sxmml-voice-set!の型違反を拒否する: ~(car case)"
           (test-error <sxmml-value-error> (cadr case))
           (sxmml-voice-set! (caddr case) (cadddr case))))
  (dolist [bad '(17 (1 . 2) "wave")]
    (test* #"sxmml-waveform-set!の非プロパーリストを拒否する: ~bad"
           (test-error <sxmml-value-error> "invalid waveform bad: expected a proper list")
           (sxmml-waveform-set! 'bad bad))))

;; define-opm-voice・define-pcm-voice・define-waveform のフォーム構文・不正名エラー（位置付き）
(let1 workdir (sys-mkdtemp (build-path (temporary-directory) "sxmml-voice-macro"))
  (unwind-protect
      (dolist [case '(("opm-form" "(define-opm-voice tone '(0 0) '(0))"
                       "invalid define-opm-voice form: expected id al/fb and four operators")
                      ("opm-name-str" "(define-opm-voice \"bad\" '(0 0) '() '() '() '())"
                       "invalid define-opm-voice name: \"bad\" (expected a symbol or number)")
                      ("opm-name-brace" "(define-opm-voice |a{b| '(0 0) '() '() '() '())"
                       "invalid define-opm-voice name: |a{b| (expected a non-empty name without whitespace or braces)")
                      ("pcm-form" "(define-pcm-voice kick)"
                       "invalid define-pcm-voice form: expected id and value")
                      ("pcm-name-space" "(define-pcm-voice |a b| 1)"
                       "invalid define-pcm-voice name: |a b| (expected a non-empty name without whitespace or braces)")
                      ("wave-form" "(define-waveform sq)"
                       "invalid define-waveform form: expected id and value")
                      ("wave-name-empty" "(define-waveform || '())"
                       "invalid define-waveform name: || (expected a non-empty name without whitespace or braces)"))]
        (let1 source (build-path workdir #"~(car case).sxl")
          (with-output-to-file source (^[] (display #"; voice\n(begin\n  ~(cadr case)\n  1)\n")))
          (parameterize ([sxmml-environment (make <sxmml-environment>)]
                         [sxmml-source-file source])
            (let1 e (guard (e [else e]) (load source) #f)
              (test* #"音色・波形マクロの構文・名前違反を位置付きで拒否する: ~(car case)"
                     (list #t (caddr case) #"~|source|:3")
                     (list (sxmml-form-syntax-error? e)
                           (and e (condition-message e))
                           (and e (sxmml-source-context-location e))))))))
    (remove-directory* workdir)))

(test-end :exit-on-failure #t)
