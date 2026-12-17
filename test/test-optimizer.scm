;;;
;;; sxmml.optimizerの検査
;;;

(use gauche.test)

(test-start "sxmml.optimizer")
(use sxmml.optimizer)
(use sxmml.repeat-tree)
(use sxmml.native)
(test-module 'sxmml.optimizer)
(use sxmml)
(use sxmml.form)
(use sxmml.backend.pmd)
(use sxmml.backend.pmd-source)
(use sxmml.backend.pmd-binary)
(use gauche.uvector)
(use gauche.process)
(use file.util)
(use test.helpers)
(use test.optimizer-repeat-check)
(define (test-level-number level)
  (case level [(#f) 0] [(#t) 1] [(:full) 2] [(:repeat) 3] [(:repeat-expand) 4] [else level]))

(use test.ir-meaning)
(use srfi.1)
(use srfi.27)

(define-class <test-volume> (<sxmml-mml-volume>)
  ([marker :init-value 'default :init-keyword :marker] [extra]))
(define-class <test-volume-change> (<sxmml-mml-volume-change>)
  ([marker :init-keyword :marker]))
(define-class <test-lfo> (<sxmml-mml-lfo>) ([marker :init-keyword :marker]))
(define-class <test-lfo-switch> (<sxmml-mml-lfo-switch>) ([marker :init-keyword :marker]))
(define-class <test-rhythm-volume> (<sxmml-rhythm-volume>) ([marker :init-keyword :marker]))
(define-class <test-rhythm-volume-other> (<test-rhythm-volume>) ())
(define-class <test-rest> (<sxmml-mml-rest>) ([marker :init-keyword :marker]))
(define-class <test-note> (<sxmml-mml-note>) ())

(let ()
  (define (snapshot ir)
    (map (^[obj]
           (cons (class-name (class-of obj))
                 (map (^[definition]
                        (let1 slot (slot-definition-name definition)
                          (list slot (slot-bound? obj slot)
                                (and (slot-bound? obj slot) (slot-ref obj slot)))))
                      (class-slots (class-of obj))))) ir))
  (define (check name procedure input expected)
    (let* ([before (snapshot input)] [result (procedure input)])
      (test* name (list #t (snapshot expected))
             (list (equal? before (snapshot input)) (snapshot result)))))
  (define (volume value marker) (make <test-volume> :value value :marker marker))
  (let* ([origin (volume 8 'A)]
         [tail (list (make <sxmml-mml-note> :value 48 :ticks 12))]
         [before (snapshot (cons origin tail))]
         [table (make-hash-table equal-comparator)])
    (hash-table-put! table 'volume
                     ((with-module sxmml.optimizer %make-setting-effect) 'volume #f 10 origin 0))
    (test* "設定を後続列の前へ構築し原型と後続列を変更しない"
           (list #t (snapshot (cons (volume 10 'A) tail)))
           (let1 result ((with-module sxmml.optimizer %setting-effects->ir) table tail)
             (list (equal? before (snapshot (cons origin tail))) (snapshot result)))))
  (check "空のリズム設定は設定合成の境界を作らない" sxmml-ir-optimize-local
         (list (volume 8 'A) (make <sxmml-rhythm-volume>) (volume 9 'B))
         (list (volume 9 'B)))
  (let1 unsupported (make <sxmml-rhythm-volume-change> :value 1 :bass 2)
    (check "未対応の全体相対リズム値は前後の設定とともに保持する" sxmml-ir-optimize-local
           (list (volume 8 'A) unsupported (volume 9 'B))
           (list (volume 8 'A) unsupported (volume 9 'B))))
  (check "派生音量の絶対・相対合成は原型の情報を保つ" sxmml-ir-optimize-local
         (list (volume 8 'A) (make <sxmml-mml-volume-change> :value 2))
         (list (volume 10 'A)))
  (check "派生相対音量は親と同じ状態を更新する" sxmml-ir-optimize-local
         (list (make <test-volume-change> :value 2 :marker 'A)
               (make <sxmml-mml-volume-change> :value 3))
         (list (make <test-volume-change> :value 5 :marker 'A)))
  (check "後続の絶対指定を原型とする" sxmml-ir-optimize-local
         (list (volume 8 'A) (volume 9 'B)) (list (volume 9 'B)))
  (check "派生LFOの選択と切替はチャンネルを保ち別々に追跡する" sxmml-ir-optimize
         (list (make <sxmml-mml-lfo> :value 'L2 :channel 'A)
               (make <test-lfo> :value 'L1 :channel 'A :marker 'definition)
               (make <test-lfo-switch> :value #t :channel 'A :marker 'switch))
         (list (make <test-lfo> :value 'L1 :channel 'A :marker 'definition)
               (make <test-lfo-switch> :value #t :channel 'A :marker 'switch)))
  (check "同クラスのリズム設定は最初の寄与元を原型とする" sxmml-ir-optimize-local
         (list (make <test-rhythm-volume> :bass 9 :marker 'A)
               (make <test-rhythm-volume> :snare 8 :marker 'B))
         (list (make <test-rhythm-volume> :bass 9 :snare 8 :marker 'A)))
  (check "親子であっても異なるクラスのリズム設定はまとめない" sxmml-ir-optimize-local
         (list (make <test-rhythm-volume> :bass 9 :marker 'A)
               (make <test-rhythm-volume-other> :snare 8 :marker 'B))
         (list (make <test-rhythm-volume> :bass 9 :marker 'A)
               (make <test-rhythm-volume-other> :snare 8 :marker 'B)))
  (check "コピーによって上書き済みの楽器設定を復活させない" sxmml-ir-optimize-local
         (list (make <test-rhythm-volume> :bass 9 :snare 8 :marker 'A)
               (make <sxmml-rhythm-volume> :snare 7))
         (list (make <test-rhythm-volume> :bass 9 :marker 'A)
               (make <sxmml-rhythm-volume> :snare 7)))
  (check "派生休符の結合は後の原型と未束縛のvalueを保つ" sxmml-ir-merge-rests
         (list (make <test-rest> :ticks 6 :marker 'A) (make <test-rest> :ticks 6 :marker 'B))
         (list (make <test-rest> :ticks 12 :marker 'B)))
  (let ([origin (allocate-instance <test-volume> '())]
        [expected (allocate-instance <test-volume> '())])
    (slot-set! origin 'value 8)
    (slot-set! expected 'value 10)
    (check "再生成は初期値を戻さず追加スロットの未束縛を保つ" sxmml-ir-optimize-local
           (list origin (make <sxmml-mml-volume-change> :value 2)) (list expected)))
  (let1 same? (make-sxmml-native-ir-comparison)
    (test* "反復比較は同じスロットを持つ親と派生を区別する" '(#f #t)
           (list (same? (make <sxmml-mml-note> :value 48 :ticks 12)
                        (make <test-note> :value 48 :ticks 12))
                 (same? (make <test-note> :value 48 :ticks 12)
                        (make <test-note> :value 48 :ticks 12))))))

;; 実 IR の利用者拡張で、通常スロットと仮想スロットの比較を確認する。
(define test-virtual-values (make-hash-table eq-comparator))
(define-class <test-virtual-note> (<sxmml-mml-note>)
  ([annotation :allocation :virtual
               :slot-ref (^o (hash-table-get test-virtual-values o))]))
(let ([same? (make-sxmml-native-ir-comparison)]
      [a (make <test-volume> :value 8 :marker 'A)]
      [b (make <test-volume> :value 8 :marker 'B)])
  (test* "C反復比較は追加スロットの違いを保持する" #f (same? a b))
  (slot-set! b 'marker 'A)
  (slot-set! b 'extra #f)
  (test* "C反復比較は未束縛と偽を区別する" #f (same? a b))
  (slot-set! a 'extra (list (list 1 2) (list 3 4)))
  (slot-set! b 'extra (list (list 1 2) (list 3 4)))
  (test* "C反復比較は集約値をequal?で比較する" #t (same? a b)))
(let ([same? (make-sxmml-native-ir-comparison)]
      [a (make <test-virtual-note> :value 48 :ticks 12)]
      [b (make <test-virtual-note> :value 48 :ticks 12)])
  (hash-table-put! test-virtual-values a 1)
  (hash-table-put! test-virtual-values b 2)
  (test* "C反復比較は仮想スロットの値を読む" #f (same? a b)))

(define (test-optimize-track track :key (optimize #t))
  (let* ([ir (sxmml-ir-flatten (slot-ref (sxmml-track-get track) 'compiled-data))]
         [level (test-level-number optimize)]
         [result (sxmml-pmd-ir-optimize ir level)])
    (when (>= level 3)
      (let* ([input ((with-module sxmml.optimizer %repeat-structure) (sxmml-ir-optimize ir))]
             [input (if (>= level 4)
                      ((with-module sxmml.optimizer %repeat-expand-small) input 256)
                      input)])
        (check-repeat-ir result input)))
    result))


(let ()
  (define (build)
    (list (make <sxmml-mml-volume> :value 8)
          (make <sxmml-mml-rest> :ticks 12)
          (make <sxmml-mml-rest> :value #f :ticks 12)
          (make <sxmml-mml-volume> :value 8)
          (make <sxmml-mml-repeat-start>)
          (make <sxmml-mml-note> :value 0 :ticks 12)
          (make <sxmml-mml-repeat-end> :value 2)))
  (define (snapshot ir)
    (map (^[obj] (list (class-of obj)
                      (if (slot-bound? obj 'value) (slot-ref obj 'value) 'unbound)
                      (and (slot-exists? obj 'ticks) (slot-ref obj 'ticks)))) ir))
  (for-each
   (^[proc]
     (let* ([ir (build)] [objects (list-copy ir)] [values (snapshot ir)])
       (proc ir)
       (test* (format #f "非破壊の公開最適化: ~a" proc) '(#t #t)
              (list (equal? values (snapshot ir)) (every eq? objects ir)))))
   (list sxmml-ir-optimize-local sxmml-ir-remove-redundant-settings sxmml-ir-merge-rests
         sxmml-ir-compress-repeats sxmml-ir-optimize sxmml-ir-optimize-with-repeats
         sxmml-ir-optimize-with-repeat-expansion sxmml-ir-optimize-full-repeat))
  (let1 ir (list (make <sxmml-mml-volume> :value 8)
                (make <sxmml-mml-rest> :value #f :ticks 12)
                (make <sxmml-mml-volume> :value 8)
                (make <sxmml-mml-rest> :value #f :ticks 12))
    (test* "R02 状態削除は単独で実行でき、休符を結合しない"
           (list <sxmml-mml-volume> <sxmml-mml-rest> <sxmml-mml-rest>)
           (map class-of (sxmml-ir-remove-redundant-settings ir)))
    (test* "R08 基本組合せは状態削除の後で休符を結合する" '(8 24)
           (map (^[o] (if (is-a? o <sxmml-mml-rest>) (slot-ref o 'ticks) (slot-ref o 'value)))
                (sxmml-ir-optimize ir)))))

(let ()
  (define (note pitch) (make <sxmml-mml-note> :value pitch :ticks 12))
  (define (volume value) (make <sxmml-mml-volume> :value value))
  (define (change value) (make <sxmml-mml-volume-change> :value value))
  (define (start) (make <sxmml-mml-repeat-start>))
  (define (end count) (make <sxmml-mml-repeat-end> :value count))
  (for-each
    (^[case]
      (let* ([build (caddr case)]
             [before (build)]
             [after ((cadr case) (build))])
        (test* (car case) '(match #f)
               (call-with-values (^[] (compare-ir-meaning before after)) list))))
    (list
      (list "第1段階の音量指定順の意味保持" sxmml-ir-optimize-local
            (^[] (list (volume 8) (note 0) (change 2) (note 4) (change -2) (volume 9) (note 7))))
      (list "第2段階の反復と相対音量の意味保持" sxmml-ir-optimize
            (^[] (list (volume 8) (start) (change 1) (note 0) (end 3) (volume 9) (note 2))))
      (list "反復圧縮の意味保持" sxmml-ir-optimize-with-repeats
            (^[] (list (note 0) (note 2) (note 0) (note 2) (note 0) (note 2) (note 0) (note 2))))
      (list "既存反復の展開と再圧縮の意味保持" sxmml-ir-optimize-with-repeat-expansion
            (^[] (list (start) (note 0) (note 0) (note 0) (note 0) (end 2)))))))

(let ()
  (define (compile rhythm? text)
    (parameterize ([sxmml-environment (make <sxmml-environment>)])
      (define-track G)
      (define-track L)
      (if rhythm? (rhythm L text) (mml G text))
      (test-optimize-track (if rhythm? 'L 'G) :optimize #t)))
  (define (values-at-notes objects absolute relative)
    (reverse
     (cdr
      (fold (^[obj state]
              (cond [(is-a? obj absolute) (cons (slot-ref obj 'value) (cdr state))]
                    [(is-a? obj relative) (cons (+ (car state) (slot-ref obj 'value)) (cdr state))]
                    [(is-a? obj <sxmml-mml-note>) (cons (car state) (cons (car state) (cdr state)))]
                    [else state]))
            '(0) objects))))
  (define (volumes-at-emits objects instruments)
    (reverse
     (cdr
      (fold (^[obj state]
              (cond [(or (is-a? obj <sxmml-rhythm-volume>)
                         (is-a? obj <sxmml-rhythm-volume-change>))
                     (cons (map (^[instrument value]
                                  (if-let1 specified (slot-ref obj instrument)
                                    (if (is-a? obj <sxmml-rhythm-volume-change>)
                                      (+ value specified) specified)
                                    value))
                                instruments (car state))
                           (cdr state))]
                    [(is-a? obj <sxmml-rhythm-emit>)
                     (cons (car state) (cons (car state) (cdr state)))]
                    [else state]))
            (list (make-list (length instruments) 0)) objects))))
  (test* "音量の絶対指定より前の差分を残さない" '(8 10 9)
         (values-at-notes (compile #f "@0v8c8v*2e8v*-2@1v9g8")
                         <sxmml-mml-volume> <sxmml-mml-volume-change>))
  (test* "相対移調を指定順に累積する" '(3)
         (values-at-notes (compile #f "K0K*1K*2c8")
                         <sxmml-mml-transpose> <sxmml-mml-transpose-change>))
  (test* "絶対移調より前の差分を残さない" '(2)
         (values-at-notes (compile #f "K0K*1K2c8")
                         <sxmml-mml-transpose> <sxmml-mml-transpose-change>))
  (test* "楽器別音量の絶対指定より前の差分を残さない" '((9))
         (volumes-at-emits (compile #t "vb8)b2vb9@b8") '(bass)))
  (test* "最後のテンポ指定の形式と値を残す"
         (list (list <sxmml-mml-tempo> 150))
         (map (^o (list (class-of o) (slot-ref o 'value)))
              (filter (^o (or (is-a? o <sxmml-mml-tempo>) (is-a? o <sxmml-mml-tempo-absolute>)))
                      (compile #f "t120T200t150c8"))))
  (test* "複数楽器の音量変更と個別の再指定を保つ" '((9 9 9) (11 9 9))
         (volumes-at-emits (compile #t "vb9vs9vi9 @bsi )bs2 vs9 @bsi")
                          '(bass snare rimshot)))
  (test* "音符境界後の相対移調を累積する" '(2 5)
         (values-at-notes (compile #f "K2c8K*1K*2d8")
                         <sxmml-mml-transpose> <sxmml-mml-transpose-change>))
  (test* "未知のIRを境界として前後の設定を残す"
         (list (list <sxmml-mml-volume> 9) (list <sxmml-mml> 'opaque)
               (list <sxmml-mml-volume-change> 2) (list <sxmml-mml-note> 0))
         (parameterize ([sxmml-environment (make <sxmml-environment>)])
           (define-track G)
           (sxmml-ir-register! (list (make <sxmml-mml-volume> :value 9)
                                     (make <sxmml-mml> :value 'opaque)
                                     (make <sxmml-mml-volume-change> :value 2)
                                     (make <sxmml-mml-note> :value 0 :ticks 12)) 'G)
           (map (^o (list (class-of o) (slot-ref o 'value)))
                (test-optimize-track 'G :optimize #t)))))

(let ()
  (define (optimize text)
    (parameterize ([sxmml-environment (make <sxmml-environment>)])
      (define-track G)
      (mml G text)
      (sxmml-ir-remove-redundant-settings
       (test-optimize-track 'G :optimize #f))))
  (define (values-at-notes text absolute :optional (relative #f) (laps 1))
    (let1 objects ((with-module sxmml.optimizer %repeat-expansion)
                  ((with-module sxmml.optimizer %repeat-structure) (optimize text)) '())
      (receive (prefix suffix) (span (^o (not (is-a? o <sxmml-mml-loop>))) objects)
        (reverse
         (cdr
          (fold (^[obj state]
                  (cond [(is-a? obj absolute) (cons (slot-ref obj 'value) (cdr state))]
                        [(and relative (is-a? obj relative))
                         (cons (+ (car state) (slot-ref obj 'value)) (cdr state))]
                        [(is-a? obj <sxmml-mml-note>)
                         (cons (car state) (cons (car state) (cdr state)))]
                        [else state]))
                '(#f)
                (append prefix (if (null? suffix) ()
                                 (concatenate (make-list laps (cdr suffix)))))))))))
  (test* "第2段階で次周に必要な絶対音量を残す" '(8 9 8 9)
         (values-at-notes "v8[v8c8v*1d8]2" <sxmml-mml-volume> <sxmml-mml-volume-change>))
  (test* "第2段階で相対音量を含む反復後の再指定を残す" '(9 10 11 9)
         (values-at-notes "v8[v*1c8]3v9d8" <sxmml-mml-volume> <sxmml-mml-volume-change>))
  (test* "第2段階で脱出後の音色を追跡する" '(|0| |1| |1| |0|)
         (values-at-notes "@0[c8:@1d8]2@0e8" <sxmml-mml-voice>))
  (test* "第2段階で入れ子の反復のパンを追跡する" '(1 1 2 1 1 2)
         (values-at-notes "p1[[p1c8]2p2d8]2" <sxmml-mml-pan>))
  (test* "第2段階でLへの戻りを考慮する" '(1 2 1 2)
         (values-at-notes "p1Lp1c8p2d8" <sxmml-mml-pan> #f 2))
  (test* "第2段階で入れ子の脱出後のパンを追跡する" '(1 2 2 2 1 2)
         (values-at-notes "p1[p1c8:[p2d8:e8]2]2p2f8" <sxmml-mml-pan>))
  (test* "第2段階でLFOスイッチの偽値と不明を区別する" '(#t #f #f #t)
         (values-at-notes "Mt [c8: Mf d8]2 Mt e8" <sxmml-mml-lfo-switch>))
  (test* "第2段階で脱出後のゲートタイムを追跡する" '(1 2 2 1)
         (values-at-notes "q1[c8:q2d8]2q1e8" <sxmml-mml-gate-time>))
  (test* "第2段階で脱出後のデチューンを追跡する" '(0 1 1 0)
         (values-at-notes "D0[c8:D1d8]2D0e8" <sxmml-mml-detune>))
  (test* "第2段階で脱出後のエンベロープ指定を追跡する" '(e1 e2 e2 e1)
         (values-at-notes "E{e1}[c8:E{e2}d8]2E{e1}e8" <sxmml-mml-envelope>))
  (test* "第2段階で脱出後のLFO定義指定を追跡する" '(L1 L2 L2 L1)
         (values-at-notes "M{L1 A}[c8:M{L2 A}d8]2M{L1 A}e8" <sxmml-mml-lfo>))
  (test* "第2段階で初期値不明の相対音量を保持する"
         (list (list <sxmml-mml-volume-change> 1) (list <sxmml-mml-volume> 1))
         (map (^o (list (class-of o) (slot-ref o 'value)))
              (filter (^o (or (is-a? o <sxmml-mml-volume>)
                              (is-a? o <sxmml-mml-volume-change>)))
                      (optimize "v*1c8v1d8"))))
  (test* "第2段階で脱出を含む1回の反復の出口を求める" '(2 3)
         (values-at-notes "p1[p2c8:p3d8]1p3e8" <sxmml-mml-pan>))
  (test* "第2段階で移調と出力選択のsxmml-ir-state-keyを返す"
         '(transpose transpose output-switch transpose transpose output-switch)
         (let ([<sub-tr> (make <class> :supers (list <sxmml-mml-transpose>))]
               [<sub-trc> (make <class> :supers (list <sxmml-mml-transpose-change>))]
               [<sub-out> (make <class> :supers (list <sxmml-mml-output-switch>))])
           (map sxmml-ir-state-key
                (list (make <sxmml-mml-transpose> :value 2)
                      (make <sxmml-mml-transpose-change> :value 1)
                      (make <sxmml-mml-output-switch> :value 1)
                      (make <sub-tr> :value 2)
                      (make <sub-trc> :value 1)
                      (make <sub-out> :value 1)))))
  (test* "第2段階で同一の絶対移調を除去する"
         (list (list <sxmml-mml-transpose> 2))
         (map (^o (list (class-of o) (slot-ref o 'value)))
              (filter (^o (is-a? o <sxmml-mml-transpose>)) (optimize "K2c8K2d8"))))
  (test* "第2段階で相対移調後の同一絶対移調を除去し別値は保持する"
         (list (list (list <sxmml-mml-transpose> 2) (list <sxmml-mml-transpose-change> 1))
               (list (list <sxmml-mml-transpose> 2) (list <sxmml-mml-transpose-change> 1)
                     (list <sxmml-mml-transpose> 2)))
         (map (^[text]
                (map (^o (list (class-of o) (slot-ref o 'value)))
                     (filter (^o (or (is-a? o <sxmml-mml-transpose>)
                                     (is-a? o <sxmml-mml-transpose-change>)))
                             (optimize text))))
              '("K2c8K*1d8K3e8" "K2c8K*1d8K2e8")))
  (test* "第2段階で次周に必要な絶対移調を残す" '(2 3 2 3)
         (values-at-notes "K2[K2c8K*1d8]2" <sxmml-mml-transpose> <sxmml-mml-transpose-change>))
  (test* "第2段階で相対移調を含む反復後の再指定を残す" '(3 4 5 3)
         (values-at-notes "K2[K*1c8]3K3d8" <sxmml-mml-transpose> <sxmml-mml-transpose-change>))
  (test* "第2段階で脱出後の移調を追跡する" '(2 4 4 2)
         (values-at-notes "K2[c8:K4d8]2K2e8" <sxmml-mml-transpose> <sxmml-mml-transpose-change>))
  (test* "第2段階でLへの戻りを考慮して移調を残す" '(2 4 2 4)
         (values-at-notes "K2LK2c8K4d8" <sxmml-mml-transpose> <sxmml-mml-transpose-change> 2))
  (test* "第2段階で初期値不明の相対移調を保持する"
         (list (list <sxmml-mml-transpose-change> 1) (list <sxmml-mml-transpose> 1))
         (map (^o (list (class-of o) (slot-ref o 'value)))
              (filter (^o (or (is-a? o <sxmml-mml-transpose>)
                              (is-a? o <sxmml-mml-transpose-change>)))
                      (optimize "K*1c8K1d8"))))
  (test* "第2段階で同一の出力選択を除去する"
         (list (list <sxmml-mml-output-switch> 1))
         (map (^o (list (class-of o) (slot-ref o 'value)))
              (filter (^o (is-a? o <sxmml-mml-output-switch>)) (optimize "P1c8P1d8"))))
  (test* "第2段階で脱出後の出力選択を追跡する" '(1 3 3 1)
         (values-at-notes "P1[c8:P3d8]2P1e8" <sxmml-mml-output-switch>))
  (test* "第2段階でLへの戻りを考慮して出力選択を残す" '(1 3 1 3)
         (values-at-notes "P1LP1c8P3d8" <sxmml-mml-output-switch> #f 2))
  (test* "第2段階の:target?で移調と出力選択を除外すると再指定を保持する"
         '(2 2)
         (parameterize ([sxmml-environment (make <sxmml-environment>)])
           (define-track G)
           (mml G "K2P1c8K2P1d8")
           (let1 res (sxmml-ir-remove-redundant-settings
                      (test-optimize-track 'G :optimize #f)
                      :target? (^o (not (or (is-a? o <sxmml-mml-transpose>)
                                            (is-a? o <sxmml-mml-output-switch>)))))
             (list (count (cut is-a? <> <sxmml-mml-transpose>) res)
                   (count (cut is-a? <> <sxmml-mml-output-switch>) res)))))
  (test* "第2段階で隣接休符の結合を維持する" '(24)
         (map (^o (slot-ref o 'ticks)) (sxmml-ir-merge-rests (optimize "r8r8")))))

;; 命令列の圧縮で使う、既存のリピートのブロックへの組み立て (#69)
(let* ([note (^[v] (make <sxmml-mml-note> :value v :ticks 24))]
       [c (note 0)] [d (note 2)] [e (note 4)]
       [start1 (make <sxmml-mml-repeat-start>)] [start2 (make <sxmml-mml-repeat-start>)]
       [break1 (make <sxmml-mml-repeat-break>)]
       [end1 (make <sxmml-mml-repeat-end> :value 3)] [end2 (make <sxmml-mml-repeat-end> :value 2)]
       ;; [c [d]2 : e]3
       [lis (list start1 c start2 d end2 break1 e end1)]
       [structure (with-module sxmml.optimizer %repeat-structure)]
       [flatten (with-module sxmml.optimizer %repeat-flatten)]
       [expansion (with-module sxmml.optimizer %repeat-expansion)]
       [same-objects? (^[a b] (and (= (length a) (length b)) (every eq? a b)))])
  (test* "repeat structure round-trips" #t
         (same-objects? lis (flatten (structure lis) '())))
  (test* "repeat expansion" #t
         (same-objects? (list c d d e c d d e c d d) (expansion (structure lis) '())))
  (let ([items (structure lis)] [tail (list e c)])
    (test* "反復の平坦化は後続列と入力を保持する" '(#t #t #t)
           (let1 result (flatten items tail)
             (list (same-objects? (append lis (list e c)) result)
                   (same-objects? lis (flatten items '())) (same-objects? (list e c) tail)))))
  (let ([items (structure lis)] [tail (list e c)])
    (test* "反復の展開は出現順と後続列と入力を保持する" '(#t #t #t)
           (let1 result (expansion items tail)
             (list (same-objects? (list c d d e c d d e c d d e c) result)
                   (same-objects? lis (flatten items '())) (same-objects? (list e c) tail)))))
  (let ([outputs (vector (list c) (list d) (list e))] [tail (list c)])
    (test* "反復木の連結と脱出と反復を後続列の前へ復元する" '(#t #t #t)
           (let1 result ((with-module sxmml.optimizer %repeat-tree->ir)
                        (make-concat (make-literal 0)
                                     (make-final 3 (make-repeat 2 (make-literal 1)) (make-literal 2)))
                        outputs tail)
             (list (and (= (length result) 9)
                        (every (make-sxmml-native-ir-comparison)
                               (list c start1 start2 d end2 break1 e end1 c) result))
                   (equal? outputs (vector (list c) (list d) (list e))) (same-objects? (list c) tail)))))
  (test* "反復比較は左列だけが先に終われば不一致" #f
         ((make-sxmml-native-ir-comparison) (list c) (list c d)))
  (test* "反復比較は右列だけが先に終われば不一致" #f
         ((make-sxmml-native-ir-comparison) (list c d) (list c)))
  (let* ([input (append-map (^_ (list (note 0) (make <sxmml-mml-tie>)
                                    (make <sxmml-mml-tie>) (make <sxmml-mml-tie>) (note 2))) '(1 2 3))]
         [result (sxmml-ir-compress-repeats input)])
    (check-repeat-ir result ((with-module sxmml.optimizer %repeat-structure) input))
    (test* "複数のタイをまとめても復元した命令の順序を保つ" #t
           (let1 expanded (expansion (structure result) '())
             (and (= (length input) (length expanded))
                  (every (make-sxmml-native-ir-comparison) input expanded)))))
  (test* "a repeat without its end fails" (test-error <error>)
         (structure (list start1 c)))
  (test* "a repeat end without its start fails" (test-error <error>)
         (structure (list c end1)))
  ;; 同値判定。オブジェクトはクラスと全スロット、ブロックは回数・: の有無・本文で比べる
  (let ([same? (make-sxmml-native-ir-comparison)]
        [block (^[text-items count break?]
                 (car (structure `(,(make <sxmml-mml-repeat-start>)
                                   ,@(if break?
                                       (list (car text-items) (make <sxmml-mml-repeat-break>) (cadr text-items))
                                       text-items)
                                   ,(make <sxmml-mml-repeat-end> :value count)))))])
    (test* "same notes are same" #t (same? (note 0) (note 0)))
    (test* "notes with different ticks are not same" #f
           (same? (note 0) (make <sxmml-mml-note> :value 0 :ticks 12)))
    (test* "a note and a rest are not same" #f
           (same? (note 0) (make <sxmml-mml-rest> :value 0 :ticks 24)))
    (test* "lfo switches on different channels are not same" '(#f #f)
           (list (same? (make <sxmml-mml-lfo-switch> :value 1 :channel 'A)
                        (make <sxmml-mml-lfo-switch> :value 1 :channel 'B))
                 (same? (make <sxmml-mml-lfo-switch> :value 1 :channel #f)
                        (make <sxmml-mml-lfo-switch> :value 1 :channel 'A))))
    (test* "rhythm volumes on different instruments are not same" #f
           (same? (make <sxmml-rhythm-volume> :bass 1) (make <sxmml-rhythm-volume> :snare 1)))
    ;; value を持たない命令はスロットが未束縛のまま比べる
    (test* "unbound slots are compared" '(#t #f)
           (list (same? (make <sxmml-mml-tie>) (make <sxmml-mml-tie>))
                 (same? (make <sxmml-mml-repeat-start>) (make <sxmml-mml-tie>))))
    (test* "blocks compare counts, breaks and bodies" '(#t #f #f #f)
           (list (same? (block (list (note 0) (note 2)) 2 #f) (block (list (note 0) (note 2)) 2 #f))
                 (same? (block (list (note 0) (note 2)) 2 #f) (block (list (note 0) (note 2)) 3 #f))
                 (same? (block (list (note 0) (note 2)) 2 #t) (block (list (note 0) (note 2)) 2 #f))
                 (same? (block (list (note 0) (note 2)) 2 #f) (note 0))))))

(let* ([sxlc-command (make-test-sxlc-command)]
       [workdir (sys-mkdtemp (build-path (temporary-directory) "sxmml-test"))])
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
  ;; sxlc-status の結果から、終了値と、pattern に一致する標準エラー出力の行の有無を返す
  (define (status-and-message result pattern)
    (list (car result) (boolean (any pattern (cadr result)))))
  ;; forms を最適化の水準 level で PMD 向けに変換し、トラック A の行を返す。
  (define (optimized-line name level forms)
    (let1 source (work-file #"optimize-~|name|.sxl")
      (with-output-to-file source (^[] (for-each write forms)))
      (parameterize ([sxmml-environment (make <sxmml-environment>)])
        (sxmml-mode-select! 'pmd-source)
        (load source)
        (let1 result ((slot-ref (sxmml-mode-get) 'backend)
                      (make-sxmml-output-environment (sxmml-environment)
                        :output (path-swap-extension source "mml")
                        :optimize (test-level-number level) :source source))
          (find #/^A / (string-split (file->string (slot-ref result 'output)) "\r\n"))))))
  ;; forms を読み込み、トラック track を最適化の水準 level で最適化した列を返す
  (define (optimized-objects track level forms)
    (let1 source (work-file "optimize-objects.sxl")
      (with-output-to-file source (^[] (for-each write forms)))
      (parameterize ([sxmml-environment (make <sxmml-environment>)]
                     [sxmml-source-file source])
        (sxmml-mode-select! 'pmd-source)
        (load source)
        (test-optimize-track track :optimize level))))
  (unwind-protect
      (begin
        ;; 最適化は、チャンネルの違う LFO の命令を互いに上書きしない (#64)。
        ;; 同じチャンネルの冗長な命令は落とす。PMD ではチャンネルの省略を A へ正規化する (#247)
        (let1 lfo-defs '((define-lfo L1 (list 1 2 -3 4))
                         (define-lfo L2 (list 5 6 7 8))
                         (define-lfo 1 (list 9 10 11 12)))
          (dolist (case `((#t "Mf Mf{B} c" "*0*B0o4c")
                          (#t "Mf{B} Mf c" "*B0*0o4c")
                          (#t "Mt Mt{B} c" "*1*B1o4c")
                          (#t "M{L1 A} M{L1 B} c" "M1,2,-3,4MB1,2,-3,4o4c")
                          (#t "Mt Mf c" "*0o4c")
                          (#t "Mt Mf{A} c" "*0o4c")
                          (#t "M1 M{L1 A} c" "M1,2,-3,4o4c")
                          (:full "Mf Mf{B} c" "*0*B0o4c")
                          (:full "M{L1 A} M{L1 B} c" "M1,2,-3,4MB1,2,-3,4o4c")
                          (:full "Mf c Mf{B} c" "*0o4c*B0c")
                          (:full "M{L1 A} c M{L1 B} c" "M1,2,-3,4o4cMB1,2,-3,4c")
                          (:full "Mt Mf{A} c" "*0o4c")
                          (:full "Mt c Mt c" "*1o4cc")
                          (:full "M1 c M{1 A} d" "M9,10,11,12o4cd")
                          (:full "M{L1 A} c M1 d M{L1 A} e" "M1,2,-3,4o4cM9,10,11,12dM1,2,-3,4e")
                          (:full "Mt{A} c Mf d Mt{A} e" "*1o4c*0d*1e")
                          (:full "M{L1 A} c M{L2 B} c M{L1 A} c" "M1,2,-3,4o4cMB5,6,7,8cc")
                          (:full "[Mt c Mt{B} c]2" "[*1o4c*B1c]2")
                          (:full "Mt{B} [Mt c Mt{B} c]2" "*B1[*1o4cc]2")
                          (:full "Mt [c Mt c Mf{B} c]2" "*1[o4cc*B0c]2")
                          (:full "M{L1 A} [c M{L1 A} c M{L2 B} c]2" "M1,2,-3,4[o4ccMB5,6,7,8c]2")
                          (:full "Mt [Mt{B} c Mt c Mf c]2" "*1[*B1o4c*1c*0c]2")
                          (:full "Mt c [Mt c Mf c]2" "*1o4c[*1c*0c]2")))
            (test* #"LFO commands \"~(cadr case)\" with optimize ~(car case)"
                   #"A l%24~(caddr case)"
                   (optimized-line "lfo" (car case)
                                   `(,@lfo-defs (mml A ,(cadr case)))))))
        ;; 命令列の反復による圧縮 (#69)。多くは、同じ形を手で書いた MML の :full の出力と比べる
        (let ([nest (^[depth body] (string-append (make-string depth #\[) body
                                                  (string-join (make-list depth "]2") "")))]
              [expansion (with-module sxmml.optimizer %repeat-expansion)]
              [structure (with-module sxmml.optimizer %repeat-structure)]
              [same? (make-sxmml-native-ir-comparison)])
          (dolist (case '(("[aaaaaaaa]2" "[[o4a]8]2")
                          ("[[aaaaaa]4[aaaaaa]4]2" "[[[[o4a]6]4]2]2")
                          ("[ab]3ab" "[o4ab]3ab")
                          ("cdcdcdcdLcdcdcdcd" "[o4cd]4L[cd]4")
                          ("c4c4c4c4c4c4c8" "[o4c]6c%12")))
            (test* #"\"~(car case)\" with optimize :repeat"
                   #"A l%24~(cadr case)"
                   (optimized-line "repeat" :repeat `((mml A ,(car case))))))
          (dolist (case '(("cdecdecdecd" "[cd:e]4")
                          ;; 本文が空の既存リピートと、短い列は :full と同じ
                          ("[]2c" "[]2c") ("[c:]2" "[c:]2") ("[:c]2" "[:c]2")
                          ("c" "c") ("cL" "cL") ("L" "L")))
            (test* #"\"~(car case)\" with optimize :repeat is \"~(cadr case)\" with :full"
                   (optimized-line "repeat-hand" :full `((mml A ,(cadr case))))
                   (optimized-line "repeat" :repeat `((mml A ,(car case))))))
          ;; & は音符の直後に置くので、音符と & の間にループの境界を入れない
          (test* "a tie stays right after its note" "A l%24[o4c&]4c"
                 (optimized-line "repeat" :repeat '((mml A "c&c&c&c&c"))))
          (test* "a tie stays right after its note with optimize :repeat-expand" "A l%24[o4c&]4c"
                 (optimized-line "repeat" :repeat-expand '((mml A "[c&]4c"))))
          ;; L を含むブロックは区切りとし、生成するループに入れない。展開もせず、本文だけを
          ;; 圧縮する。MML の解析は反復の中の L を失敗にする (#94) ので、オブジェクトの列を直接渡す
          (let ([objects (^[text]
                           (let loop ([cs (string->list text)] [res '()])
                             (if (null? cs)
                               (reverse res)
                               (case (car cs)
                                 [(#\[) (loop (cdr cs) (cons (make <sxmml-mml-repeat-start>) res))]
                                 [(#\]) (loop (cddr cs) (cons (make <sxmml-mml-repeat-end>
                                                                 :value (digit->integer (cadr cs)))
                                                               res))]
                                 [(#\:) (loop (cdr cs) (cons (make <sxmml-mml-repeat-break>) res))]
                                 [(#\L) (loop (cdr cs) (cons (make <sxmml-mml-loop>) res))]
                                 [else (loop (cdr cs) (cons (make <sxmml-mml-note> :ticks 24
                                                              :value (assv-ref '((#\c . 0) (#\d . 2) (#\e . 4)
                                                                                 (#\f . 5) (#\g . 7) (#\a . 9)
                                                                                 (#\b . 11))
                                                                               (car cs)))
                                                            res))]))))]
                [text (^[lis]
                        (apply string-append
                         (map (^o (cond [(is-a? o <sxmml-mml-repeat-start>) "["]
                                        [(is-a? o <sxmml-mml-repeat-end>) #"]~(slot-ref o 'value)"]
                                        [(is-a? o <sxmml-mml-repeat-break>) ":"]
                                        [(is-a? o <sxmml-mml-loop>) "L"]
                                        [else (string (string-ref "c d ef g a b" (slot-ref o 'value)))]))
                              lis)))]
                [optimize-repeat (lambda (ir expand?) (sxmml-ir-compress-repeats ir :expand-small expand?))])
            (dolist (phrase '("[cLd]3" "[c:d:e]3"))
              (test* #"O9で展開対象外の反復を保つ: ~phrase" phrase
                     (text (sxmml-pmd-ir-optimize (objects phrase) 9))))
            (dolist (case '(("cdefgab[dLe]2cdefgab" #f "cdefgab[dLe]2cdefgab")
                            ("[cdcdcdcdLcdcdcdcd]2" #f "[[cd]4L[cd]4]2")
                            ("[cdLcd]2" #t "[cdLcd]2")
                            ("[c:Ld]1" #t "[c:Ld]1")))
              (test* #"\"~(car case)\" keeps L out of generated loops (expand? ~(cadr case))"
                     (caddr case)
                     (text (optimize-repeat (objects (car case)) (cadr case))))))
          ;; ブロックの 2 個目以降の : も区切りとし、そのブロックは展開しない。MML の解析は
          ;; 2 個目以降の : を失敗にする (#92) ので、オブジェクトの列を直接渡す
          (let* ([d (^[] (make <sxmml-mml-note> :value 2 :ticks 24))]
                 [break (^[] (make <sxmml-mml-repeat-break>))]
                 ;; [c:d:d:d:d:d]2
                 [lis (list (make <sxmml-mml-repeat-start>) (make <sxmml-mml-note> :value 0 :ticks 24)
                            (break) (d) (break) (d) (break) (d) (break) (d) (break) (d)
                            (make <sxmml-mml-repeat-end> :value 2))]
                 [optimize-repeat (lambda (ir expand?) (sxmml-ir-compress-repeats ir :expand-small expand?))])
            (dolist (expand? '(#f #t))
              (test* #"a second break stays out of generated loops (expand? ~expand?)" #t
                     (let1 result (optimize-repeat lis expand?)
                       (and (= (length result) (length lis)) (every eq? result lis))))))
          ;; 圧縮すると入れ子が 33 段になる区間は圧縮しない
          (test* "nesting deeper than 32 is kept"
                 (optimized-line "repeat-hand" :full `((mml A ,(nest 32 "cccccc"))))
                 (optimized-line "repeat" :repeat `((mml A ,(nest 32 "cccccc")))))
          (test* "nesting up to 32 is compressed" #t
                 (boolean (#/\[o4c\]6/ (optimized-line "repeat" :repeat `((mml A ,(nest 31 "cccccc")))))))
          (test* "rhythm L stays outside loops" '(0 2)
                 (let1 lis (optimized-objects 'L :repeat
                                              '((rhythm L "@b8@s8@b8@s8@b8@s8@b8@s8L@b8@s8@b8@s8@b8@s8@b8@s8")))
                   (list (let loop ([rest lis] [depth 0])
                           (cond [(is-a? (car rest) <sxmml-mml-loop>) depth]
                                 [(is-a? (car rest) <sxmml-mml-repeat-start>) (loop (cdr rest) (+ depth 1))]
                                 [(is-a? (car rest) <sxmml-mml-repeat-end>) (loop (cdr rest) (- depth 1))]
                                 [else (loop (cdr rest) depth)]))
                         (count (cut is-a? <> <sxmml-mml-repeat-start>) lis))))
          ;; :repeat-expand は、展開後の長さが上限以下の既存のリピートを展開してから圧縮する
          (dolist (case '(("[aaaaaaaa]2" "[o4a]16")
                          ("[[aaaaaa]4[aaaaaa]4]2" "[o4a]96")
                          ("[ab]3ab" "[o4ab]4")
                          ("[cdcdcdcd]1" "[o4cd]4")))
            (test* #"\"~(car case)\" with optimize :repeat-expand"
                   #"A l%24~(cadr case)"
                   (optimized-line "repeat" :repeat-expand `((mml A ,(car case))))))
          ;; 展開した [cd]64 を含む周期は 128 を超え、2 周期が窓幅 256 に収まらない。
          ;; :repeat-expand は窓幅を広げ、:repeat と同じく外側の反復を見つける
          (test* "a period longer than 128 is found with optimize :repeat-expand"
                 (optimized-line "repeat" :repeat '((mml A "c4d8e16f4g8a16b4[cd]64c4d8e16f4g8a16b4[cd]64")))
                 (optimized-line "repeat" :repeat-expand '((mml A "c4d8e16f4g8a16b4[cd]64c4d8e16f4g8a16b4[cd]64"))))
          (test* "a block of count 1 is kept with optimize :repeat"
                 "A l%24[[o4cd]4]1"
                 (optimized-line "repeat" :repeat '((mml A "[cdcdcdcd]1"))))
          ;; [cd]3 は展開後の長さ 6 が上限 4 を超えるのでブロックのまま、[cd]2 は展開する
          (test* "a block longer than the limit is kept" '(#t 5)
                 (let* ([o (^[] (make <sxmml-mml-note> :value 0 :ticks 24))]
                        [lis (list (make <sxmml-mml-repeat-start>) (o) (o) (make <sxmml-mml-repeat-end> :value 3)
                                   (make <sxmml-mml-repeat-start>) (o) (o) (make <sxmml-mml-repeat-end> :value 2))]
                        [items ((with-module sxmml.optimizer %repeat-expand-small) (structure lis) 4)])
                   (list ((with-module sxmml.optimizer %repeat-block?) (car items)) (length items))))
          ;; 別の読み込みで作った :full と :repeat の列は、展開すると同値なオブジェクトが同じ順に並ぶ
          (dolist (text '("[aaaaaaaa]2" "[ab]3ab" "cdecdecdecd" "cdcdcdcdLcdcdcdcd"
                          "[cdcdcdcd]1" "c4c4c4c4c4c4c8" "[c:]2" "v10cdv12cdv10cdv12cd" "[c&c&]4"))
            (dolist (level '(:repeat :repeat-expand))
              (test* #"\"~|text|\" keeps its expansion with optimize ~level" #t
                     (let ([a (expansion (structure (optimized-objects 'A :full `((mml A ,text)))) '())]
                           [b (expansion (structure (optimized-objects 'A level `((mml A ,text)))) '())])
                       (and (= (length a) (length b)) (every same? a b)))))))
        ;; 最適化で不正なチャンネルの命令が落ちず、-O 0 と同じく失敗する (#64)
        (let1 source (source-output "lfo-invalid-channel"
                                   "(mml A \"Mt{C} Mt c\")")
          (test* "an invalid LFO channel fails with optimize level 1"
                 '(1 #t)
                 (status-and-message (sxlc-status "-O" "1" "-m" "pmd" "-o" (work-file "lfo-invalid.mml") source)
                                     #/invalid LFO channel/)))
      )
    (remove-directory* workdir)))

(let* ([workdir (sys-mkdtemp (build-path (temporary-directory) "sxmml-test"))])
  (define (work-file name) (build-path workdir name))
  (define (source-output path forms)
    (with-output-to-file path (^[] (for-each write forms)))
    path)
  ;; ヘッダの 13 個の位置が指す区間の順。PMD4 の音色表の区間は、続くメタ情報を含む。
  (define binary-sections '(A B C D E F G H I J K R voice))
  ;; モードを選んでソースを読み込み、このプロセスで生成した .m の内容を返す。
  ;; level は最適化の水準。省略時は sxlc の既定の -O 1 と同じ最適化を使う。
  (define (make-binary-data name mode forms :optional (level #t))
    (let1 source (source-output (work-file #"bytes-~|name|.sxl") forms)
      (parameterize ([sxmml-environment (make <sxmml-environment>)])
        (sxmml-mode-select! mode)
        (load source)
        (let1 result ((slot-ref (sxmml-mode-get) 'backend)
                      (make-sxmml-output-environment (sxmml-environment)
                        :output (path-swap-extension source "m")
                        :optimize (test-level-number level) :source source))
          (file->bytevector (slot-ref result 'output))))))
  (define (hex-bytes data :optional (start 0) (end (u8vector-length data)))
    (string-join (map (cut format "~2,'0x" <>) (u8vector->list data start end)) " "))
  (define (section-hex data name)
    (let ([position (^i (+ 1 (u8vector-ref data (+ 1 (* i 2)))
                           (ash (u8vector-ref data (+ 2 (* i 2))) 8)))]
          [index (- 13 (length (memq name binary-sections)))])
      (hex-bytes data (position index)
                 (if (< index 12) (position (+ index 1)) (u8vector-length data)))))
  (unwind-protect
      (begin
        ;; 圧縮で生成した : を含むループは、同じ形を手で書いた MML と同じバイト内容になる (#69)
        (test* "pmd-binary の生成したループ"
               (section-hex (make-binary-data "rep-hand" 'pmd-binary '((mml A "[cd:e]4"))) 'A)
               (section-hex (make-binary-data "rep-gen" 'pmd-binary '((mml A "cdecdecdecd")) :repeat) 'A))
      )
    (remove-directory* workdir)))

(let* ([a (make <sxmml-mml-note> :value 48 :ticks 12)]
       [b (make <sxmml-mml-note> :value 50 :ticks 24)]
       [tracks (list (list a) '() (list b))])
  (test* "並列圧縮は空列の位置と入力順を保つ" (map sxmml-ir-compress-repeats tracks)
         (sxmml-ir-compress-repeats-batch tracks :jobs 2))
  (test* "ワーカーで発生した圧縮エラー" (test-error <error> "MML terminated before repeat end")
         (sxmml-ir-compress-repeats-batch
           (list (list a) (list (make <sxmml-mml-repeat-start>))) :jobs 2)))

(let ()
  (define (ir phrase)
    (parameterize ([sxmml-environment (make <sxmml-environment>)])
      (define-track A)
      (mml A phrase)
      (sxmml-ir-flatten (slot-ref (sxmml-track-get 'A) 'compiled-data))))
  (define same? (make-sxmml-native-ir-comparison))
  (define (check phrase expected)
    (let ([result (sxmml-pmd-ir-optimize (ir phrase) 9)]
          [want (ir expected)])
      (test* (format #f "PMD O9: ~a → ~a" phrase expected) #t
             (and (= (length want) (length result)) (every same? want result)))))
  (check "[rcr]4" "[rcr]4")
  (check "[r8]4" "r2")
  (check "[v8c]6" "[v8c]6")
  (check "r8r8c" "r4c"))

(test* "全幅探索の警告は3,072を超える最初の区間で1回" '(3073)
       (let* ([counts '()]
              [before ((with-module sxmml.optimizer %large-search-notifier)
                       (^[n] (push! counts n)))])
         (for-each before '(3072 3073 4000))
         counts))

(let* ([n (make <sxmml-mml-note> :value 48 :ticks 12)]
       [start (make <sxmml-mml-repeat-start>)]
       [end (make <sxmml-mml-repeat-end> :value 1)]
       [body (make-list 8 n)]
       [deep (append (make-list 16 start) body (make-list 16 end))]
       [depth-of (with-module sxmml.optimizer %repeat-depth)])
  (test* "max-depth 16では16段の既存反復内で17段目を作らない" 16
         (depth-of (sxmml-ir-compress-repeats deep :max-depth 16)))
  (test* "max-depth 既定(32)では16段の既存反復内も圧縮して17段にできる" 17
         (depth-of (sxmml-ir-compress-repeats deep)))
  (test* "max-depth 0では平坦列に新規反復を作らない" 0
         (depth-of (sxmml-ir-compress-repeats body :max-depth 0)))
  (test* "max-depth は sxmml-ir-compress-repeats-batch へ伝播する" '(16 1)
         (map depth-of (sxmml-ir-compress-repeats-batch (list deep body) :jobs 2 :max-depth 16)))
  (test* "max-depth は sxmml-ir-optimize-full-repeat へ伝播する" 0
         (depth-of (sxmml-ir-optimize-full-repeat body #f 0)))
  (test* "max-depth 負数はエラー" (test-error <sxmml-value-error>)
         (sxmml-ir-compress-repeats body :max-depth -1))
  (test* "max-depth 非整数はエラー" (test-error <sxmml-value-error>)
         (sxmml-ir-compress-repeats body :max-depth 1.5))
  (test* "max-depth 非数値はエラー" (test-error <sxmml-value-error>)
         (sxmml-ir-compress-repeats-batch (list body) :max-depth 'a)))

;; 1引数ジェネリック関数による最適化属性と共有設定の保護 (#226)
(define-class <test-shared-setting> (<sxmml-mml-shared-setting>) ())
(define-method sxmml-ir-setting-key ((obj <test-shared-setting>)) 'test-shared)

(define-class <test-shared-with-state-key> (<sxmml-mml-shared-setting>) ())
(define-method sxmml-ir-setting-key ((obj <test-shared-with-state-key>)) 'test-shared-state)
(define-method sxmml-ir-state-key ((obj <test-shared-with-state-key>)) 'test-shared-state)

(let ([n (make <sxmml-mml-note> :value 48 :ticks 12)]
      [v1 (make <sxmml-mml-voice> :value 'v1)]
      [vol (make <sxmml-mml-volume> :value 100)]
      [vc (make <sxmml-mml-volume-change> :value 4)]
      [t1 (make <sxmml-mml-tempo> :value 120)]
      [lfo (make <sxmml-mml-lfo> :value 'L1 :channel 'A)]
      [sw (make <sxmml-mml-lfo-switch> :value #t :channel 'A)]
      [s1 (make <test-shared-setting> :value 1)]
      [s2 (make <test-shared-setting> :value 2)]
      [sg1 (make <test-shared-with-state-key> :value 1)]
      [sg2 (make <test-shared-with-state-key> :value 2)])
  (test* "ジェネリック関数による最適化キーと相対判定"
         '((#f #f #f)
           (voice #f voice)
           (volume #f volume)
           (volume #t volume)
           (tempo #f #f)
           ((lfo . A) #f (lfo . A))
           ((lfo-switch . A) #f (lfo-switch . A))
           (test-shared #f #f))
         (map (^[o] (list (sxmml-ir-setting-key o)
                          (sxmml-ir-relative-setting? o)
                          (sxmml-ir-state-key o)))
              (list n v1 vol vc t1 lfo sw s1)))
  (test* "共有設定の独自サブクラスはPass 1で整理されPass 2では除去されない"
         '(2 2)
         (map (cut slot-ref <> 'value)
              (filter (cut is-a? <> <test-shared-setting>)
                      (sxmml-ir-optimize (list s1 s2 n s2 n)))))
  (test* "共有設定は派生クラスでstate-keyを定義してもPass 2では構造上除去されない"
         '(2 2)
         (map (cut slot-ref <> 'value)
              (filter (cut is-a? <> <test-shared-with-state-key>)
                      (sxmml-ir-optimize (list sg1 sg2 n sg2 n))))))

;; フィルタ引数によるバックエンド／トラック単位の対象除外 (#226)
(let ([n (make <sxmml-mml-note> :value 48 :ticks 12)]
      [v1 (make <sxmml-mml-voice> :value 'v1)]
      [v2 (make <sxmml-mml-voice> :value 'v2)]
      [vol0 (make <sxmml-mml-volume> :value 0)]
      [vol10 (make <sxmml-mml-volume> :value 10)]
      [vc2 (make <sxmml-mml-volume-change> :value 2)]
      [vol1 (make <sxmml-mml-volume> :value 80)]
      [vol2 (make <sxmml-mml-volume> :value 90)]
      [rs (make <sxmml-mml-repeat-start>)]
      [re2 (make <sxmml-mml-repeat-end> :value 2)]
      [keep-voice? (^[o] (not (is-a? o <sxmml-mml-voice>)))])
  (test* "Pass 1: :target? で除外した命令は畳み込まれず境界になる"
         '(80 v1 v2 90)
         (map (cut slot-ref <> 'value)
              (filter (cut is-a? <> <sxmml-mml-setting>)
                      (sxmml-ir-optimize-local (list vol1 v1 v2 vol2 n) :target? keep-voice?))))
  (test* "Pass 2: :target? で除外した命令は同一値でも除去されない"
         '(v1 80 v1)
         (map (cut slot-ref <> 'value)
              (filter (cut is-a? <> <sxmml-mml-setting>)
                      (sxmml-ir-remove-redundant-settings (list v1 vol1 n v1 vol1 n) :target? keep-voice?))))
  (test* "Pass 2: 同一キーの相対変更のみを除外しても状態追跡が壊れない"
         '(10 2 10)
         (map (cut slot-ref <> 'value)
              (filter (cut is-a? <> <sxmml-mml-setting>)
                      (sxmml-ir-remove-redundant-settings
                       (list vol10 n vc2 n vol10 n)
                       :target? (cut is-a? <> <sxmml-mml-volume>)))))
  (test* "Pass 2: 同一キーの一部値のみを除外しても状態追跡が壊れない"
         '(10 0 10)
         (map (cut slot-ref <> 'value)
              (filter (cut is-a? <> <sxmml-mml-setting>)
                      (sxmml-ir-remove-redundant-settings
                       (list vol10 n vol0 n vol10 n)
                       :target? (^[o] (not (and (is-a? o <sxmml-mml-volume>)
                                                (= (slot-ref o 'value) 0))))))))
  (test* "sxmml-ir-optimize へ :local-target? と :state-target? が伝播する"
         '(80 v1 v2 90 v2)
         (map (cut slot-ref <> 'value)
              (filter (cut is-a? <> <sxmml-mml-setting>)
                      (sxmml-ir-optimize (list vol1 v1 v2 vol2 n v2 vol2 n)
                                         :local-target? keep-voice? :state-target? keep-voice?))))
  (test* "sxmml-ir-optimize-with-repeats へ :local-target? と :state-target? が伝播する"
         '(80 v1 v2 90 v2)
         (map (cut slot-ref <> 'value)
              (filter (cut is-a? <> <sxmml-mml-setting>)
                      (sxmml-ir-optimize-with-repeats (list vol1 v1 v2 vol2 n v2 vol2 n)
                                                      :local-target? keep-voice? :state-target? keep-voice?))))
  (test* "sxmml-ir-optimize-with-repeat-expansion へ :local-target? と :state-target? が伝播する"
         '(80 v1 v2 90 v2)
         (map (cut slot-ref <> 'value)
              (filter (cut is-a? <> <sxmml-mml-setting>)
                      (sxmml-ir-optimize-with-repeat-expansion (list vol1 v1 v2 vol2 n v2 vol2 n)
                                                               :local-target? keep-voice? :state-target? keep-voice?))))
  (test* "sxmml-ir-optimize-full-repeat へ local-target? と state-target? が伝播する"
         '(80 v1 v2 90 v2)
         (map (cut slot-ref <> 'value)
              (filter (cut is-a? <> <sxmml-mml-setting>)
                      (sxmml-ir-optimize-full-repeat (list vol1 v1 v2 vol2 n v2 vol2 n)
                                                     #f 32 keep-voice? keep-voice?))))
  (test* "sxmml-ir-optimize-full-repeat の反復展開あり経路でも local-target? と state-target? が伝播する"
         '(v1 v2 v1 v2)
         (map (cut slot-ref <> 'value)
              (filter (cut is-a? <> <sxmml-mml-voice>)
                      (sxmml-ir-optimize-full-repeat (list rs v1 v2 n re2)
                                                     #f 0 keep-voice? keep-voice?))))
  (test* "不正な target? はエラー"
         (test-error <sxmml-value-error>)
         (sxmml-ir-optimize-local (list v1 n) :target? 'bad))
  (test* "不正な state-target? はエラー"
         (test-error <sxmml-value-error>)
         (sxmml-ir-remove-redundant-settings (list v1 n) :target? 123))
  (test* "sxmml-ir-optimize-full-repeat の不正な local-target? はエラー"
         (test-error <sxmml-value-error>)
         (sxmml-ir-optimize-full-repeat (list v1 n) #f 32 'bad #f))
  (test* "sxmml-ir-optimize-full-repeat の不正な state-target? はエラー"
         (test-error <sxmml-value-error>)
         (sxmml-ir-optimize-full-repeat (list v1 n) #f 32 #f 'bad)))

;; <sxmml-mml-hardware-lfo> の最適化キーと Pass 1 / Pass 2 動作 (#223)
(let ([n (make <sxmml-mml-note> :value 48 :ticks 12)]
      [h1 (make <sxmml-mml-hardware-lfo> :value 'osc1)]
      [h2 (make <sxmml-mml-hardware-lfo> :value 'osc2)])
  (test* "<sxmml-mml-hardware-lfo>はPass 1のキーを持ちPass 2の対象外である"
         '(hardware-lfo #f #f)
         (list (sxmml-ir-setting-key h1)
               (sxmml-ir-relative-setting? h1)
               (sxmml-ir-state-key h1)))
  (test* "フィルタなしのPass 1で連続する<sxmml-mml-hardware-lfo>は最後を残す"
         '(osc2)
         (map (cut slot-ref <> 'value)
              (filter (cut is-a? <> <sxmml-mml-hardware-lfo>)
                      (sxmml-ir-optimize-local (list h1 h2 n)))))
  (test* "Pass 2で<sxmml-mml-hardware-lfo>は共有設定として除去されない"
         '(osc2 osc2)
         (map (cut slot-ref <> 'value)
              (filter (cut is-a? <> <sxmml-mml-hardware-lfo>)
                      (sxmml-ir-optimize (list h1 h2 n h2 n))))))

;; リズム音量・パンの Pass 2 状態追跡と複数楽器命令の部分削減 (#150)
(define-class <test-rhythm-volume-extra> (<sxmml-rhythm-volume>)
  ([marker :init-keyword :marker] [extra]))

(let ()
  (define (rhythm-ir text)
    (parameterize ([sxmml-environment (make <sxmml-environment>)])
      (define-track L)
      (rhythm L text)
      (sxmml-ir-flatten (slot-ref (sxmml-track-get 'L) 'compiled-data))))
  (define (rhythm-summary ir)
    (map (^[obj]
           (cons (class-name (class-of obj))
                 (filter-map (^[slot]
                               (and (slot-exists? obj slot) (slot-bound? obj slot)
                                    (let1 val (slot-ref obj slot)
                                      (and val (cons slot val)))))
                             '(value bass snare tom cymbal hihat rimshot))))
         ir))
  (define (rhythm-settings ir)
    (filter (^[obj] (and (is-a? obj <sxmml-rhythm>) (is-a? obj <sxmml-mml-setting>))) ir))

  ;; 1. sxmml-ir-state-key の戻り値
  (test* "リズム設定の sxmml-ir-state-key"
         '(rhythm-volume rhythm-pan rhythm-volume #f)
         (list (sxmml-ir-state-key (make <sxmml-rhythm-volume> :bass 8))
               (sxmml-ir-state-key (make <sxmml-rhythm-pan> :bass 2))
               (sxmml-ir-state-key (make <sxmml-rhythm-volume-change> :bass 1))
               (sxmml-ir-state-key (make <sxmml-rhythm-volume-change> :value 1 :bass 1))))

  ;; 2. 全体音量と楽器別音量の独立追跡、および Pass 1 統合後の部分削減
  (test* "全体音量 V の不要な再指定を削除する"
         '((<sxmml-rhythm-volume> (value . 10)))
         (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "V10 @b8 V10 @b8")))))
  (test* "全体音量と楽器別音量は互いに干渉しない"
         '((<sxmml-rhythm-volume> (value . 10))
           (<sxmml-rhythm-volume> (bass . 10)))
         (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "V10 @b8 vb10 @b8")))))
  (test* "Pass 1で統合された V と vb の共存オブジェクトから V のみ部分削減する"
         '((<sxmml-rhythm-volume> (value . 10))
           (<sxmml-rhythm-volume> (bass . 8)))
         (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "V10 @b8 V10 vb8 @b8")))))

  ;; 3. 楽器別音量・相対音量・パンの不要再指定削除と相対変化量 0 の保持
  (test* "楽器別音量・相対加算後・パンの不要再指定を削除する"
         '(((<sxmml-rhythm-volume> (bass . 8)))
           ((<sxmml-rhythm-pan> (bass . 2)))
           ((<sxmml-rhythm-volume> (bass . 8))
            (<sxmml-rhythm-volume-change> (bass . 2))))
         (list (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "vb8 @b8 vb8 @b8"))))
               (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "pb2 @b8 pb2 @b8"))))
               (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "vb8 @b8 )b2 @b8 vb10 @b8"))))))
  (test* "相対変化量 0 は通常音量と同様に保持し既知状態は維持する"
         '((<sxmml-rhythm-volume> (bass . 8))
           (<sxmml-rhythm-volume-change> (bass . 0)))
         (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "vb8 @b8 )b2 (b2 @b8 vb8 @b8")))))

  ;; 4. 初期未知状態の境界
  (test* "初期未知状態では初回 V0・vb0 および相対変更後の vb を削除しない"
         '(((<sxmml-rhythm-volume> (value . 0) (bass . 0)))
           ((<sxmml-rhythm-volume-change> (bass . 2))
            (<sxmml-rhythm-volume> (bass . 8))))
         (list (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "V0 vb0 @b8"))))
               (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir ")b2 @b8 vb8 @b8"))))))

  ;; 5. 複数楽器命令の全削除と部分削減
  (test* "複数楽器命令の全スロット一致で削除・一部一致で部分削減する"
         '(((<sxmml-rhythm-volume> (bass . 8) (snare . 8)))
           ((<sxmml-rhythm-volume> (bass . 8) (snare . 9))
            (<sxmml-rhythm-volume> (snare . 8)))
           ((<sxmml-rhythm-pan> (bass . 2) (snare . 3))
            (<sxmml-rhythm-pan> (snare . 2))))
         (list (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "vb8 vs8 @bs8 v{bs}8 @bs8"))))
               (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "vb8 vs9 @bs8 v{bs}8 @bs8"))))
               (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "pb2 ps3 @bs8 p{bs}2 @bs8"))))))

  ;; 6. 反復・脱出・入れ子・L を跨ぐ追跡と部分削減
  (test* "反復・相対回数倍・脱出・L を跨ぐリズム設定の追跡"
         '(;; 次周で変化するため反復内 vb8 を残す
           ((<sxmml-rhythm-volume> (bass . 8))
            (<sxmml-rhythm-volume> (bass . 8))
            (<sxmml-rhythm-volume-change> (bass . 1)))
           ;; 8 + 1*3 = 11 のため末尾 vb11 を削除
           ((<sxmml-rhythm-volume> (bass . 8))
            (<sxmml-rhythm-volume-change> (bass . 1)))
           ;; 11 -> 10 のため末尾 vb10 は残す
           ((<sxmml-rhythm-volume> (bass . 8))
            (<sxmml-rhythm-volume-change> (bass . 1))
            (<sxmml-rhythm-volume> (bass . 10)))
           ;; 脱出あり2回反復の出口は 1 周目後半の pb2 なので末尾 pb2 は削除、pb1 は残す
           ((<sxmml-rhythm-pan> (bass . 1))
            (<sxmml-rhythm-pan> (bass . 2)))
           ((<sxmml-rhythm-pan> (bass . 1))
            (<sxmml-rhythm-pan> (bass . 2))
            (<sxmml-rhythm-pan> (bass . 1)))
           ;; L 2 周目入口は pb2 なので L 直後の pb1 を残す
           ((<sxmml-rhythm-pan> (bass . 1))
            (<sxmml-rhythm-pan> (bass . 1))
            (<sxmml-rhythm-pan> (bass . 2)))
           ;; 入れ子反復: 8 + (1*2)*3 = 14 のため末尾 vb14 は削除、vb13 は残す
           ((<sxmml-rhythm-volume> (bass . 8))
            (<sxmml-rhythm-volume-change> (bass . 1)))
           ((<sxmml-rhythm-volume> (bass . 8))
            (<sxmml-rhythm-volume-change> (bass . 1))
            (<sxmml-rhythm-volume> (bass . 13)))
           ;; 反復入口で bass=8 は共通・snare は 8/9 不一致 -> v{bs}8 から bass のみ削減
           ((<sxmml-rhythm-volume> (bass . 8) (snare . 8))
            (<sxmml-rhythm-volume> (snare . 8))
            (<sxmml-rhythm-volume> (snare . 9))))
         (list (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "vb8 [vb8 @b8 )b1 @b8]2"))))
               (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "vb8 [)b1 @b8]3 vb11 @b8"))))
               (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "vb8 [)b1 @b8]3 vb10 @b8"))))
               (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "pb1 [@b8 : pb2 @b8]2 pb2 @b8"))))
               (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "pb1 [@b8 : pb2 @b8]2 pb1 @b8"))))
               (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "pb1 L pb1 @b8 pb2 @b8"))))
               (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "vb8 [[)b1 @b8]2 @b8]3 vb14 @b8"))))
               (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "vb8 [[)b1 @b8]2 @b8]3 vb13 @b8"))))
               (rhythm-summary (rhythm-settings (sxmml-ir-optimize (rhythm-ir "vb8 vs8 [v{bs}8 @bs8 vs9 @s8]2"))))))

  ;; 7. :value 非 #f の <sxmml-rhythm-volume-change> 通過時の状態破棄（clobber）
  (let ([emit (make <sxmml-rhythm-emit> :value #t :bass #t :snare #t :ticks 12)]
        [clobber (make <sxmml-rhythm-volume-change> :value 2 :bass 1)]
        [b+1 (make <sxmml-rhythm-volume-change> :bass 1)]
        [v10b8 (make <sxmml-rhythm-volume> :value 10 :bass 8)]
        [v10b8s7 (make <sxmml-rhythm-volume> :value 10 :bass 8 :snare 7)]
        [s7 (make <sxmml-rhythm-volume> :snare 7)]
        [loop-cmd (make <sxmml-mml-loop>)]
        [rs (make <sxmml-mml-repeat-start>)]
        [re2 (make <sxmml-mml-repeat-end> :value 2)])
    (test* "直線: 未対応全体相対リズム音量は対象スロットのみ破棄し関係ない楽器状態は保つ"
           '((<sxmml-rhythm-volume> (value . 10) (bass . 8) (snare . 7))
             (<sxmml-rhythm-volume-change> (value . 2) (bass . 1))
             (<sxmml-rhythm-volume> (value . 10) (bass . 8)))
           (rhythm-summary
            (rhythm-settings
             (sxmml-ir-remove-redundant-settings (list v10b8s7 emit clobber emit v10b8 s7 emit)))))
    (test* "Lループ: ループ内の未対応全体相対リズム音量で L 直後の V/vb を誤削除しない"
           '((<sxmml-rhythm-volume> (value . 10) (bass . 8))
             (<sxmml-rhythm-volume> (value . 10) (bass . 8))
             (<sxmml-rhythm-volume-change> (value . 2) (bass . 1)))
           (rhythm-summary
            (rhythm-settings
             (sxmml-ir-remove-redundant-settings (list v10b8 loop-cmd v10b8 emit clobber emit)))))
    (test* "反復: 反復内の未対応全体相対リズム音量で反復内・反復後の V/vb を誤削除しない"
           '((<sxmml-rhythm-volume> (value . 10) (bass . 8))
             (<sxmml-rhythm-volume> (value . 10) (bass . 8))
             (<sxmml-rhythm-volume-change> (value . 2) (bass . 1))
             (<sxmml-rhythm-volume> (value . 10) (bass . 8)))
           (rhythm-summary
            (rhythm-settings
             (sxmml-ir-remove-redundant-settings (list v10b8 rs v10b8 emit clobber emit re2 v10b8 emit)))))
    (test* "反復: 未対応全体相対リズム音量の後に楽器別相対音量が続いても未知状態を維持し他楽器は追跡する"
           '((<sxmml-rhythm-volume> (value . 10) (bass . 8) (snare . 7))
             (<sxmml-rhythm-volume-change> (value . 2) (bass . 1))
             (<sxmml-rhythm-volume-change> (bass . 1))
             (<sxmml-rhythm-volume> (value . 10) (bass . 8)))
           (rhythm-summary
            (rhythm-settings
             (sxmml-ir-remove-redundant-settings
              (list v10b8s7 rs clobber emit b+1 emit re2 v10b8 s7 emit))))))

  ;; 8. 非破壊性・派生クラス追加スロットと未束縛保持・空オブジェクト保持・:target? 1 回評価
  (let* ([emit (make <sxmml-rhythm-emit> :value #t :bass #t :snare #t :ticks 12)]
         [first (make <sxmml-rhythm-volume> :bass 8 :snare 9)]
         [derived (make <test-rhythm-volume-extra> :bass 8 :snare 7 :marker 'M1)]
         [res (sxmml-ir-remove-redundant-settings (list first emit derived emit))]
         [pruned (caddr res)])
    (test* "部分削減は元オブジェクトを変更せず派生クラスと追加・未束縛スロットを保つ"
           (list 8 7 <test-rhythm-volume-extra> #f 7 'M1 #f)
           (list (slot-ref derived 'bass) (slot-ref derived 'snare)
                 (class-of pruned) (slot-ref pruned 'bass) (slot-ref pruned 'snare)
                 (slot-ref pruned 'marker) (slot-bound? pruned 'extra))))
  (let* ([emit (make <sxmml-rhythm-emit> :value #t :bass #t :ticks 12)]
         [empty (make <sxmml-rhythm-volume>)]
         [res (sxmml-ir-remove-redundant-settings (list empty emit))])
    (test* "Pass 2 単体呼び出しでは全スロット #f の空リズム設定をそのまま保持する"
           #t (eq? empty (car res))))
  (let* ([emit (make <sxmml-rhythm-emit> :value #t :bass #t :snare #t :ticks 12)]
         [v1 (make <sxmml-rhythm-volume> :bass 8 :snare 9)]
         [v2 (make <sxmml-rhythm-volume> :bass 8 :snare 7)]
         [v3 (make <sxmml-rhythm-volume> :bass 8 :snare 7)]
         [counts (list (cons v1 0) (cons v2 0) (cons v3 0))]
         [other-calls 0]
         [pred (^[obj]
                 (cond [(assq obj counts) => (^p (inc! (cdr p)))]
                       [else (inc! other-calls)])
                 (not (eq? obj v2)))]
         [res (sxmml-ir-remove-redundant-settings (list v1 emit v2 emit v3 emit) :target? pred)])
    ;; v2 は target? 偽のため部分削減されず保持、状態は bass=8,snare=7 へ更新され v3 は削除される
    ;; また target? は v1・v2・v3 それぞれについて最大 1 回（実装上は各 1 回）しか呼ばれない
    (test* "Pass 2 :target? は 1 オブジェクトにつき最大 1 回評価し偽のオブジェクトは状態のみ追跡して保持する"
           (list '(1 1 1) 0
                 '((<sxmml-rhythm-volume> (bass . 8) (snare . 9))
                   (<sxmml-rhythm-volume> (bass . 8) (snare . 7))))
           (list (map cdr counts) other-calls (rhythm-summary (rhythm-settings res)))))

  ;; 9. Pass 3 (-O 3 / -O 9) の C 拡張比較との結合およびセル共有展開時の非破壊性
  (let* ([ir (rhythm-ir "vb8 vs9 @bs8 v{bs}8 @bs8 vs9 @bs8 vs8 @bs8 vs9 @bs8 vs8 @bs8")]
         [o2 (sxmml-ir-optimize ir)]
         [o3 (sxmml-ir-optimize-with-repeats ir)]
         [same? (make-sxmml-native-ir-comparison)]
         [pruned (second (rhythm-settings o2))])
    (test* "部分削減されたオブジェクトは通常生成インスタンスとC比較で等価かつO3で圧縮される"
           '(#t #t)
           (list (same? pruned (make <sxmml-rhythm-volume> :snare 8))
                 (< (length o3) (length o2)))))
  ;; セル共有された同一インスタンスに対する部分削減・全削除と O9 展開の非破壊性
  (let* ([emit (make <sxmml-rhythm-emit> :value #t :bass #t :snare #t :ticks 12)]
         [shared (make <sxmml-rhythm-volume> :bass 8 :snare 9)]
         [res (sxmml-ir-remove-redundant-settings
               (list (make <sxmml-rhythm-volume> :bass 8) emit shared emit shared emit))])
    (test* "同一インスタンスを共有する列で1回目を部分削減・2回目を削除しても元を変更しない"
           (list 8 9
                 '((<sxmml-rhythm-volume> (bass . 8))
                   (<sxmml-rhythm-volume> (snare . 9))))
           (list (slot-ref shared 'bass) (slot-ref shared 'snare)
                 (rhythm-summary (rhythm-settings res)))))
  (let* ([ir (rhythm-ir "vb8 [V10 @b8 v{bs}8 @bs8]2")]
         [before (rhythm-summary ir)]
         [o9 (sxmml-ir-optimize-full-repeat ir)])
    ;; 候補 1 は 9 要素、候補 2（展開→基本整理→圧縮）は先頭 vb8+V10 の Pass 1 統合と
    ;; 1 回目 v{bs}8 の部分削減・2 回目 V10/v{bs}8 の全削除により 6 要素を採用
    (test* "O9のセル共有展開列でも部分削減と全削除が非破壊で正しく機能する"
           (list before 6
                 '((<sxmml-rhythm-volume> (value . 10) (bass . 8))
                   (<sxmml-rhythm-volume> (snare . 8))))
           (list (rhythm-summary ir) (length o9) (rhythm-summary (rhythm-settings o9))))))

;; R-03: PMD の最適化水準別（0〜4, 9）の平坦化 IR 要素数削減
(let ()
  (define (counts phrase)
    (parameterize ([sxmml-environment (make <sxmml-environment>)])
      (define-track G)
      (mml G phrase)
      (let1 ir (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data))
        (map (^[lv] (length (sxmml-pmd-ir-optimize ir lv))) '(0 1 2 3 4 9)))))
  (dolist [case '(("v8v8c8r8r8"       (5 4 3 3 3 3))
                  ("r8r8r8r8r8r8r8r8" (8 8 1 1 1 1))
                  ("c8d8c8d8c8d8c8d8" (8 8 8 4 4 4))
                  ("[c8c8c8c8c8c8]2"  (8 8 8 5 3 3))
                  ("[c8c8c8c8]2"      (6 6 6 6 3 3))
                  ("[v8c8]2"          (4 4 4 4 4 3)))]
    (test* #"R-03 PMD水準別要素数削減: ~(car case)"
           (cadr case) (counts (car case)))))

;; Q-01: 全公開最適化手続き（8種）× 代表ケース・固定シードランダム IR の意味保持検査
(let ()
  (define public-optimizers
    (list (cons "optimize-local" sxmml-ir-optimize-local)
          (cons "remove-redundant-settings" sxmml-ir-remove-redundant-settings)
          (cons "merge-rests" sxmml-ir-merge-rests)
          (cons "compress-repeats" sxmml-ir-compress-repeats)
          (cons "optimize(-O2)" sxmml-ir-optimize)
          (cons "optimize-with-repeats(-O3)" sxmml-ir-optimize-with-repeats)
          (cons "optimize-with-repeat-expansion(-O4)" sxmml-ir-optimize-with-repeat-expansion)
          (cons "optimize-full-repeat(-O9)" sxmml-ir-optimize-full-repeat)))

  (define (note p t) (make <sxmml-mml-note> :value p :ticks t))
  (define (rest t) (make <sxmml-mml-rest> :value #f :ticks t))
  (define (porta a b t) (make <sxmml-mml-portamento> :value (cons a b) :ticks t))
  (define (tie) (make <sxmml-mml-tie>))
  (define (vol v) (make <sxmml-mml-volume> :value v))
  (define (vchg d) (make <sxmml-mml-volume-change> :value d))
  (define (tr v) (make <sxmml-mml-transpose> :value v))
  (define (tchg d) (make <sxmml-mml-transpose-change> :value d))
  (define (gt v) (make <sxmml-mml-gate-time> :value v))
  (define (det v) (make <sxmml-mml-detune> :value v))
  (define (voi v) (make <sxmml-mml-voice> :value v))
  (define (pan v) (make <sxmml-mml-pan> :value v))
  (define (lfo v ch) (make <sxmml-mml-lfo> :value v :channel ch))
  (define (lfosw v ch) (make <sxmml-mml-lfo-switch> :value v :channel ch))
  (define (env v) (make <sxmml-mml-envelope> :value v))
  (define (outsw v) (make <sxmml-mml-output-switch> :value v))
  (define (tempo v) (make <sxmml-mml-tempo> :value v))
  (define (tabs v) (make <sxmml-mml-tempo-absolute> :value v))
  (define (noise v) (make <sxmml-mml-noise-frequency> :value v))
  (define (hwlfo v) (make <sxmml-mml-hardware-lfo> :value v))
  (define (rstart) (make <sxmml-mml-repeat-start>))
  (define (rbreak) (make <sxmml-mml-repeat-break>))
  (define (rend n) (make <sxmml-mml-repeat-end> :value n))
  (define (lp) (make <sxmml-mml-loop>))

  ;; 1. 代表ケース（全 29 具象 IR・制御構造 × 全 8 公開最適化手続き）
  (define representative-cases
    (list
     (cons "通常設定・相対変更・休符結合"
           (^[] (list (vol 80) (vchg 10) (vchg -5) (tr 1) (tchg 2) (voi 'V1) (pan 3)
                      (det -2) (gt 6) (env 'E1) (outsw 2)
                      (note 48 12) (rest 12) (rest 12)
                      (vol 85) (tr 3) (voi 'V1) (pan 3) (det -2) (gt 6) (env 'E1) (outsw 2)
                      (note 50 12) (tchg -1) (note 52 12) (tr 2) (note 53 12))))
     (cons "複数チャンネルLFOとスイッチ"
           (^[] (list (lfo 'L1 'A) (lfo 'L2 'B) (lfo 'L3 #f)
                      (lfosw #t 'A) (lfosw #f 'B) (lfosw #t #f)
                      (note 48 12) (lfo 'L1 'A) (lfosw #t 'A) (note 50 12)
                      (lfo 'L1 'A) (lfosw #t 'A) (note 48 12) (note 50 12)
                      (note 48 12) (note 50 12) (lfosw #f 'A) (note 52 12))))
     (cons "共有設定の同一時刻上書きと時間跨ぎ保持"
           (^[] (list (tempo 120) (tabs 180) (tempo 140) (noise 8) (noise 12) (hwlfo 'H1) (hwlfo 'H2)
                      (note 48 12) (tempo 140) (noise 12) (hwlfo 'H2) (rest 12) (rest 12)
                      (tabs 200) (note 50 12) (tabs 200) (note 52 12))))
     (cons "ポルタメント・タイと反復圧縮"
           (^[] (list (porta 48 52 12) (tie) (note 52 12)
                      (porta 48 52 12) (tie) (note 52 12)
                      (porta 48 52 12) (tie) (note 52 12)
                      (note 55 12) (tie) (note 55 12))))
     (cons "入れ子反復と途中脱出・回数1・展開先行比較"
           (^[] (list (vol 90) (tr 0)
                      (rstart) (vol 90) (vchg 2)
                        (rstart) (note 48 12) (rbreak) (note 50 12) (rend 3)
                      (rbreak) (tchg 1) (note 52 12) (rend 2)
                      (rstart) (note 55 12) (rbreak) (note 57 12) (rend 1)
                      (vol 94) (note 60 12))))
     (cons "L跨ぎの状態追跡と反復圧縮"
           (^[] (list (vol 100) (voi 'V0) (tempo 128) (note 48 12)
                      (lp) (vol 100) (voi 'V0) (note 50 12) (note 50 12) (note 50 12)
                      (vchg -4) (note 52 12) (vol 100) (rest 12) (rest 12))))
     (cons "Lの末尾空ループ"
           (^[] (list (vol 80) (note 48 12) (note 48 12) (note 48 12) (note 48 12) (lp))))
     (cons "リズム一式（発音・ダンプ・音量・パン・反復・L）"
           (^[] (list (make <sxmml-rhythm-volume> :value 48 :bass 20 :snare 18)
                      (make <sxmml-rhythm-volume-change> :bass 2 :hihat -1)
                      (make <sxmml-rhythm-pan> :bass 3 :snare 1 :hihat 2)
                      (make <sxmml-rhythm-emit> :value #t :bass #t :hihat #t :ticks 12)
                      (lp)
                      (rstart)
                        (make <sxmml-rhythm-volume> :bass 22 :snare 18)
                        (make <sxmml-rhythm-pan> :bass 3)
                        (make <sxmml-rhythm-emit> :value #t :bass #t :ticks 12)
                        (make <sxmml-rhythm-dump> :bass #t)
                        (rest 12) (rest 12)
                      (rbreak)
                        (make <sxmml-rhythm-volume-change> :snare 1)
                        (make <sxmml-rhythm-emit> :value #t :snare #t :ticks 12)
                      (rend 2)
                      (make <sxmml-rhythm-volume> :snare 18)
                      (make <sxmml-rhythm-emit> :value #t :cymbal #t :ticks 12))))
     (cons "未知初期状態のまま反復とLを跨ぐ相対変更と絶対設定"
           (^[] (list (vchg 2) (tchg 1)
                      (rstart) (vchg 1) (note 48 12) (rbreak) (tchg -1) (note 50 12) (rend 2)
                      (lp) (vchg -1) (note 52 12) (vchg 1) (note 52 12)
                      (vol 90) (tr 0) (note 55 12) (vol 90) (tr 0) (note 55 12))))))

  (for-each
   (^[case]
     (let ([cname (car case)] [builder (cdr case)])
       (for-each
        (^[opt]
          (let* ([oname (car opt)] [proc (cdr opt)]
                 [before (builder)]
                 [after (proc (builder))])
            (test* #"Q-01 代表ケース[~|cname| / ~|oname|]"
                   '(match #f)
                   (call-with-values (^[] (compare-ir-meaning before after)) list))))
        public-optimizers)))
   representative-cases)

  ;; 1b. 実運用オプション経路（target?・expand-small・max-depth・バッチ並列圧縮）
  (let ()
    (define non-lfo? (^[o] (not (is-a? o <sxmml-mml-lfo-command>))))
    (define non-voice? (^[o] (not (is-a? o <sxmml-mml-voice>))))
    (define (filter-case)
      (list (voi 'V0) (lfo 'L1 'A) (lfosw #t 'A) (vol 80) (vchg 5)
            (note 48 12) (voi 'V0) (lfo 'L1 'A) (lfosw #t 'A) (vol 85)
            (note 50 12) (rest 12) (rest 12)
            (note 48 12) (note 50 12) (note 48 12) (note 50 12)))
    (define (depth-case)
      ;; 既存 2 段入れ子＋さらに圧縮可能な繰り返しを含み、max-depth=1/2 で深さ超過フォールバックを踏む
      (list (rstart)
              (rstart) (note 48 12) (note 48 12) (note 48 12) (note 48 12) (rend 2)
              (note 50 12) (note 50 12) (note 50 12) (note 50 12)
            (rend 2)
            (note 52 12) (note 53 12) (note 52 12) (note 53 12)
            (note 52 12) (note 53 12) (note 52 12) (note 53 12)))
    (for-each
     (^[spec]
       (let* ([label (car spec)] [builder (cadr spec)] [proc (caddr spec)]
              [before (builder)] [after (proc (builder))])
         (test* #"Q-01 オプション経路[~|label|]"
                '(match #f)
                (call-with-values (^[] (compare-ir-meaning before after)) list))))
     (list
      (list "optimize-local :target? non-lfo" filter-case
            (cut sxmml-ir-optimize-local <> :target? non-lfo?))
      (list "remove-redundant-settings :target? non-voice" filter-case
            (cut sxmml-ir-remove-redundant-settings <> :target? non-voice?))
      (list "optimize :local-target?/:state-target?" filter-case
            (cut sxmml-ir-optimize <> :local-target? non-lfo? :state-target? non-voice?))
      (list "optimize-with-repeats :local-target?/:state-target? :max-depth 1" filter-case
            (cut sxmml-ir-optimize-with-repeats <> :max-depth 1
                 :local-target? non-lfo? :state-target? non-voice?))
      (list "optimize-with-repeat-expansion :local-target?/:state-target? :max-depth 2" depth-case
            (cut sxmml-ir-optimize-with-repeat-expansion <> :max-depth 2
                 :local-target? non-lfo? :state-target? non-voice?))
      (list "optimize-full-repeat max-depth=1 + target filters" depth-case
            (^[ir] (sxmml-ir-optimize-full-repeat ir #f 1 non-lfo? non-voice?)))
      (list "compress-repeats :expand-small #t" depth-case
            (cut sxmml-ir-compress-repeats <> :expand-small #t))
      (list "compress-repeats :expand-small #t :max-depth 1" depth-case
            (cut sxmml-ir-compress-repeats <> :expand-small #t :max-depth 1))))
    ;; バッチ並列圧縮（空列混在・:jobs 2・:expand-small #t・:max-depth 2）
    (let* ([inputs (list (filter-case) '() (depth-case))]
           [outputs (sxmml-ir-compress-repeats-batch
                     (list (filter-case) '() (depth-case))
                     :jobs 2 :expand-small #t :max-depth 2)])
      (test* "Q-01 オプション経路[compress-repeats-batch :jobs 2]"
             '((match #f) (match #f) (match #f))
             (map (^[b a] (call-with-values (^[] (compare-ir-meaning b a)) list))
                  inputs outputs))))

  ;; 2. 固定シードのランダム IR 検査（通常 25 本 + L 付き 20 本 + リズム 15 本 = 計 60 本 × 8 手続き）
  (let* ([src (make-random-source)]
         [_ (random-source-pseudo-randomize! src 20261218 8)]
         [rand-int (random-source-make-integers src)])
    (define (pick vec) (vector-ref vec (rand-int (vector-length vec))))
    (define pitches '#(48 50 52 53 55 57))
    (define durations '#(6 12 24))
    (define channels '#(A B #f))
    (define lfo-ids '#(L1 L2))
    (define voices '#(V0 V1))
    (define envs '#(E0 E1))
    (define hw-ids '#(H0 H1))
    (define rhythm-slots '#(bass snare tom cymbal hihat rimshot))

    (define (random-melody-atom)
      (case (rand-int 18)
        [(0 1 2 3) (note (pick pitches) (pick durations))]
        [(4 5)     (rest (pick durations))]
        [(6)       (porta (pick pitches) (pick pitches) (pick durations))]
        [(7)       (vol (+ 70 (* 5 (rand-int 5))))]
        [(8)       (vchg (- (rand-int 5) 2))]
        [(9)       (tr (- (rand-int 5) 2))]
        [(10)      (tchg (- (rand-int 3) 1))]
        [(11)      (voi (pick voices))]
        [(12)      (pan (+ 1 (rand-int 3)))]
        [(13)      (case (rand-int 4)
                     [(0) (gt (+ 1 (rand-int 8)))]
                     [(1) (det (- (rand-int 5) 2))]
                     [(2) (env (pick envs))]
                     [else (outsw (+ 1 (rand-int 3)))])]
        [(14)      (lfo (pick lfo-ids) (pick channels))]
        [(15)      (lfosw (zero? (rand-int 2)) (pick channels))]
        [(16)      (case (rand-int 4)
                     [(0) (tempo (+ 100 (* 10 (rand-int 5))))]
                     [(1) (tabs (+ 180 (* 5 (rand-int 5))))]
                     [(2) (noise (rand-int 16))]
                     [else (hwlfo (pick hw-ids))])]
        [else      (note (pick pitches) (pick durations))]))

    (define (random-rhythm-initargs make-val)
      (let* ([k (+ 1 (rand-int 3))]
             [chosen (let loop ([i 0] [acc '()])
                       (if (= i k) acc
                           (let1 s (pick rhythm-slots)
                             (if (memq s acc) (loop (+ i 1) acc) (loop (+ i 1) (cons s acc))))))])
        (fold (^[s acc] (cons* (make-keyword s) (make-val) acc)) '() chosen)))

    (define (random-rhythm-atom)
      (case (rand-int 10)
        [(0 1 2)
         (apply make <sxmml-rhythm-emit> :value #t :ticks (pick durations)
                (random-rhythm-initargs (^[] #t)))]
        [(3 4) (rest (pick durations))]
        [(5) (apply make <sxmml-rhythm-dump> (random-rhythm-initargs (^[] #t)))]
        [(6 7)
         (let1 args (random-rhythm-initargs (^[] (+ 10 (* 2 (rand-int 6)))))
           (if (zero? (rand-int 3))
             (apply make <sxmml-rhythm-volume> :value (+ 40 (* 4 (rand-int 4))) args)
             (apply make <sxmml-rhythm-volume> args)))]
        [(8)
         (apply make <sxmml-rhythm-volume-change>
                (random-rhythm-initargs (^[] (- (rand-int 5) 2))))]
        [else
         (apply make <sxmml-rhythm-pan>
                (random-rhythm-initargs (^[] (+ 1 (rand-int 3)))))]))

    (define (random-seq atom-gen melody? len depth)
      (let loop ([n len] [acc '()])
        (if (<= n 0)
          (reverse! acc)
          (let1 kind (rand-int 10)
            (cond
             ;; 既存反復ブロック（入れ子・途中脱出あり）
             [(and (> depth 0) (>= n 4) (< kind 2))
              (let* ([count (+ 1 (rand-int 3))]
                     [front-len (+ 1 (rand-int 4))]
                     [front (random-seq atom-gen melody? front-len (- depth 1))]
                     [has-break? (zero? (rand-int 2))]
                     [back (if has-break?
                             (random-seq atom-gen melody? (+ 1 (rand-int 3)) (- depth 1))
                             '())]
                     [block (append (list (rstart)) front
                                    (if has-break? (cons (rbreak) back) '())
                                    (list (rend count)))])
                (loop (- n 4) (append (reverse block) acc)))]
             ;; 反復圧縮を誘発する短いモチーフの連続繰り返し（一部は途中脱出形 A B A B A）
             [(and (>= n 6) (= kind 2))
              (let* ([motif-len (+ 2 (rand-int 3))]
                     [motif (random-seq atom-gen melody? motif-len 0)]
                     [reps (+ 3 (rand-int 3))]
                     [repeated (append-map (^_ (clone-ir motif)) (iota reps))]
                     [chunk (if (zero? (rand-int 2))
                              (append repeated (take (clone-ir motif) 1))
                              repeated)])
                (loop (- n 6) (append (reverse chunk) acc)))]
             ;; 休符結合を誘発する連続休符
             [(and (>= n 2) (= kind 3))
              (loop (- n 2) (cons (rest (pick durations)) (cons (rest (pick durations)) acc)))]
             ;; 単一命令（通常音符・ポルタメント直後は一定確率でタイを付加）
             [else
              (let1 obj (atom-gen)
                (if (and melody?
                         (or (is-a? obj <sxmml-mml-note>) (is-a? obj <sxmml-mml-portamento>))
                         (zero? (rand-int 5)))
                  (loop (- n 1) (cons (tie) (cons obj acc)))
                  (loop (- n 1) (cons obj acc))))])))))

    (define (clone-ir ir)
      (map (^[obj]
             (rlet1 copy (allocate-instance (class-of obj) '())
               (for-each (^[def]
                           (let1 s (slot-definition-name def)
                             (when (and (eq? (slot-definition-allocation def) :instance)
                                        (slot-bound? obj s))
                               (slot-set! copy s (slot-ref obj s)))))
                         (class-slots (class-of obj)))))
           ir))

    (define transformed-counts (make-hash-table string-comparator))

    (define (verify-batch label count gen)
      (let1 failures
          (let loop ([i 1] [acc '()])
            (if (> i count)
              (reverse acc)
              (let1 base (gen)
                (let inner ([opts public-optimizers] [acc acc])
                  (if (null? opts)
                    (loop (+ i 1) acc)
                    (let* ([oname (caar opts)] [proc (cdar opts)]
                           [before (clone-ir base)]
                           [after (proc (clone-ir base))])
                      (when (not (= (length before) (length after)))
                        (hash-table-update! transformed-counts oname (cut + 1 <>) 0))
                      (receive (status detail) (compare-ir-meaning before after)
                        (inner (cdr opts)
                               (if (eq? status 'match)
                                 acc
                                 (cons (list label i oname status detail) acc))))))))))
        (test* #"Q-01 固定シードランダムIR検査: ~|label| (~|count|本×8手続き)"
               '() failures)))

    (verify-batch "通常トラック" 25
                  (^[] (random-seq random-melody-atom #t (+ 12 (rand-int 18)) 2)))
    (verify-batch "L付き通常トラック" 20
                  (^[] (append (random-seq random-melody-atom #t (rand-int 10) 1)
                               (list (lp))
                               (random-seq random-melody-atom #t (rand-int 14) 2))))
    (verify-batch "リズムトラック" 15
                  (^[] (if (zero? (rand-int 2))
                         (append (random-seq random-rhythm-atom #f (rand-int 8) 1)
                                 (list (lp))
                                 (random-seq random-rhythm-atom #f (+ 4 (rand-int 12)) 2))
                         (random-seq random-rhythm-atom #f (+ 10 (rand-int 16)) 2))))
    (test* "Q-01 固定シードランダムIR検査で全8手続きの変形が十分に発動する"
           (make-list (length public-optimizers) #t)
           (map (^[opt] (>= (hash-table-get transformed-counts (car opt) 0) 10))
                public-optimizers))))

(test-end :exit-on-failure #t)
