(use gauche.test)
(use sxmml)
(use srfi.1)
(use test.ir-meaning)
(use util.match)
(test-start "sxmml.backend.fmp7")
(use sxmml.backend.fmp7)
(test-module 'sxmml.backend.fmp7)

(define (prepared-tracks setup)
  (parameterize ([sxmml-environment (make <sxmml-environment>)])
    (setup)
    (sxmml-fmp7-tracks-prepare
     (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0))))

(test* "明示パートを予約して名前順に空きを割り当てる" '(("A0" fixed) ("A1" lead) ("A2" pad))
       (map (^[entry] (list (cadr entry) (slot-ref (car entry) 'name)))
            (prepared-tracks
             (^[] (define-track pad :sound-source 'pcm)
                  (define-track lead :sound-source 'opm)
                  (define-track fixed :part 'A :sound-source 'ssg)))))
(test* "AとA0の衝突" (test-error <sxmml-value-error>)
       (prepared-tracks (^[] (define-track x :part 'A :sound-source 'ssg)
                             (define-track y :part 'A0 :sound-source 'ssg))))
(test* "音源未指定を拒否する" (test-error <sxmml-value-error>)
       (prepared-tracks (^[] (define-track lead))))
(define (many-tracks counts)
  (prepared-tracks
   (^[] (for-each (^[kind count]
                    (dotimes [i count]
                      (sxmml-track-set! (string->symbol #"~|kind|~i") :sound-source kind)))
                  '(ssg pcm opm) counts))))
(test* "同じ音源の33トラックを拒否する" (test-error <sxmml-value-error>) (many-tracks '(33 0 0)))
(test* "合計65トラックを拒否する" (test-error <sxmml-value-error>) (many-tracks '(32 32 1)))
(test* "64個の空トラックは未指定partを保つ" '(64 #t)
       (let1 tracks (many-tracks '(32 32 0))
         (list (length tracks) (every (^[t] (not (slot-ref (car t) 'part))) tracks))))

(let* ([cd (map (^[pitch] (make <sxmml-mml-note> :ticks 12 :value pitch)) '(48 50))]
       [start (make <sxmml-mml-repeat-start>)] [end (make <sxmml-mml-repeat-end> :value 3)]
       [flat (apply append (make-list 4 cd))]
       [block (append (list start) cd (list end) cd)])
  (let1 compressed (sxmml-fmp7-ir-optimize flat 3)
    (test* "O3は同じ発音を短い反復へ変換する" '(#t match)
           (list (< (length compressed) (length flat)) (compare-ir-meaning flat compressed))))
  (let ([o3 (sxmml-fmp7-ir-optimize block 3)] [o4 (sxmml-fmp7-ir-optimize block 4)])
    (test* "O4は既存の反復を展開して再圧縮する" '(#t match match)
           (list (< (length o4) (length o3)) (compare-ir-meaning block o3) (compare-ir-meaning block o4))))
  (test* "開始のない反復" (test-error <sxmml-value-error>) (sxmml-fmp7-ir-optimize (list end) 3))
  (test* "回数0の反復" (test-error <sxmml-value-error>)
         (sxmml-fmp7-ir-optimize (list start (make <sxmml-mml-repeat-end> :value 0)) 3))
  (test* "33段の既存反復を受理する" #t
         (pair? (sxmml-fmp7-ir-optimize (append (make-list 33 start) cd (make-list 33 end)) 3))))

(define (compile-ir phrase)
  (parameterize ([sxmml-environment (make <sxmml-environment>)])
    (define-track lead)
    (mml lead phrase)
    (let1 out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)
      (slot-ref (hash-table-get (slot-ref out 'track) 'lead) 'ir))))

(define (ir-summary ir)
  (map (^[obj] (cons (class-of obj) (slot-ref obj 'value))) ir))

(let* ([ir (compile-ir "v80 v*10 v*-5 p64 p128 D10 D20 q2 q4 K1 K*2 t120 T130 c8")]
       [o1 (sxmml-fmp7-ir-optimize ir 1)])
  (test* "O1は連続する非LFO設定を局所整理する"
         (list (cons <sxmml-mml-volume> 85)
               (cons <sxmml-mml-pan> 128)
               (cons <sxmml-mml-detune> 20)
               (cons <sxmml-mml-gate-time> 4)
               (cons <sxmml-mml-transpose> 3)
               (cons <sxmml-mml-tempo-absolute> 130)
               (cons <sxmml-mml-note> 48))
         (ir-summary o1)))

(let* ([lfo-ir (compile-ir "M0 Mf M1 Mt c8")]
       [lfo-o1 (sxmml-fmp7-ir-optimize lfo-ir 1)]
       [sep-ir (compile-ir "M0 c8 Mf d8 M1 e8 Mt f8")]
       [sep-o1 (sxmml-fmp7-ir-optimize sep-ir 1)])
  (test* "O1はLFO設定とスイッチの順序・個数を保つ"
         (list (list <sxmml-fmp7-lfo-set> <sxmml-fmp7-lfo-set> <sxmml-mml-note>)
               (list <sxmml-fmp7-lfo-set> <sxmml-mml-note> <sxmml-mml-lfo-switch> <sxmml-mml-note>
                     <sxmml-fmp7-lfo-set> <sxmml-mml-note> <sxmml-mml-lfo-switch> <sxmml-mml-note>))
         (list (map class-of lfo-o1) (map class-of sep-o1))))

(let* ([barrier-ir (compile-ir "v80 M0 v*10 c8")]
       [barrier-o1 (sxmml-fmp7-ir-optimize barrier-ir 1)]
       [after-ir (compile-ir "M0 v80 v*10 c8")]
       [after-o1 (sxmml-fmp7-ir-optimize after-ir 1)])
  (test* "O1はLFOを跨ぐ設定合成を行わずLFO後の連続設定は合成する"
         (list (list (cons <sxmml-mml-volume> 80)
                     (cons <sxmml-fmp7-lfo-set> '|0|)
                     (cons <sxmml-mml-volume-change> 10)
                     (cons <sxmml-mml-note> 48))
               (list (cons <sxmml-fmp7-lfo-set> '|0|)
                     (cons <sxmml-mml-volume> 90)
                     (cons <sxmml-mml-note> 48)))
         (list (ir-summary barrier-o1) (ir-summary after-o1))))

(let* ([ir (compile-ir "v80 @0 p128 D4 q3 c8 v80 @0 p128 D4 q3 d8 r8 r8")]
       [o2 (sxmml-fmp7-ir-optimize ir 2)])
  (test* "O2は非LFOの冗長再指定除去と休符結合を行う"
         (list (list (cons <sxmml-mml-volume> 80)
                     (cons <sxmml-mml-voice> '|0|)
                     (cons <sxmml-mml-pan> 128)
                     (cons <sxmml-mml-detune> 4)
                     (cons <sxmml-mml-gate-time> 3)
                     (cons <sxmml-mml-note> 48)
                     (cons <sxmml-mml-note> 50)
                     (cons <sxmml-mml-rest> #f))
               24)
         (list (ir-summary o2) (slot-ref (last o2) 'ticks))))

(let* ([ir (compile-ir "K2 P1 c8 K2 P1 d8 K*1 e8 K3 P1 f8 K2 P3 g8")]
       [o2 (sxmml-fmp7-ir-optimize ir 2)])
  (test* "O2は移調と出力選択の冗長再指定を除去し必要な再指定を保持する"
         (list (cons <sxmml-mml-transpose> 2)
               (cons <sxmml-mml-output-switch> 1)
               (cons <sxmml-mml-note> 48)
               (cons <sxmml-mml-note> 50)
               (cons <sxmml-mml-transpose-change> 1)
               (cons <sxmml-mml-note> 52)
               (cons <sxmml-mml-note> 53)
               (cons <sxmml-mml-transpose> 2)
               (cons <sxmml-mml-output-switch> 3)
               (cons <sxmml-mml-note> 55))
         (ir-summary o2)))

(let* ([lfo-ir (compile-ir "M0 c8 M0 d8 Mf e8 Mf f8")]
       [lfo-o2 (sxmml-fmp7-ir-optimize lfo-ir 2)])
  (test* "O2はLFO設定とスイッチを冗長除去しない"
         (length lfo-ir)
         (length lfo-o2)))

(let* ([vol-ir (compile-ir "v80 v*10 c8 v90 d8 r8 r8")]
       [vol-o2 (sxmml-fmp7-ir-optimize vol-ir 2)])
  (test* "O2の音量整理・冗長除去・休符結合が意味を保つ" '(4 match)
         (list (length vol-o2) (compare-ir-meaning vol-ir vol-o2))))

(let* ([ir (compile-ir "[v80 @0 p128 c8]2")]
       [o4 (sxmml-fmp7-ir-optimize ir 4)]
       [o9 (sxmml-fmp7-ir-optimize ir 9 'lead)])
  ;; O4 は基本整理→小反復展開→圧縮（4要素×2 は制御コスト4のため展開のまま8要素）
  ;; O9 は展開→基本整理→圧縮も比較し、重複設定を除去した5要素を採用する
  (test* "O9は展開後の基本整理も比較してO4より短い列を採用する"
         (list 8 5
               (list (cons <sxmml-mml-volume> 80)
                     (cons <sxmml-mml-voice> '|0|)
                     (cons <sxmml-mml-pan> 128)
                     (cons <sxmml-mml-note> 48)
                     (cons <sxmml-mml-note> 48)))
         (list (length o4) (length o9) (ir-summary o9))))

;; フィルタ無しだと Pass 1 で M0 M1 が畳まれ、Pass 2 で重複 M0 / Mf が除去される列で
;; O3 / O4 / O9 のすべてで LFO 6 命令（先頭 Mf + 反復内 5 命令）が保護されることを確認する
(let* ([ir (compile-ir "Mf [v80 @0 p128 M0 M1 c8 M0 d8 Mf e8 Mf f8]2")])
  (for-each (^[level]
              (let* ([opt (sxmml-fmp7-ir-optimize ir level 'lead)]
                     [lfo-count (count (^[o] (or (is-a? o <sxmml-fmp7-lfo-set>)
                                                 (is-a? o <sxmml-mml-lfo-switch>)))
                                       opt)])
                (test* #"O~level で反復を含むLFO命令がフィルタにより保護される"
                       6 lfo-count)))
            '(3 4 9)))

;; O9 の第 2 候補（展開→基本整理→圧縮）が選ばれるケースで、
;; 重複非 LFO 設定（v80 @0 p128）のみ除去され、展開後の重複 M0（2 個）は保護される
(let* ([ir (compile-ir "[v80 @0 p128 M0 c8 : d8]2")]
       [o9 (sxmml-fmp7-ir-optimize ir 9 'lead)])
  (test* "O9の展開後基本整理でも重複非LFOのみ除去しLFO 2個を保つ"
         '(8 1 1 1 2)
         (list (length o9)
               (count (cut is-a? <> <sxmml-mml-volume>) o9)
               (count (cut is-a? <> <sxmml-mml-voice>) o9)
               (count (cut is-a? <> <sxmml-mml-pan>) o9)
               (count (cut is-a? <> <sxmml-fmp7-lfo-set>) o9))))

(define (lfo-settings phrase :optional (level 0))
  (filter-map (^[obj] (and (is-a? obj <sxmml-fmp7-lfo-set>)
                           (list (slot-ref obj 'channel) (slot-ref obj 'suffix))))
              (sxmml-fmp7-ir-optimize (compile-ir phrase) level)))

(for-each (^[phrase expected]
            (test* phrase expected (lfo-settings phrase 0))
            (test* #"~phrase (O1)" expected (lfo-settings phrase 1))
            (test* #"~phrase (O2)" expected (lfo-settings phrase 2)))
          '("Mf M0 c8 Mt" "Mf[c8 M0Mtd8]2" "M0Mt[c8 d8 M1]2" "M0Mf[c8 Mtd8]2"
            "Mf[M0 c8 Mt d8]2" "Mf L c8 M0Mt d8" "Mf[c8:M0d8Mt]2")
          (list '((A 0)) '((A 1)) '((A 1) (A #f)) '((A 0))
                (test-error <sxmml-value-error>) '((A 1)) '((A 0))))

;; 課題 3: O3/O4/O9 の反復圧縮でも ON/OFF 到達状態別の <sxmml-fmp7-lfo-set> が区別されエラーにならない
(let1 ir (compile-ir "M0 c8 Mf d8 M0 c8 Mf d8 M0 c8 Mf d8")
  (for-each (^[level]
              (let* ([opt (sxmml-fmp7-ir-optimize ir level 'lead)]
                     [sets (filter (cut is-a? <> <sxmml-fmp7-lfo-set>) opt)])
                (test* #"O~level で M0 c8 Mf d8 反復圧縮が ON/OFF 状態を区別して成功する"
                       '(#t (#f 0))
                       (list (boolean (any (cut is-a? <> <sxmml-mml-repeat-start>) opt))
                             (map (cut slot-ref <> 'suffix) sets)))))
            '(3 4 9)))

;; 単独 Mf 保護: <sxmml-fmp7-lfo-set> の暗黙 ON / 吸収済み Mt 後に後続 Mf が誤削除されない
(let* ([ir (compile-ir "Mf c8 M0 Mt d8 Mf e8")]
       [o2 (sxmml-fmp7-ir-optimize ir 2)])
  (test* "O2はLFOセット後の単独Mfを誤削除しない"
         '((A 1) (#f #f))
         (list (let1 s (find (cut is-a? <> <sxmml-fmp7-lfo-set>) o2)
                 (list (slot-ref s 'channel) (slot-ref s 'suffix)))
               (map (cut slot-ref <> 'value)
                    (filter (cut is-a? <> <sxmml-mml-lfo-switch>) o2)))))

;; 案 B: 同一時刻内の先頭スイッチ吸収とホワイトリスト境界
(let1 ir (sxmml-fmp7-ir-prepare (compile-ir "Mf [M0 v8 Mt c8]2"))
  (test* "案B: 同一時刻内の別設定(v8)を跨いで先頭スイッチを吸収し間の設定を保持する"
         '((A 1) 8 1)
         (list (let1 s (find (cut is-a? <> <sxmml-fmp7-lfo-set>) ir)
                 (list (slot-ref s 'channel) (slot-ref s 'suffix)))
               (slot-ref (find (cut is-a? <> <sxmml-mml-volume>) ir) 'value)
               (count (cut is-a? <> <sxmml-mml-lfo-switch>) ir))))

(let1 ir (sxmml-fmp7-ir-prepare (compile-ir "M{0 A} M{1 B} Mt{A} Mt{B} c8"))
  (test* "案B: 別チャンネルのLFO定義を跨いで同一チャンネルのスイッチをそれぞれ吸収する"
         '((|0| A 1) (|1| B 1) 0)
         (append (map (^[s] (list (slot-ref s 'value) (slot-ref s 'channel) (slot-ref s 'suffix)))
                      (filter (cut is-a? <> <sxmml-fmp7-lfo-set>) ir))
                 (list (count (cut is-a? <> <sxmml-mml-lfo-switch>) ir)))))

(let1 ir (sxmml-fmp7-ir-prepare (compile-ir "M0 M1 Mt c8"))
  (test* "案B: 同一チャンネルの別Mで探索を停止し後続M1のみがMtを吸収する"
         '((|0| A #f) (|1| A 1) 0)
         (append (map (^[s] (list (slot-ref s 'value) (slot-ref s 'channel) (slot-ref s 'suffix)))
                      (filter (cut is-a? <> <sxmml-fmp7-lfo-set>) ir))
                 (list (count (cut is-a? <> <sxmml-mml-lfo-switch>) ir)))))

(let1 ir (sxmml-fmp7-ir-prepare (compile-ir "M0 Mf Mt c8"))
  (test* "案B: 同一時刻にスイッチが2個ある場合は先頭1個のみ吸収し2個目を残す"
         '((|0| A 0) (#t))
         (list (let1 s (find (cut is-a? <> <sxmml-fmp7-lfo-set>) ir)
                 (list (slot-ref s 'value) (slot-ref s 'channel) (slot-ref s 'suffix)))
               (map (cut slot-ref <> 'value)
                    (filter (cut is-a? <> <sxmml-mml-lfo-switch>) ir)))))

(let* ([unknown (make <sxmml-mml> :value 'dummy)]
       [raw (list (make <sxmml-mml-lfo> :value '|0| :channel #f)
                  unknown
                  (make <sxmml-mml-lfo-switch> :value #f :channel #f)
                  (make <sxmml-mml-note> :value 48 :ticks 12))]
       [ir (sxmml-fmp7-ir-prepare raw)])
  (test* "案B: <sxmml-mml-setting>でない未知IRを跨いでスイッチを吸収しない"
         '((A #f) (#f))
         (list (let1 s (find (cut is-a? <> <sxmml-fmp7-lfo-set>) ir)
                 (list (slot-ref s 'channel) (slot-ref s 'suffix)))
               (map (cut slot-ref <> 'value)
                    (filter (cut is-a? <> <sxmml-mml-lfo-switch>) ir)))))

(let1 ir (sxmml-fmp7-ir-prepare (compile-ir "[c8 : M0 d8]1"))
  (test* "1回反復の未到達脱出部のMも<sxmml-fmp7-lfo-set>へ変換する"
         '(0 ((A 0)))
         (list (count (cut is-a? <> <sxmml-mml-lfo>) ir)
               (map (^[s] (list (slot-ref s 'channel) (slot-ref s 'suffix)))
                    (filter (cut is-a? <> <sxmml-fmp7-lfo-set>) ir)))))

;; ir-prepare の冪等性とスイッチのみ IR の正規化・不正チャンネル拒否
(let* ([first (sxmml-fmp7-ir-prepare (compile-ir "Mf M0 c8 Mt d8"))]
       [second (sxmml-fmp7-ir-prepare first)])
  (test* "sxmml-fmp7-ir-prepareは2回連続呼び出しでも同じLFOセット・スイッチを保つ"
         (map (^[o] (if (is-a? o <sxmml-fmp7-lfo-set>)
                      (list 'lfo-set (slot-ref o 'value) (slot-ref o 'channel) (slot-ref o 'suffix))
                      (class-of o)))
              first)
         (map (^[o] (if (is-a? o <sxmml-fmp7-lfo-set>)
                      (list 'lfo-set (slot-ref o 'value) (slot-ref o 'channel) (slot-ref o 'suffix))
                      (class-of o)))
              second)))
(let1 ir (sxmml-fmp7-ir-prepare (compile-ir "Mf c8 Mt d8"))
  (test* "スイッチのみのIRでも省略チャンネルがAへ正規化される"
         '((A #f) (A #t))
         (map (^[o] (list (slot-ref o 'channel) (slot-ref o 'value)))
              (filter (cut is-a? <> <sxmml-mml-lfo-switch>) ir))))
(test* "スイッチのみのIRでも不正チャンネルEはエラーになる"
       (test-error <sxmml-value-error>)
       (sxmml-fmp7-ir-prepare (compile-ir "Mf{E} c8")))
(test* "直接IRの複数Lを拒否する"
       (test-error <sxmml-value-error> "invalid FMP7 loop position")
       (sxmml-fmp7-ir-prepare (list (make <sxmml-mml-loop>)
                                    (make <sxmml-mml-note> :value 48 :ticks 12)
                                    (make <sxmml-mml-loop>))))

;; R-03: FMP7 の最適化水準別（0〜4, 9）の平坦化 IR 要素数削減
(dolist [case '(("v8v8c8r8r8"       (5 4 3 3 3 3))
                ("r8r8r8r8r8r8r8r8" (8 8 1 1 1 1))
                ("c8d8c8d8c8d8c8d8" (8 8 8 4 4 4))
                ("[c8c8c8c8c8c8]2"  (8 8 8 5 3 3))
                ("[c8c8c8c8]2"      (6 6 6 6 3 3))
                ("[v8c8]2"          (4 4 4 4 4 3)))]
  (let1 ir (compile-ir (car case))
    (test* #"R-03 FMP7水準別要素数削減: ~(car case)"
           (cadr case)
           (map (^[lv] (length (sxmml-fmp7-ir-optimize ir lv))) '(0 1 2 3 4 9)))))

(test-end :exit-on-failure #t)
