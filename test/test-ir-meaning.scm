;;;
;;; IRの意味比較器の検査
;;;

(use gauche.test)
(use sxmml.classes)
(use test.ir-meaning)

(test-start "test.ir-meaning")
(test-module 'test.ir-meaning)

(define-class <unsupported-note> (<sxmml-mml-note>) ())
(define-class <unsupported-repeat-end> (<sxmml-mml-repeat-end>) ())

(define (objects specs)
  (map (^[spec]
         (case (car spec)
           [(note) (make <sxmml-mml-note> :value (cadr spec) :ticks (caddr spec))]
           [(rest) (make <sxmml-mml-rest> :ticks (cadr spec))]
           [(portamento) (make <sxmml-mml-portamento> :value (cadr spec) :ticks (caddr spec))]
           [(tie) (make <sxmml-mml-tie>)]
           [(volume) (make <sxmml-mml-volume> :value (cadr spec))]
           [(change) (make <sxmml-mml-volume-change> :value (cadr spec))]
           [(transpose) (make <sxmml-mml-transpose> :value (cadr spec))]
           [(transpose-change) (make <sxmml-mml-transpose-change> :value (cadr spec))]
           [(gate-time) (make <sxmml-mml-gate-time> :value (cadr spec))]
           [(detune) (make <sxmml-mml-detune> :value (cadr spec))]
           [(voice) (make <sxmml-mml-voice> :value (cadr spec))]
           [(pan) (make <sxmml-mml-pan> :value (cadr spec))]
           [(lfo) (make <sxmml-mml-lfo> :value (cadr spec) :channel (caddr spec))]
           [(lfo-switch) (make <sxmml-mml-lfo-switch> :value (cadr spec) :channel (caddr spec))]
           [(envelope) (make <sxmml-mml-envelope> :value (cadr spec))]
           [(output-switch) (make <sxmml-mml-output-switch> :value (cadr spec))]
           [(tempo) (make <sxmml-mml-tempo> :value (cadr spec))]
           [(tempo-abs) (make <sxmml-mml-tempo-absolute> :value (cadr spec))]
           [(noise) (make <sxmml-mml-noise-frequency> :value (cadr spec))]
           [(hw-lfo) (make <sxmml-mml-hardware-lfo> :value (cadr spec))]
           [(rhythm-emit) (apply make <sxmml-rhythm-emit> (cdr spec))]
           [(rhythm-dump) (apply make <sxmml-rhythm-dump> (cdr spec))]
           [(rhythm-vol) (apply make <sxmml-rhythm-volume> (cdr spec))]
           [(rhythm-vol-change) (apply make <sxmml-rhythm-volume-change> (cdr spec))]
           [(rhythm-pan) (apply make <sxmml-rhythm-pan> (cdr spec))]
           [(start) (make <sxmml-mml-repeat-start>)]
           [(break) (make <sxmml-mml-repeat-break>)]
           [(end) (make <sxmml-mml-repeat-end> :value (cadr spec))]
           [(loop) (make <sxmml-mml-loop>)]
           [(unsupported) (make <unsupported-note> :value 0 :ticks 12)]
           [(unsupported-end) (make <unsupported-repeat-end> :value (cadr spec))]
           [(unsupported-end-unbound) (allocate-instance <unsupported-repeat-end> '())]
           [else (error "unknown test IR spec:" spec)]))
       specs))

(define (interpret specs :optional (step-limit 100000))
  (call-with-values
    (^[] ((with-module test.ir-meaning %interpret-ir) (objects specs) step-limit))
    list))

(define (compare left right :optional (step-limit 100000))
  (call-with-values
    (^[] (compare-ir-meaning left right :step-limit step-limit))
    list))

;;;
;;; 参照解釈器単体の検査（手計算した期待値との照合）
;;;

(for-each
  (^[case]
    (test* (car case) (caddr case) (interpret (cadr case))))
  '(("空の列の初期状態" ()
     (() 0 () #f #f))
    ("音符・休符と絶対／相対音量"
     ((volume 8) (note 0 12) (change 2) (rest 12) (note 2 12))
     (((note 0 0 12 ((volume . 8)))
       (note 24 2 12 ((volume . 10))))
      36 ((volume . 10)) #f #f))
    ("未知の初期音量への正負の加算と0復帰"
     ((change 2) (change -1) (note 0 12) (change -1) (note 2 12))
     (((note 0 0 12 ((volume . (initial 1))))
       (note 12 2 12 ()))
      24 () #f #f))
    ("脱出を含む反復の実行順"
     ((volume 8) (start) (change 1) (note 0 12) (break) (change 1) (note 2 12) (end 2))
     (((note 0 0 12 ((volume . 9)))
       (note 12 2 12 ((volume . 10)))
       (note 24 0 12 ((volume . 11))))
      36 ((volume . 11)) #f #f))
    ("入れ子の反復と状態の引継ぎ"
     ((start) (change 1) (start) (note 0 12) (end 2) (end 2))
     (((note 0 0 12 ((volume . (initial 1))))
       (note 12 0 12 ((volume . (initial 1))))
       (note 24 0 12 ((volume . (initial 2))))
       (note 36 0 12 ((volume . (initial 2)))))
      48 ((volume . (initial 2))) #f #f))
    ("1回の反復で脱出後を実行しない"
     ((start) (note 0 12) (break) (note 2 12) (end 1))
     (((note 0 0 12 ()))
      12 () #f #f))
    ("ポルタメント・タイ・各トラック固有設定の観測"
     ((voice V1) (pan 3) (detune -4) (gate-time 6) (envelope E1) (output-switch 2)
      (transpose 2) (transpose-change -1)
      (lfo L1 A) (lfo L2 B) (lfo-switch #t A) (lfo-switch #f B)
      (portamento (48 . 52) 12) (tie) (note 52 12))
     (((portamento 0 (48 . 52) 12
                   ((detune . -4) (envelope . E1) (gate-time . 6)
                    (output-switch . 2) (pan . 3) (transpose . 1) (voice . V1)
                    ((lfo . A) . L1) ((lfo . B) . L2)
                    ((lfo-switch . A) . #t) ((lfo-switch . B) . #f)))
       (tie 12)
       (note 12 52 12
             ((detune . -4) (envelope . E1) (gate-time . 6)
              (output-switch . 2) (pan . 3) (transpose . 1) (voice . V1)
              ((lfo . A) . L1) ((lfo . B) . L2)
              ((lfo-switch . A) . #t) ((lfo-switch . B) . #f))))
      24
      ((detune . -4) (envelope . E1) (gate-time . 6)
       (output-switch . 2) (pan . 3) (transpose . 1) (voice . V1)
       ((lfo . A) . L1) ((lfo . B) . L2)
       ((lfo-switch . A) . #t) ((lfo-switch . B) . #f))
      #f #f))
    ("共有設定の同一時刻上書きと時間経過後の再発行"
     ((tempo 120) (noise 10) (tempo-abs 200) (hw-lfo H1) (rest 12) (tempo 120) (rest 12))
     (((shared-setting 0 hardware-lfo H1)
       (shared-setting 0 noise-frequency 10)
       (shared-setting 0 tempo (absolute . 200))
       (shared-setting 12 tempo (bpm . 120)))
      24 () #f #f))
    ("リズム発音・ダンプ・楽器別音量とパンの観測"
     ((rhythm-vol :value 50 :bass 20 :snare 15)
      (rhythm-vol-change :bass 2 :hihat -1)
      (rhythm-pan :bass 3 :snare 1)
      (rhythm-emit :value #t :bass #t :hihat #t :ticks 12)
      (rhythm-dump :bass #t))
     (((rhythm-emit 0 (#t bass hihat) 12
                    (((rhythm-pan . bass) . 3)
                     ((rhythm-pan . snare) . 1)
                     ((rhythm-volume . bass) . 22)
                     ((rhythm-volume . hihat) . (initial -1))
                     ((rhythm-volume . snare) . 15)
                     ((rhythm-volume . value) . 50)))
       (rhythm-dump 12 (bass)))
      12
      (((rhythm-pan . bass) . 3)
       ((rhythm-pan . snare) . 1)
       ((rhythm-volume . bass) . 22)
       ((rhythm-volume . hihat) . (initial -1))
       ((rhythm-volume . snare) . 15)
       ((rhythm-volume . value) . 50))
      #f #f))
    ("Lによる2巡実行と1巡目終了状態の記録"
     ((volume 8) (note 0 12) (loop) (change 1) (note 2 12))
     (((note 0 0 12 ((volume . 8)))
       (note 12 2 12 ((volume . 9)))
       (note 24 2 12 ((volume . 10))))
      36 ((volume . 10)) #f (12 12 ((volume . 9)) 1 1)))
    ("Lの後ろが空でも2巡終了できる"
     ((note 0 12) (loop))
     (((note 0 0 12 ()))
      12 () #f (12 0 () 1 0)))
    ("L直前の共有設定はL境界で1回のみ確定する"
     ((tempo 120) (loop) (note 0 12))
     (((shared-setting 0 tempo (bpm . 120))
       (note 0 0 12 ())
       (note 12 0 12 ()))
      24 () #f (0 12 () 1 1)))))

;;;
;;; compare-ir-meaning の match / mismatch / undecided 検査
;;;

(for-each
  (^[case]
    (test* (car case) (list-ref case 3)
           (compare (objects (cadr case)) (objects (caddr case))
                    (if (pair? (cddddr case)) (list-ref case 4) 100000))))
  '(;; 一致（match）
    ("相対指定の合成"
     ((change 1) (change 2) (note 0 12)) ((change 3) (note 0 12))
     (match #f))
    ("絶対指定と相対指定の合成"
     ((volume 8) (change 1) (note 0 12)) ((volume 9) (note 0 12))
     (match #f))
    ("休符の分割と結合"
     ((rest 12) (rest 12)) ((rest 24))
     (match #f))
    ("空の列の一致" () () (match #f))
    ("移調の絶対・相対合成"
     ((transpose 2) (transpose-change -3) (note 48 12))
     ((transpose -1) (note 48 12))
     (match #f))
    ("チャンネル違いのLFO設定とスイッチの独立"
     ((lfo L1 A) (lfo L2 B) (lfo-switch #t A) (lfo L1 A) (note 48 12))
     ((lfo L2 B) (lfo L1 A) (lfo-switch #t A) (note 48 12))
     (match #f))
    ("LFO省略チャンネル#fと明示チャンネルAおよび異型チャンネルの独立"
     ((lfo L0 #f) (lfo L1 A) (lfo L2 |1|) (lfo L3 1) (note 48 12))
     ((lfo L3 1) (lfo L2 |1|) (lfo L1 A) (lfo L0 #f) (note 48 12))
     (match #f))
    ("相対変更の0復帰と無指定の一致"
     ((change 2) (change -2) (change 0) (note 0 12))
     ((note 0 12))
     (match #f))
    ("共有設定の同一時刻後勝ち上書き"
     ((tempo 120) (volume 8) (tempo-abs 180) (tempo 150) (note 48 12))
     ((volume 8) (tempo 150) (note 48 12))
     (match #f))
    ("リズム楽器別設定の合成と冗長除去"
     ((rhythm-vol :bass 10 :snare 12) (rhythm-vol-change :bass 3)
      (rhythm-pan :bass 3) (rhythm-emit :value #t :bass #t :ticks 12)
      (rhythm-vol :bass 13) (rhythm-pan :bass 3) (rhythm-emit :value #t :snare #t :ticks 12))
     ((rhythm-vol :bass 13 :snare 12) (rhythm-pan :bass 3)
      (rhythm-emit :value #t :bass #t :ticks 12)
      (rhythm-emit :value #t :snare #t :ticks 12))
     (match #f))
    ("L跨ぎで不変な再指定を除去したループの一致"
     ((volume 8) (loop) (volume 8) (note 0 12))
     ((volume 8) (loop) (note 0 12))
     (match #f))
    ("Lを含む2巡で状態が一致する反復圧縮"
     ((volume 8) (loop) (note 0 12) (note 0 12) (note 0 12))
     ((volume 8) (loop) (start) (note 0 12) (end 3))
     (match #f))
    ("空ループの一致"
     ((note 0 12) (loop))
     ((note 0 12) (loop))
     (match #f))

    ;; 不一致（mismatch）
    ("音符の開始tickの相違"
     ((rest 12) (note 0 12)) ((note 0 12) (rest 12))
     (mismatch (note 1 start-tick 12 0)))
    ("音高の相違" ((note 0 12)) ((note 2 12))
     (mismatch (note 1 pitch 0 2)))
    ("音長の相違" ((note 0 12) (rest 12)) ((note 0 24))
     (mismatch (note 1 ticks 12 24)))
    ("音符時の音量の相違"
     ((volume 8) (note 0 12) (volume 9)) ((volume 9) (note 0 12))
     (mismatch (note 1 volume 8 9)))
    ("終了時の総tickの相違" ((note 0 12) (rest 12)) ((note 0 12) (rest 24))
     (mismatch (end ticks 24 36)))
    ("終了時の音量の相違"
     ((volume 8) (note 0 12) (volume 9)) ((volume 8) (note 0 12))
     (mismatch (end volume 9 8)))
    ("初期状態に対する効果の相違" ((change 1) (note 0 12)) ((volume 8) (note 0 12))
     (mismatch (note 1 volume (initial 1) 8)))
    ("絶対0と初期状態の区別" ((volume 0) (note 0 12)) ((note 0 12))
     (mismatch (note 1 volume 0 (initial 0))))
    ("全体リズム絶対音量と初期状態の区別"
     ((rhythm-vol :value 0) (rhythm-emit :value #t :bass #t :ticks 12))
     ((rhythm-emit :value #t :bass #t :ticks 12))
     (mismatch (rhythm-emit 1 (rhythm-volume . value) 0 initial)))
    ("相対0復帰と絶対0の区別"
     ((change 1) (change -1) (note 0 12)) ((volume 0) (note 0 12))
     (mismatch (note 1 volume (initial 0) 0)))
    ("完了した列への追加音符" () ((note 0 12))
     (mismatch (note 1 presence #f #t)))
    ("タイの有無の相違"
     ((note 48 12) (tie) (note 48 12)) ((note 48 12) (note 48 12))
     (mismatch (event 2 kind tie note)))
    ("ポルタメント終了音の相違"
     ((portamento (48 . 52) 12)) ((portamento (48 . 55) 12))
     (mismatch (portamento 1 value (48 . 52) (48 . 55))))
    ("BPMテンポと絶対テンポの形式相違"
     ((tempo 120) (note 48 12)) ((tempo-abs 120) (note 48 12))
     (mismatch (shared-setting 1 value (bpm . 120) (absolute . 120))))
    ("時間消費を跨ぐ共有設定の誤削除を検出"
     ((tempo 120) (note 48 12) (tempo 120) (note 50 12))
     ((tempo 120) (note 48 12) (note 50 12))
     (mismatch (event 3 kind shared-setting note)))
    ("休符を跨ぐ共有設定の誤削除を検出"
     ((noise 15) (rest 12) (noise 15) (rest 12))
     ((noise 15) (rest 24))
     (mismatch (shared-setting 2 presence #t #f)))
    ("リズムダンプの楽器相違"
     ((rhythm-dump :bass #t)) ((rhythm-dump :snare #t))
     (mismatch (rhythm-dump 1 instruments (bass) (snare))))
    ("Lの1巡目は一致するが2巡目で先頭再指定欠落を検出"
     ((volume 8) (loop) (volume 8) (note 0 12) (volume 9))
     ((volume 8) (loop) (note 0 12) (volume 9))
     (mismatch (note 2 volume 8 9)))
    ("Lの1巡目は一致するが2巡目で相対累積の相違を検出"
     ((volume 8) (loop) (change 1) (note 0 12))
     ((volume 8) (loop) (volume 9) (note 0 12))
     (mismatch (note 2 volume 10 9)))
    ("発音なしループで1巡目終了状態の相違を検出"
     ((loop) (rest 12) (volume 9))
     ((loop) (rest 12))
     (mismatch (loop-end volume 9 (initial 0))))
    ("発音なしループで2巡目終了状態の相違を検出"
     ((volume 8) (loop) (change 1) (rest 12))
     ((volume 8) (loop) (volume 9) (rest 12))
     (mismatch (end volume 10 9)))
    ("Lの有無の相違"
     ((note 0 12) (loop)) ((note 0 12))
     (mismatch (loop presence #t #f)))
    ("Lの開始tickの相違"
     ((rest 12) (loop) (rest 12)) ((loop) (rest 24))
     (mismatch (loop start-tick 12 0)))
    ("Lの1周長の相違"
     ((rest 12) (loop) (rest 12)) ((rest 12) (loop) (rest 24))
     (mismatch (loop ticks 12 24)))
    ("L直前とL直後の共有設定位置の相違を検出"
     ((tempo 120) (loop)) ((loop) (tempo 120))
     (mismatch (shared-setting 2 presence #f #t)))
    ("0 tickループで有限回ダンプと無限回ダンプを区別する"
     ((note 0 12) (rhythm-dump :bass #t) (rhythm-dump :bass #t) (loop))
     ((note 0 12) (loop) (rhythm-dump :bass #t))
     (mismatch (loop prelude-events 3 1)))
    ("0 tickループで2巡合計が同じ0 tickイベントの境界差を検出"
     ((rhythm-dump :bass #t) (rhythm-dump :bass #t) (loop) (rhythm-dump :bass #t))
     ((loop) (rhythm-dump :bass #t) (rhythm-dump :bass #t))
     (mismatch (loop prelude-events 2 0)))
    ("派生反復終端より前の本文中の確定した相違を検出"
     ((start) (note 0 12) (unsupported-end 2))
     ((start) (note 2 12) (end 2))
     (mismatch (note 1 pitch 0 2)))
    ("未対応IRより前の確定した相違"
     ((volume 8) (note 0 12) (unsupported)) ((volume 9) (note 0 12) (unsupported))
     (mismatch (note 1 volume 8 9)))
    ("停止時刻より前の音符の欠落"
     ((rest 24) (volume 8)) ((note 0 12))
     (mismatch (note 1 presence #f #t)) 1)

    ;; 未判定（undecided）
    ("未対応の派生クラスと未知の後続"
     ((note 0 12) (unsupported)) ((note 0 12) (note 2 12))
     (undecided (unsupported-ir left 2 <unsupported-note>)))
    ("派生反復終端はクラッシュせず到達時に未対応として停止"
     ((start) (note 0 12) (unsupported-end 2))
     ((start) (note 0 12) (end 2))
     (undecided (unsupported-ir left 3 <unsupported-repeat-end>)))
    ("派生反復終端がbreakで読み飛ばされず未対応として停止"
     ((start) (note 0 12) (break) (note 2 12) (unsupported-end 1))
     ((start) (note 0 12) (break) (note 2 12) (end 1))
     (undecided (unsupported-ir left 5 <unsupported-repeat-end>)))
    ("value未束縛の派生反復終端でもクラッシュせず未対応として停止"
     ((start) (note 0 12) (unsupported-end-unbound))
     ((start) (note 0 12) (end 2))
     (undecided (unsupported-ir left 3 <unsupported-repeat-end>)))
    ("全体相対リズム音量は未対応として停止"
     ((rhythm-vol-change :value 1 :bass 2) (rhythm-emit :value #t :bass #t :ticks 12))
     ((rhythm-vol-change :value 1 :bass 2) (rhythm-emit :value #t :bass #t :ticks 12))
     (undecided (unsupported-ir left 1 <sxmml-rhythm-volume-change>)))
    ("反復内のLは未対応として停止"
     ((start) (loop) (note 0 12) (end 2))
     ((start) (loop) (note 0 12) (end 2))
     (undecided (unsupported-ir left 2 <sxmml-mml-loop>)))
    ("2回目のLは未対応として停止"
     ((loop) (note 0 12) (loop) (note 2 12))
     ((loop) (note 0 12) (loop) (note 2 12))
     (undecided (unsupported-ir left 3 <sxmml-mml-loop>)))
    ("時間が進まない反復の実行上限" () ((start) (change 1) (end 1000))
     (undecided (step-limit right 5)) 5)
    ("未確定の共有設定の直後に未対応IRがある場合は未判定"
     ((tempo 120) (unsupported)) ((tempo 150) (note 0 12))
     (undecided (unsupported-ir left 2 <unsupported-note>)))
    ("Lの2巡目中に実行上限へ達した場合は未判定"
     ((loop) (note 0 12) (note 2 12))
     ((loop) (note 0 12) (note 2 12))
     (undecided (step-limit left 4)) 4)))

(let1 shared (objects '((unsupported)))
  (test* "同一の未対応IRも読み飛ばさない"
         '(undecided (unsupported-ir left 1 <unsupported-note>))
         (compare shared shared)))

(test-end :exit-on-failure #t)
