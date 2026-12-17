;;;
;;; IRの意味比較に使う独立した参照解釈器
;;;
;;; 動作原理:
;;; 1. 独立した逐次実行:
;;;    sxmml.optimizer の状態追跡・反復構造化・展開ヘルパーを一切流用せず、
;;;    sxmml.classes の具象 IR 29 クラスを 1 命令ずつ逐次実行する。
;;;    未対応クラス（バックエンド固有 IR や未対応派生クラス、全体相対リズム音量など）は
;;;    厳密なクラス一致 (eq?) で検出し、両入力に同じ IR があっても読み飛ばさず
;;;    undecided として安全に停止する。
;;; 2. 記号的初期値と正規化トラック状態:
;;;    バックエンド既定値を仮定せず、未設定の状態キーは初期状態のまま保持する。
;;;    相対変更可能な設定 (volume / transpose / 楽器別 rhythm-volume) は初期値からの
;;;    累積差分 (initial <delta>) で追跡し、正味 0 で初期状態と同一視する一方、
;;;    絶対 0 (v0 / K0 等) とは明確に区別する。
;;; 3. トラック状態と共有設定の分離観測:
;;;    発音イベント (note / portamento / rhythm-emit) は開始 tick・属性・その時点の
;;;    トラック状態を観測ログへ記録し、休符 (rest) は時間のみ進める。
;;;    制御イベント (tie / rhythm-dump) は時刻と属性を記録する。
;;;    音源・曲共有設定 (tempo / tempo-absolute / noise-frequency / hardware-lfo) は
;;;    同一時刻の連続指定を保留表で後勝ち上書きし、時間消費・制御イベント・L・
;;;    各巡終端／列終端の直前でキー順の共有設定発行イベントとして確定させる。
;;;    これにより Pass 1 の同一時刻上書きを等価と認めつつ、Pass 2 による
;;;    時間跨ぎの誤削除を mismatch として検出できる。
;;; 4. L（曲末無限ループ）の 2 巡判定:
;;;    L 以降を 2 巡実行し、L の有無・開始 tick・1 周長・前奏および 1 巡目の
;;;    イベント数境界・全観測イベント・1 巡目終了状態・2 巡目終了状態を比較する。
;;;    前奏・1 巡目のイベント数境界を照合することで loop-ticks = 0 の場合を含め
;;;    前奏・1 巡目・2 巡目の各イベント列が区間ごとに一致することを保証する。
;;;    トラック状態の遷移は定数代入か定数加算のみで構成されるため、
;;;    各巡の観測と終了状態がすべて一致すれば 3 巡目以降の無限実行も
;;;    一致することが保証される（反復内 L や 2 回目の L は未対応として停止）。
;;;

(define-module test.ir-meaning
  (use srfi.1)
  (use sxmml.classes)
  (export compare-ir-meaning))
(select-module test.ir-meaning)

(define %rhythm-instrument-slots '(bass snare tom cymbal hihat rimshot))
(define %rhythm-all-slots '(value bass snare tom cymbal hihat rimshot))

(define (%value-rank x)
  (cond [(not x) 0]
        [(symbol? x) 1]
        [(pair? x) 2]
        [else 3]))

(define (%key<? a b)
  (let ([ra (%value-rank a)] [rb (%value-rank b)])
    (cond [(< ra rb) #t]
          [(> ra rb) #f]
          [(= ra 0) #f]
          [(= ra 1) (string<? (symbol->string a) (symbol->string b))]
          [(= ra 2)
           (cond [(%key<? (car a) (car b)) #t]
                 [(%key<? (car b) (car a)) #f]
                 [else (%key<? (cdr a) (cdr b))])]
          [else (string<? (write-to-string a) (write-to-string b))])))

(define (%alist-set alist key val)
  (let loop ([rest alist] [acc '()])
    (cond [(null? rest) (reverse! acc (list (cons key val)))]
          [(equal? (caar rest) key)
           (reverse! acc (cons (cons key val) (cdr rest)))]
          [(%key<? key (caar rest))
           (reverse! acc (cons (cons key val) rest))]
          [else (loop (cdr rest) (cons (car rest) acc))])))

(define (%alist-delete alist key)
  (let loop ([rest alist] [acc '()])
    (cond [(null? rest) alist]
          [(equal? (caar rest) key) (reverse! acc (cdr rest))]
          [(%key<? key (caar rest)) alist]
          [else (loop (cdr rest) (cons (car rest) acc))])))

(define (%state-add state key delta)
  (let1 existing (assoc key state)
    (cond [(not existing)
           (if (zero? delta) state (%alist-set state key (list 'initial delta)))]
          [(number? (cdr existing))
           (%alist-set state key (+ (cdr existing) delta))]
          [else
           (let1 next (+ (cadr (cdr existing)) delta)
             (if (zero? next)
               (%alist-delete state key)
               (%alist-set state key (list 'initial next))))])))

(define (%relative-key? key)
  (or (eq? key 'volume)
      (eq? key 'transpose)
      (and (pair? key)
           (eq? (car key) 'rhythm-volume)
           (not (eq? (cdr key) 'value)))))

(define (%default-state-value key)
  (if (%relative-key? key) '(initial 0) 'initial))

(define (%rhythm-active-instruments obj)
  (filter (^[slot] (slot-ref obj slot)) %rhythm-instrument-slots))

(define (%rhythm-apply-slots state key-prefix obj relative?)
  (fold (^[slot st]
          (if-let1 val (slot-ref obj slot)
            (let1 key (cons key-prefix slot)
              (if relative? (%state-add st key val) (%alist-set st key val)))
            st))
        state %rhythm-all-slots))

(define (%flush-shared pending ticks events)
  (if (null? pending)
    events
    (fold (^[entry evs]
            (cons (list 'shared-setting ticks (car entry) (cdr entry)) evs))
          events pending)))

(define (%repeat-ends code)
  (let* ([size (vector-length code)]
         [ends (make-vector size #f)])
    (let loop ([position 0] [starts '()])
      (if (= position size)
        ends
        (let1 obj (vector-ref code position)
          (cond [(is-a? obj <sxmml-mml-repeat-start>)
                 (loop (+ position 1) (cons position starts))]
                [(and (is-a? obj <sxmml-mml-repeat-end>) (pair? starts))
                 (vector-set! ends (car starts) position)
                 (loop (+ position 1) (cdr starts))]
                [else (loop (+ position 1) starts)]))))))

(define (%interpret-ir objects step-limit)
  (let* ([code (list->vector objects)]
         [size (vector-length code)]
         [ends (%repeat-ends code)])
    (let loop ([position 0] [steps 0] [ticks 0] [state '()] [pending '()]
               [stack '()] [events '()]
               [lap 0] [loop-pos #f] [loop-start-tick #f]
               [loop-ticks #f] [lap1-state #f]
               [prelude-events #f] [lap1-events #f])
      (define (finish reason evs)
        (values (reverse evs) ticks state reason
                (and (not reason) (= lap 2)
                     (list loop-start-tick loop-ticks lap1-state
                           prelude-events lap1-events))))
      (cond [(= position size)
             (let1 flushed (%flush-shared pending ticks events)
               (if (= lap 1)
                 (loop loop-pos steps ticks state '() '() flushed
                       2 loop-pos loop-start-tick (- ticks loop-start-tick) state
                       prelude-events (- (length flushed) prelude-events))
                 (finish #f flushed)))]
            [(>= steps step-limit) (finish (list 'step-limit step-limit) events)]
            [else
             (let* ([obj (vector-ref code position)]
                    [class (class-of obj)]
                    [next-pos (+ position 1)]
                    [next-steps (+ steps 1)])
               (cond
                ;; 時間消費イベント
                [(eq? class <sxmml-mml-note>)
                 (let* ([flushed (%flush-shared pending ticks events)]
                        [duration (slot-ref obj 'ticks)]
                        [ev (list 'note ticks (slot-ref obj 'value) duration state)])
                   (loop next-pos next-steps (+ ticks duration) state '() stack
                         (cons ev flushed) lap loop-pos loop-start-tick loop-ticks lap1-state
                         prelude-events lap1-events))]
                [(eq? class <sxmml-mml-portamento>)
                 (let* ([flushed (%flush-shared pending ticks events)]
                        [duration (slot-ref obj 'ticks)]
                        [ev (list 'portamento ticks (slot-ref obj 'value) duration state)])
                   (loop next-pos next-steps (+ ticks duration) state '() stack
                         (cons ev flushed) lap loop-pos loop-start-tick loop-ticks lap1-state
                         prelude-events lap1-events))]
                [(eq? class <sxmml-rhythm-emit>)
                 (let* ([flushed (%flush-shared pending ticks events)]
                        [duration (slot-ref obj 'ticks)]
                        [spec (cons (slot-ref obj 'value) (%rhythm-active-instruments obj))]
                        [ev (list 'rhythm-emit ticks spec duration state)])
                   (loop next-pos next-steps (+ ticks duration) state '() stack
                         (cons ev flushed) lap loop-pos loop-start-tick loop-ticks lap1-state
                         prelude-events lap1-events))]
                [(eq? class <sxmml-mml-rest>)
                 (let1 flushed (%flush-shared pending ticks events)
                   (loop next-pos next-steps (+ ticks (slot-ref obj 'ticks)) state '() stack
                         flushed lap loop-pos loop-start-tick loop-ticks lap1-state
                         prelude-events lap1-events))]

                ;; 制御イベント
                [(eq? class <sxmml-mml-tie>)
                 (let1 flushed (%flush-shared pending ticks events)
                   (loop next-pos next-steps ticks state '() stack
                         (cons (list 'tie ticks) flushed)
                         lap loop-pos loop-start-tick loop-ticks lap1-state
                         prelude-events lap1-events))]
                [(eq? class <sxmml-rhythm-dump>)
                 (let1 flushed (%flush-shared pending ticks events)
                   (loop next-pos next-steps ticks state '() stack
                         (cons (list 'rhythm-dump ticks (%rhythm-active-instruments obj)) flushed)
                         lap loop-pos loop-start-tick loop-ticks lap1-state
                         prelude-events lap1-events))]

                ;; トラック固有設定（相対あり）
                [(eq? class <sxmml-mml-volume>)
                 (loop next-pos next-steps ticks (%alist-set state 'volume (slot-ref obj 'value))
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-mml-volume-change>)
                 (loop next-pos next-steps ticks (%state-add state 'volume (slot-ref obj 'value))
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-mml-transpose>)
                 (loop next-pos next-steps ticks (%alist-set state 'transpose (slot-ref obj 'value))
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-mml-transpose-change>)
                 (loop next-pos next-steps ticks (%state-add state 'transpose (slot-ref obj 'value))
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-rhythm-volume>)
                 (loop next-pos next-steps ticks (%rhythm-apply-slots state 'rhythm-volume obj #f)
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-rhythm-volume-change>)
                 (if (slot-ref obj 'value)
                   (finish (list 'unsupported-ir next-pos (class-name class)) events)
                   (loop next-pos next-steps ticks (%rhythm-apply-slots state 'rhythm-volume obj #t)
                         pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                         prelude-events lap1-events))]

                ;; トラック固有設定（絶対のみ）
                [(eq? class <sxmml-mml-gate-time>)
                 (loop next-pos next-steps ticks (%alist-set state 'gate-time (slot-ref obj 'value))
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-mml-detune>)
                 (loop next-pos next-steps ticks (%alist-set state 'detune (slot-ref obj 'value))
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-mml-voice>)
                 (loop next-pos next-steps ticks (%alist-set state 'voice (slot-ref obj 'value))
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-mml-pan>)
                 (loop next-pos next-steps ticks (%alist-set state 'pan (slot-ref obj 'value))
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-mml-envelope>)
                 (loop next-pos next-steps ticks (%alist-set state 'envelope (slot-ref obj 'value))
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-mml-output-switch>)
                 (loop next-pos next-steps ticks (%alist-set state 'output-switch (slot-ref obj 'value))
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-mml-lfo>)
                 (loop next-pos next-steps ticks
                       (%alist-set state (cons 'lfo (slot-ref obj 'channel)) (slot-ref obj 'value))
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-mml-lfo-switch>)
                 (loop next-pos next-steps ticks
                       (%alist-set state (cons 'lfo-switch (slot-ref obj 'channel)) (slot-ref obj 'value))
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-rhythm-pan>)
                 (loop next-pos next-steps ticks (%rhythm-apply-slots state 'rhythm-pan obj #f)
                       pending stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]

                ;; 音源・曲共有設定
                [(eq? class <sxmml-mml-tempo>)
                 (loop next-pos next-steps ticks state
                       (%alist-set pending 'tempo (cons 'bpm (slot-ref obj 'value)))
                       stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-mml-tempo-absolute>)
                 (loop next-pos next-steps ticks state
                       (%alist-set pending 'tempo (cons 'absolute (slot-ref obj 'value)))
                       stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-mml-noise-frequency>)
                 (loop next-pos next-steps ticks state
                       (%alist-set pending 'noise-frequency (slot-ref obj 'value))
                       stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]
                [(eq? class <sxmml-mml-hardware-lfo>)
                 (loop next-pos next-steps ticks state
                       (%alist-set pending 'hardware-lfo (slot-ref obj 'value))
                       stack events lap loop-pos loop-start-tick loop-ticks lap1-state
                       prelude-events lap1-events)]

                ;; 制御構造（反復・ループ）
                [(eq? class <sxmml-mml-repeat-start>)
                 (let* ([end (vector-ref ends position)]
                        [end-obj (vector-ref code end)]
                        [count (and (eq? (class-of end-obj) <sxmml-mml-repeat-end>)
                                    (slot-ref end-obj 'value))])
                   (loop next-pos next-steps ticks state pending
                         (cons (list next-pos end count) stack)
                         events lap loop-pos loop-start-tick loop-ticks lap1-state
                         prelude-events lap1-events))]
                [(eq? class <sxmml-mml-repeat-break>)
                 (let* ([frame (car stack)]
                        [remaining (caddr frame)])
                   (cond [(not remaining)
                          (let1 end (cadr frame)
                            (finish (list 'unsupported-ir (+ end 1)
                                          (class-name (class-of (vector-ref code end))))
                                    events))]
                         [(= remaining 1)
                          (loop (+ (cadr frame) 1) next-steps ticks state pending (cdr stack)
                                events lap loop-pos loop-start-tick loop-ticks lap1-state
                                prelude-events lap1-events)]
                         [else
                          (loop next-pos next-steps ticks state pending stack
                                events lap loop-pos loop-start-tick loop-ticks lap1-state
                                prelude-events lap1-events)]))]
                [(eq? class <sxmml-mml-repeat-end>)
                 (let1 frame (car stack)
                   (if (> (caddr frame) 1)
                     (loop (car frame) next-steps ticks state pending
                           (cons (list (car frame) (cadr frame) (- (caddr frame) 1)) (cdr stack))
                           events lap loop-pos loop-start-tick loop-ticks lap1-state
                           prelude-events lap1-events)
                     (loop next-pos next-steps ticks state pending (cdr stack)
                           events lap loop-pos loop-start-tick loop-ticks lap1-state
                           prelude-events lap1-events)))]
                [(eq? class <sxmml-mml-loop>)
                 (if (or (not (null? stack)) (not (zero? lap)))
                   (finish (list 'unsupported-ir next-pos (class-name class)) events)
                   (let1 flushed (%flush-shared pending ticks events)
                     (loop next-pos next-steps ticks state '() stack flushed
                           1 next-pos ticks #f #f (length flushed) #f)))]

                ;; 未対応 IR
                [else (finish (list 'unsupported-ir next-pos (class-name class)) events)]))]))))

(define (%state-difference prefix left right)
  (let loop ([l left] [r right])
    (cond [(and (null? l) (null? r)) #f]
          [(null? l)
           (let1 k (caar r)
             (append prefix (list k (%default-state-value k) (cdar r))))]
          [(null? r)
           (let1 k (caar l)
             (append prefix (list k (cdar l) (%default-state-value k))))]
          [(equal? (caar l) (caar r))
           (if (equal? (cdar l) (cdar r))
             (loop (cdr l) (cdr r))
             (append prefix (list (caar l) (cdar l) (cdar r))))]
          [(%key<? (caar l) (caar r))
           (let1 k (caar l)
             (append prefix (list k (cdar l) (%default-state-value k))))]
          [else
           (let1 k (caar r)
             (append prefix (list k (%default-state-value k) (cdar r))))])))

(define (%single-event-difference index a b)
  (let ([ka (car a)] [kb (car b)])
    (cond [(not (eq? ka kb)) (list 'event index 'kind ka kb)]
          [(eq? ka 'note)
           (cond [(not (= (list-ref a 1) (list-ref b 1)))
                  (list 'note index 'start-tick (list-ref a 1) (list-ref b 1))]
                 [(not (equal? (list-ref a 2) (list-ref b 2)))
                  (list 'note index 'pitch (list-ref a 2) (list-ref b 2))]
                 [(not (= (list-ref a 3) (list-ref b 3)))
                  (list 'note index 'ticks (list-ref a 3) (list-ref b 3))]
                 [else (%state-difference (list 'note index) (list-ref a 4) (list-ref b 4))])]
          [(eq? ka 'portamento)
           (cond [(not (= (list-ref a 1) (list-ref b 1)))
                  (list 'portamento index 'start-tick (list-ref a 1) (list-ref b 1))]
                 [(not (equal? (list-ref a 2) (list-ref b 2)))
                  (list 'portamento index 'value (list-ref a 2) (list-ref b 2))]
                 [(not (= (list-ref a 3) (list-ref b 3)))
                  (list 'portamento index 'ticks (list-ref a 3) (list-ref b 3))]
                 [else (%state-difference (list 'portamento index) (list-ref a 4) (list-ref b 4))])]
          [(eq? ka 'rhythm-emit)
           (cond [(not (= (list-ref a 1) (list-ref b 1)))
                  (list 'rhythm-emit index 'start-tick (list-ref a 1) (list-ref b 1))]
                 [(not (equal? (list-ref a 2) (list-ref b 2)))
                  (list 'rhythm-emit index 'instruments (list-ref a 2) (list-ref b 2))]
                 [(not (= (list-ref a 3) (list-ref b 3)))
                  (list 'rhythm-emit index 'ticks (list-ref a 3) (list-ref b 3))]
                 [else (%state-difference (list 'rhythm-emit index) (list-ref a 4) (list-ref b 4))])]
          [(eq? ka 'tie)
           (and (not (= (list-ref a 1) (list-ref b 1)))
                (list 'tie index 'start-tick (list-ref a 1) (list-ref b 1)))]
          [(eq? ka 'rhythm-dump)
           (cond [(not (= (list-ref a 1) (list-ref b 1)))
                  (list 'rhythm-dump index 'start-tick (list-ref a 1) (list-ref b 1))]
                 [(not (equal? (list-ref a 2) (list-ref b 2)))
                  (list 'rhythm-dump index 'instruments (list-ref a 2) (list-ref b 2))]
                 [else #f])]
          [(eq? ka 'shared-setting)
           (cond [(not (= (list-ref a 1) (list-ref b 1)))
                  (list 'shared-setting index 'start-tick (list-ref a 1) (list-ref b 1))]
                 [(not (equal? (list-ref a 2) (list-ref b 2)))
                  (list 'shared-setting index 'key (list-ref a 2) (list-ref b 2))]
                 [(not (equal? (list-ref a 3) (list-ref b 3)))
                  (list 'shared-setting index 'value (list-ref a 3) (list-ref b 3))]
                 [else #f])]
          [else (error "unexpected event kind:" ka)])))

(define (%event-difference before after left-stop right-stop left-ticks right-ticks)
  (let loop ([left before] [right after] [index 1])
    (cond [(and (pair? left) (pair? right))
           (or (%single-event-difference index (car left) (car right))
               (loop (cdr left) (cdr right) (+ index 1)))]
          [(and (pair? left) (or (not right-stop) (< (cadar left) right-ticks)))
           (list (caar left) index 'presence #t #f)]
          [(and (pair? right) (or (not left-stop) (< (cadar right) left-ticks)))
           (list (caar right) index 'presence #f #t)]
          [else #f])))

(define (%loop-difference left-loop right-loop)
  (cond [(and (not left-loop) (not right-loop)) #f]
        [(not (and left-loop right-loop))
         (list 'loop 'presence (boolean left-loop) (boolean right-loop))]
        [(not (= (car left-loop) (car right-loop)))
         (list 'loop 'start-tick (car left-loop) (car right-loop))]
        [(not (= (cadr left-loop) (cadr right-loop)))
         (list 'loop 'ticks (cadr left-loop) (cadr right-loop))]
        [(not (= (list-ref left-loop 3) (list-ref right-loop 3)))
         (list 'loop 'prelude-events (list-ref left-loop 3) (list-ref right-loop 3))]
        [(not (= (list-ref left-loop 4) (list-ref right-loop 4)))
         (list 'loop 'lap1-events (list-ref left-loop 4) (list-ref right-loop 4))]
        [else #f]))

(define (compare-ir-meaning before after :key (step-limit 100000))
  (receive (left-events left-ticks left-state left-stop left-loop)
      (%interpret-ir before step-limit)
    (receive (right-events right-ticks right-state right-stop right-loop)
        (%interpret-ir after step-limit)
      (cond [(%event-difference left-events right-events left-stop right-stop left-ticks right-ticks)
             => (^[difference] (values 'mismatch difference))]
            [(and (not left-stop) (not right-stop))
             (cond [(%loop-difference left-loop right-loop)
                    => (^[difference] (values 'mismatch difference))]
                   [(not (= left-ticks right-ticks))
                    (values 'mismatch (list 'end 'ticks left-ticks right-ticks))]
                   [(and left-loop right-loop
                         (%state-difference '(loop-end) (caddr left-loop) (caddr right-loop)))
                    => (^[difference] (values 'mismatch difference))]
                   [(%state-difference '(end) left-state right-state)
                    => (^[difference] (values 'mismatch difference))]
                   [else (values 'match #f)])]
            [left-stop (values 'undecided (cons (car left-stop) (cons 'left (cdr left-stop))))]
            [else (values 'undecided (cons (car right-stop) (cons 'right (cdr right-stop))))]))))
