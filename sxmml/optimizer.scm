;;; Copyright (c) 2024-2026 Seiji Ohashi <sayzbrdg@gmail.com>
;;; All rights reserved.
;;;
;;; Redistribution and use in source and binary forms, with or without
;;; modification, are permitted provided that the following conditions
;;; are met:
;;;
;;;  1. Redistributions of source code must retain the above copyright
;;;     notice, this list of conditions and the following disclaimer.
;;;  2. Redistributions in binary form must reproduce the above copyright
;;;     notice, this list of conditions and the following disclaimer in the
;;;     documentation and/or other materials provided with the distribution.
;;;  3. Neither the name of the authors nor the names of its contributors
;;;     may be used to endorse or promote products derived from this
;;;     software without specific prior written permission.
;;;
;;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
;;; "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
;;; LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
;;; A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
;;; HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
;;; SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED
;;; TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR
;;; PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
;;; LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING
;;; NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
;;; SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

(define-module sxmml.optimizer
  (use control.thread-pool)
  (use control.job)
  (use gauche.record)
  (use gauche.sequence)
  (use srfi.1)
  (use sxmml.classes)
  (use sxmml.repeat-tree)
  (use sxmml.native)
  (export sxmml-ir-setting-key sxmml-ir-relative-setting? sxmml-ir-state-key
          sxmml-ir-optimize-local sxmml-ir-remove-redundant-settings sxmml-ir-merge-rests
          sxmml-ir-compress-repeats sxmml-ir-compress-repeats-batch sxmml-ir-optimize sxmml-ir-optimize-with-repeats
          sxmml-ir-optimize-with-repeat-expansion sxmml-ir-optimize-full-repeat
          sxmml-run-compression-jobs
          ))
(select-module sxmml.optimizer)

;;;
;;; 最適化
;;;

(define-record-type <setting-effect>
  (%make-setting-effect key relative value origin position)
  %setting-effect?
  (key %setting-effect-key)
  (relative %setting-effect-relative?)
  (value %setting-effect-value)
  (origin %setting-effect-origin)
  (position %setting-effect-position))

(define (%single-setting-effect-fold proc state obj position key relative?)
  (values #t (proc key relative? (slot-ref obj 'value) obj position state)))

(define %rhythm-slots '(value bass snare tom cymbal hihat rimshot))

(define (%rhythm-setting-effects-fold proc state obj position key relative?)
  (let loop ([slots %rhythm-slots] [state state])
    (cond [(null? slots) (values #t state)]
          [else
           (let1 value (slot-ref obj (car slots))
             (loop (cdr slots)
                   (if value (proc (cons key (car slots)) relative? value obj position state) state)))])))

;; 第 1 パス（局所整理）で扱う設定命令の識別キーを返すジェネリック関数。対象外は `#f`。
;; LFO・LFO 切替はチャンネルを含めたペアを返し、リズム全体相対音量は対象外（`#f`）とする。
(define-method sxmml-ir-setting-key ((obj <object>)) #f)
(define-method sxmml-ir-setting-key ((obj <sxmml-rhythm-pan>)) 'rhythm-pan)
(define-method sxmml-ir-setting-key ((obj <sxmml-rhythm-volume>)) 'rhythm-volume)
(define-method sxmml-ir-setting-key ((obj <sxmml-rhythm-volume-change>))
  (and (not (slot-ref obj 'value)) 'rhythm-volume))
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-volume>)) 'volume)
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-volume-change>)) 'volume)
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-transpose>)) 'transpose)
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-transpose-change>)) 'transpose)
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-lfo>))
  (cons 'lfo (slot-ref obj 'channel)))
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-lfo-switch>))
  (cons 'lfo-switch (slot-ref obj 'channel)))
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-tempo>)) 'tempo)
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-tempo-absolute>)) 'tempo)
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-voice>)) 'voice)
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-gate-time>)) 'gate-time)
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-pan>)) 'pan)
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-detune>)) 'detune)
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-envelope>)) 'envelope)
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-noise-frequency>)) 'noise-frequency)
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-hardware-lfo>)) 'hardware-lfo)
(define-method sxmml-ir-setting-key ((obj <sxmml-mml-output-switch>)) 'output-switch)

;; 対象 IR が相対変更コマンドかどうかを返すジェネリック関数。
(define-method sxmml-ir-relative-setting? ((obj <object>)) #f)
(define-method sxmml-ir-relative-setting? ((obj <sxmml-mml-volume-change>)) #t)
(define-method sxmml-ir-relative-setting? ((obj <sxmml-mml-transpose-change>)) #t)
(define-method sxmml-ir-relative-setting? ((obj <sxmml-rhythm-volume-change>)) #t)

;; 第 2 パス（単一トラック状態追跡）で扱う設定命令の識別キーを返すジェネリック関数。
;; `<sxmml-mml-shared-setting>`（音源・曲全体共有設定）と対象外命令は `#f` を返す。
(define-method sxmml-ir-state-key ((obj <object>)) #f)
(define-method sxmml-ir-state-key ((obj <sxmml-mml-shared-setting>)) #f)
(define-method sxmml-ir-state-key ((obj <sxmml-rhythm-pan>)) 'rhythm-pan)
(define-method sxmml-ir-state-key ((obj <sxmml-rhythm-volume>)) 'rhythm-volume)
(define-method sxmml-ir-state-key ((obj <sxmml-rhythm-volume-change>))
  (and (not (slot-ref obj 'value)) 'rhythm-volume))
(define-method sxmml-ir-state-key ((obj <sxmml-mml-volume>)) 'volume)
(define-method sxmml-ir-state-key ((obj <sxmml-mml-volume-change>)) 'volume)
(define-method sxmml-ir-state-key ((obj <sxmml-mml-transpose>)) 'transpose)
(define-method sxmml-ir-state-key ((obj <sxmml-mml-transpose-change>)) 'transpose)
(define-method sxmml-ir-state-key ((obj <sxmml-mml-lfo>))
  (cons 'lfo (slot-ref obj 'channel)))
(define-method sxmml-ir-state-key ((obj <sxmml-mml-lfo-switch>))
  (cons 'lfo-switch (slot-ref obj 'channel)))
(define-method sxmml-ir-state-key ((obj <sxmml-mml-voice>)) 'voice)
(define-method sxmml-ir-state-key ((obj <sxmml-mml-gate-time>)) 'gate-time)
(define-method sxmml-ir-state-key ((obj <sxmml-mml-pan>)) 'pan)
(define-method sxmml-ir-state-key ((obj <sxmml-mml-detune>)) 'detune)
(define-method sxmml-ir-state-key ((obj <sxmml-mml-envelope>)) 'envelope)
(define-method sxmml-ir-state-key ((obj <sxmml-mml-output-switch>)) 'output-switch)

(define (%target-predicate-check label pred)
  (unless (or (not pred) (procedure? pred))
    (errorf <sxmml-value-error> "invalid ~a: ~s (expected a procedure or #f)" label pred))
  pred)

(define (%ir-setting-effects-fold proc state obj position target?)
  (let1 key (sxmml-ir-setting-key obj)
    (cond [(not key) (values #f state)]
          [(and target? (not (target? obj))) (values #f state)]
          [(%rhythm-setting? obj)
           (%rhythm-setting-effects-fold proc state obj position key (sxmml-ir-relative-setting? obj))]
          [else
           (%single-setting-effect-fold proc state obj position key (sxmml-ir-relative-setting? obj))])))

(define (%compose-setting-effects key relative? value origin position later)
  (cond [(not later) (%make-setting-effect key relative? value origin position)]
        [(not (%setting-effect-relative? later)) later]
        [else (%make-setting-effect key relative? (+ value (%setting-effect-value later)) origin position)]))

(define (%ir-same-class? a b)
  (equal? (class-of a) (class-of b)))

(define (%ir-copy-except origin omitted-slots)
  (rlet1 result (allocate-instance (class-of origin) ())
    (for-each
     (^[definition]
       (let1 slot (slot-definition-name definition)
         (when (and (eq? (slot-definition-allocation definition) :instance)
                    (not (memq slot omitted-slots)) (slot-bound? origin slot))
           (slot-set! result slot (slot-ref origin slot)))))
     (class-slots (class-of origin)))))

(define (%rhythm-setting? obj)
  (and (is-a? obj <sxmml-rhythm>) (is-a? obj <sxmml-mml-setting>)))

(define (%single-setting-effect->ir effect)
  (rlet1 result (%ir-copy-except (%setting-effect-origin effect) '(value))
    (slot-set! result 'value (%setting-effect-value effect))))

(define (%rhythm-setting-effects->ir effects)
  (let* ([origin (%setting-effect-origin (car effects))]
         [result (%ir-copy-except origin %rhythm-slots)]
         [remaining
          (let loop ([rest effects])
            (cond [(and (pair? rest)
                        (%ir-same-class? origin (%setting-effect-origin (car rest))))
                   (slot-set! result (cdr (%setting-effect-key (car rest))) (%setting-effect-value (car rest)))
                   (loop (cdr rest))]
                  [else rest]))])
    (for-each (^[slot] (unless (slot-bound? result slot) (slot-set! result slot #f)))
              %rhythm-slots)
    (values result remaining)))

(define (%setting-effects->ir table tail)
  (let loop ([effects (sort (hash-table-values table)
                           (^[a b] (< (%setting-effect-position a) (%setting-effect-position b))))]
             [result ()])
    (cond [(null? effects) (reverse! result tail)]
          [(%rhythm-setting? (%setting-effect-origin (car effects)))
           (receive (obj remaining) (%rhythm-setting-effects->ir effects)
             (loop remaining (cons obj result)))]
          [else (loop (cdr effects) (cons (%single-setting-effect->ir (car effects)) result))])))

;; 連続する設定命令を適用順の効果を保ったまま局所整理し、新しい IR 列を返す。
;; 後の命令で上書きされる設定を除き、合成できる相対変更を 1 つにまとめる。
;; `target?` を指定すると真を返す命令だけを整理対象とし、`#f`・手続き以外は `<sxmml-value-error>`。
(define (sxmml-ir-optimize-local ir :key (target? #f))
  (define pred (%target-predicate-check "target?" target?))
  (define (compose! key relative? value origin position table)
    (hash-table-set! table key
                     (%compose-setting-effects key relative? value origin position (hash-table-get table key #f)))
    table)
  (let loop ([rest (reverse ir)] [position 0] [table (make-hash-table equal-comparator)] [result ()])
    (cond [(null? rest) (%setting-effects->ir table result)]
          [else
           (let1 obj (car rest)
             (receive (recognized? table) (%ir-setting-effects-fold compose! table obj position pred)
               (if recognized?
                 (loop (cdr rest) (- position 1) table result)
                 (let1 suffix (%setting-effects->ir table result)
                   (hash-table-clear! table)
                   (loop (cdr rest) (- position 1) table (cons obj suffix))))))])))

;;;
;;; Pass 2
;;;

;; kind は 'set（絶対設定）、'relative（相対加算）、'unknown（状態破棄）のいずれか。
(define-record-type <state-effect>
  (%make-state-effect kind value)
  %state-effect?
  (kind %state-effect-kind)
  (value %state-effect-value))

(define (%state-object-key obj)
  (and (not (is-a? obj <sxmml-mml-shared-setting>))
       (sxmml-ir-state-key obj)))

(define (%rhythm-clobber-volume-change? obj)
  (and (is-a? obj <sxmml-rhythm-volume-change>) (slot-ref obj 'value)))

(define (%state-set state key value)
  (acons key value (alist-delete key state equal?)))

(define (%state-effect-compose effects key effect)
  (let1 previous (assoc key effects)
    (%state-set effects key
                (if (and (eq? (%state-effect-kind effect) 'relative) previous)
                  (let1 prev (cdr previous)
                    (if (eq? (%state-effect-kind prev) 'unknown)
                      prev
                      (%make-state-effect (%state-effect-kind prev)
                                          (+ (%state-effect-value prev)
                                             (%state-effect-value effect)))))
                  effect))))

(define (%state-effects-compose earlier later)
  (fold (^[entry result] (%state-effect-compose result (car entry) (cdr entry)))
        earlier later))

(define (%state-effects-power effects count)
  (if (zero? count)
    ()
    (map (^[entry]
           (cons (car entry)
                 (if (eq? (%state-effect-kind (cdr entry)) 'relative)
                   (%make-state-effect 'relative (* count (%state-effect-value (cdr entry))))
                   (cdr entry))))
         effects)))

(define (%state-effects-apply state effects)
  (fold (^[entry result]
          (let ([key (car entry)] [effect (cdr entry)])
            (case (%state-effect-kind effect)
              [(unknown) (alist-delete key result equal?)]
              [(relative)
               (if-let1 known (assoc key result)
                 (%state-set result key (+ (cdr known) (%state-effect-value effect)))
                 result)]
              [else (%state-set result key (%state-effect-value effect))])))
        state effects))

(define (%state-join left right)
  (filter (^[entry]
            (and-let* ([other (assoc (car entry) right)])
              (equal? (cdr entry) (cdr other))))
          left))

(define (%state-region-effects items cache)
  (fold (^[item effects]
          (cond [(%repeat-block? item)
                 (%state-effects-compose effects (%state-repeat-effects item cache))]
                [(%rhythm-clobber-volume-change? item)
                 (fold (^[slot acc]
                         (if (slot-ref item slot)
                           (%state-effect-compose acc (cons 'rhythm-volume slot)
                                                  (%make-state-effect 'unknown #f))
                           acc))
                       effects %rhythm-slots)]
                [(%state-object-key item)
                 => (^[key]
                      (let1 kind (if (sxmml-ir-relative-setting? item) 'relative 'set)
                        (if (%rhythm-setting? item)
                          (fold (^[slot acc]
                                  (if-let1 val (slot-ref item slot)
                                    (%state-effect-compose acc (cons key slot)
                                                           (%make-state-effect kind val))
                                    acc))
                                effects %rhythm-slots)
                          (%state-effect-compose effects key
                                                 (%make-state-effect kind (slot-ref item 'value))))))]
                [else effects]))
        () items))

(define (%state-repeat-effects block cache)
  (or (hash-table-get cache block #f)
      (let* ([front (%state-region-effects (%repeat-block-front block) cache)]
             [count (slot-ref (%repeat-block-end block) 'value)]
             [effects (if (= count 1)
                        front
                        (%state-effects-compose
                         (%state-effects-power
                          (%state-effects-compose
                           front (%state-region-effects (or (%repeat-block-back block) ()) cache))
                          (- count 1))
                         front))])
        (hash-table-set! cache block effects)
        effects)))

(define (%state-optimize-rhythm obj key state target?)
  (if (sxmml-ir-relative-setting? obj)
    (values (fold (^[slot st]
                    (if-let1 val (slot-ref obj slot)
                      (let* ([k (cons key slot)] [known (assoc k st)])
                        (if known (%state-set st k (+ (cdr known) val)) st))
                      st))
                  state %rhythm-slots)
            obj)
    (let ([optimizable? (or (not target?) (target? obj))])
      (let loop ([slots %rhythm-slots] [st state] [kept '()] [removed? #f])
        (if (null? slots)
          (cond [(not removed?) (values st obj)]
                [(null? kept) (values st #f)]
                [else
                 (let1 pruned (%ir-copy-except obj %rhythm-slots)
                   (for-each (^[s] (slot-set! pruned s #f)) %rhythm-slots)
                   (for-each (^[kv] (slot-set! pruned (car kv) (cdr kv))) kept)
                   (values st pruned))])
          (let* ([slot (car slots)] [val (slot-ref obj slot)])
            (if (not val)
              (loop (cdr slots) st kept removed?)
              (let* ([k (cons key slot)] [known (assoc k st)])
                (if (and optimizable? known (equal? (cdr known) val))
                  (loop (cdr slots) st kept #t)
                  (loop (cdr slots) (%state-set st k val) (cons (cons slot val) kept) removed?))))))))))

(define (%state-optimize-repeat block state cache target?)
  (let* ([front (%repeat-block-front block)] [back (%repeat-block-back block)]
         [count (slot-ref (%repeat-block-end block) 'value)]
         [entry (if (= count 1)
                  state
                  (%state-join
                   state
                   (%state-effects-apply
                    state (%state-effects-compose (%state-region-effects front cache)
                                                  (%state-region-effects (or back ()) cache)))))])
    (receive (new-front middle) (%state-optimize-region front entry cache target?)
      (receive (new-back ignored)
          (if (and back (> count 1))
            (%state-optimize-region back middle cache target?)
            (values back middle))
        (values (%make-repeat-block (%repeat-block-start block) new-front
                                    (%repeat-block-break block) new-back (%repeat-block-end block))
                (%state-effects-apply state (%state-repeat-effects block cache)))))))

(define (%state-optimize-region items state cache target?)
  (let loop ([rest items] [state state] [result ()])
    (cond [(null? rest) (values (reverse! result) state)]
          [(%repeat-block? (car rest))
           (receive (block outgoing) (%state-optimize-repeat (car rest) state cache target?)
             (loop (cdr rest) outgoing (cons block result)))]
          [(is-a? (car rest) <sxmml-mml-loop>)
           (let1 entry (%state-join state (%state-effects-apply state (%state-region-effects (cdr rest) cache)))
             (receive (tail outgoing) (%state-optimize-region (cdr rest) entry cache target?)
               (values (reverse! result (cons (car rest) tail)) outgoing)))]
          [(%rhythm-clobber-volume-change? (car rest))
           (let* ([obj (car rest)]
                  [next (fold (^[slot st]
                                (if (slot-ref obj slot)
                                  (alist-delete (cons 'rhythm-volume slot) st equal?)
                                  st))
                              state %rhythm-slots)])
             (loop (cdr rest) next (cons obj result)))]
          [else
           (let* ([obj (car rest)] [key (%state-object-key obj)])
             (cond [(not key) (loop (cdr rest) state (cons obj result))]
                   [(%rhythm-setting? obj)
                    (receive (next kept) (%state-optimize-rhythm obj key state target?)
                      (loop (cdr rest) next (if kept (cons kept result) result)))]
                   [else
                    (let1 known (assoc key state)
                      (cond [(sxmml-ir-relative-setting? obj)
                             (loop (cdr rest)
                                   (if known (%state-set state key (+ (cdr known) (slot-ref obj 'value))) state)
                                   (cons obj result))]
                            [(and (or (not target?) (target? obj))
                                  known (equal? (cdr known) (slot-ref obj 'value)))
                             (loop (cdr rest) state result)]
                            [else
                             (loop (cdr rest) (%state-set state key (slot-ref obj 'value)) (cons obj result))]))]))])))

;; 隣り合う休符を音長の合計が等しい 1 つの休符へ結合した新しい IR 列を返す。
;; 新しい休符は後の休符を原型とし、`ticks` 以外のスロット状態を引き継ぐ。
(define (sxmml-ir-merge-rests ir)
  (reverse!
   (fold (^[obj result]
           (if (and (is-a? obj <sxmml-mml-rest>) (pair? result)
                    (is-a? (car result) <sxmml-mml-rest>))
             (let* ([ticks (+ (slot-ref obj 'ticks) (slot-ref (car result) 'ticks))]
                    [combined (%ir-copy-except obj '(ticks))])
               (slot-set! combined 'ticks ticks)
               (cons combined (cdr result)))
             (cons obj result)))
         () ir)))

;; 反復構造を考慮して各設定の状態を追跡し、既に有効な値を再指定する冗長な設定命令を取り除いた新しい IR 列を返す。
;; 開始時の値が不明な設定には初期値を仮定しない。`target?` で除去対象を絞り込める（`#f`・手続き以外は `<sxmml-value-error>`）。
(define (sxmml-ir-remove-redundant-settings ir :key (target? #f))
  (let1 pred (%target-predicate-check "target?" target?)
    (receive (items outgoing)
        (%state-optimize-region (%repeat-structure ir) () (make-hash-table eq-comparator) pred)
      (%repeat-flatten items ()))))

(define (%max-depth-check max-depth)
  (unless (and (exact-integer? max-depth) (not (negative? max-depth)))
    (errorf <sxmml-value-error> "invalid max-depth: ~s (expected a non-negative integer)" max-depth))
  max-depth)

;; 整列済みの IR 列 `ir` に現れる反復を `[`・`:`・`]` で圧縮した新しい IR 列を返す。
;; `expand-small` が真のときは展開長 256 以下の既存反復を展開して窓幅 1024 で探索する（偽は窓幅 256）。
;; `max-depth`（既定 32、非負整数）を超えるネストは圧縮前の深さに留める。
(define (sxmml-ir-compress-repeats ir :key (expand-small #f) (max-depth %repeat-depth-max))
  (%sxmml-optimize-repeat ir expand-small (%max-depth-check max-depth)))

;; `ir-lists` の各 IR 列へ `sxmml-ir-compress-repeats` を適用し、同じ順序のリストで返す。
;; `jobs`（正の正確な整数）で並列ワーカー数を指定できる。空列はそのまま残る。
(define (sxmml-ir-compress-repeats-batch ir-lists :key (jobs 1) (expand-small #f) (max-depth %repeat-depth-max))
  (let1 limit (%max-depth-check max-depth)
    (sxmml-run-compression-jobs
     (map (^[ir] (and (pair? ir) (cut sxmml-ir-compress-repeats ir :expand-small expand-small :max-depth limit)))
          ir-lists)
     jobs)))

;; 0 引数手続きまたは空トラックを表す `#f` のリスト `tasks` を、最大 `jobs`（正の正確な整数）並列で実行し、受付順の結果リストを返す。
;; `#f` の位置は空リストになる。ワーカー内の例外は結果回収時に再送出する。
(define (sxmml-run-compression-jobs tasks jobs)
  (define (result job)
    (cond [(not job) '()]
          [(eq? (job-status job) 'error) (raise (job-result job))]
          [else (job-result job)]))
  (unless (and (exact-integer? jobs) (positive? jobs))
    (error <sxmml-value-error> "jobs must be a positive integer"))
  (let1 workers (min jobs (count identity tasks))
    (if (<= workers 1)
      (map (^[task] (if task (task) '())) tasks)
      (let1 pool (make-thread-pool workers)
        ;; 受付順のジョブを残し、全ワーカーの終了後に同じ順で結果を読む。
        (map result
             (unwind-protect
                 (map (^[task] (and task (add-job! pool task))) tasks)
               (terminate-all! pool)))))))

;; 局所整理・状態追跡・休符結合を順に適用した新しい IR 列を返す（`-O 2` 相当）。
(define (sxmml-ir-optimize ir :key (local-target? #f) (state-target? #f))
  (sxmml-ir-merge-rests
   (sxmml-ir-remove-redundant-settings
    (sxmml-ir-optimize-local ir :target? local-target?)
    :target? state-target?)))

;; 基本最適化（`sxmml-ir-optimize`）の後に `expand-small #f` で反復圧縮を適用する（`-O 3` 相当）。
(define (sxmml-ir-optimize-with-repeats ir :key (max-depth %repeat-depth-max) (local-target? #f) (state-target? #f))
  (sxmml-ir-compress-repeats
   (sxmml-ir-optimize ir :local-target? local-target? :state-target? state-target?)
   :max-depth max-depth))

;; 基本最適化（`sxmml-ir-optimize`）の後に `expand-small #t` で小反復展開付き反復圧縮を適用する（`-O 4` 相当）。
(define (sxmml-ir-optimize-with-repeat-expansion ir :key (max-depth %repeat-depth-max) (local-target? #f) (state-target? #f))
  (sxmml-ir-compress-repeats
   (sxmml-ir-optimize ir :local-target? local-target? :state-target? state-target?)
   :expand-small #t :max-depth max-depth))

;;;
;;; 反復圧縮
;;;

;; 既存のリピートのブロック。front は : の前、back は : の後の要素のリストで、
;; : がなければ break と back は #f。要素はオブジェクトかブロック
(define-record-type <repeat-block>
  (%make-repeat-block start front break back end) %repeat-block?
  (start %repeat-block-start)
  (front %repeat-block-front)
  (break %repeat-block-break)
  (back %repeat-block-back)
  (end %repeat-block-end))

;; 平坦なオブジェクトのリストを、オブジェクトとブロックの要素のリストにする
(define (%repeat-structure lis)
  ;; rest の先頭から、] か終わりまでの要素を読む。(values 要素 : の後の要素 終わりの ] 残り)
  (define (body rest)
    (let loop ([rest rest] [items ()] [front #f] [break #f])
      (cond [(null? rest)
             (values (reverse! items) front break #f ())]
            [(is-a? (car rest) <sxmml-mml-repeat-end>)
             (values (reverse! items) front break (car rest) (cdr rest))]
            [(and (is-a? (car rest) <sxmml-mml-repeat-break>) (not break))
             (loop (cdr rest) () (reverse! items) (car rest))]
            [(is-a? (car rest) <sxmml-mml-repeat-start>)
             (receive (items* front* break* end rest*) (body (cdr rest))
               (unless end (error "MML terminated before repeat end"))
               (loop rest*
                     (cons (if break*
                             (%make-repeat-block (car rest) front* break* items* end)
                             (%make-repeat-block (car rest) items* #f #f end))
                           items)
                     front break))]
            [else
             (loop (cdr rest) (cons (car rest) items) front break)])))
  (receive (items front break end rest) (body lis)
    (when (or end break) (error "repeat end appeared before repeat start"))
    items))

;; %repeat-structure の逆。要素のリストを平坦なオブジェクトのリストにする
(define (%repeat-flatten items tail)
  (fold-right
   (^[i tail]
     (if (%repeat-block? i)
       (cons (%repeat-block-start i)
             (%repeat-flatten
              (%repeat-block-front i)
              (if (%repeat-block-break i)
                (cons (%repeat-block-break i)
                      (%repeat-flatten (%repeat-block-back i) (cons (%repeat-block-end i) tail)))
                (cons (%repeat-block-end i) tail))))
       (cons i tail)))
   tail items))

;; ブロックは (front back)^(r-1) front。展開した本文は各出現のセルの構築に再利用する。
(define (%repeat-expansion items tail :optional (expand? (constantly #t)))
  (define (expand block tail)
    (let ([n (slot-ref (%repeat-block-end block) 'value)]
          [front (%repeat-block-front block)]
          [back (%repeat-block-back block)])
      (cond [(not (expand? block))
             (cons (%make-repeat-block (%repeat-block-start block) (sequence front '())
                                       (%repeat-block-break block) (and back (sequence back '()))
                                       (%repeat-block-end block))
                   tail)]
            [(= n 1) (sequence front tail)]
            [else
             (let ([prefix (sequence front '())] [suffix (sequence (or back '()) '())])
               (let loop ([remaining (- n 1)] [result (fold-right cons tail prefix)])
                 (if (zero? remaining) result
                     (loop (- remaining 1) (fold-right cons (fold-right cons result suffix) prefix)))))])))
  (define (sequence xs tail)
    (fold-right (^[i tail] (if (%repeat-block? i) (expand i tail) (cons i tail))) tail xs))
  (sequence items tail))

(define (%repeat-class-accessors class)
  (map-to <vector>
          (^[slot] (class-slot-accessor class (slot-definition-name slot)))
          (class-slots class)))

(define (%optimizer-repeat-tree-compress elements weights settings)
  (sxmml-native-ir-compress elements weights settings))

;; 圧縮の上限と既定値。回数の上限 255 と入れ子の上限 32 は PMD の局所ループの範囲と
;; ネストの上限 (PMDMML.MAN §10-1)。展開すると周期が延びるので、展開するときは
;; 窓幅を広げる
(define %repeat-count-max 255)
(define %repeat-depth-max 32)
(define %repeat-window 256)
(define %repeat-expand-window 1024)
(define %repeat-expand-limit 256)

(define (%repeat-settings window)
  (let1 counts (iota (- %repeat-count-max 1) 2)
    (make-repeat-tree-settings (map (cut cons <> 4) counts) (map (cut cons <> 5) counts) #t window)))

;; 平坦なIR列を、反復で圧縮する。既存のリピートはひとまとめ（原子）にし、
;; その本文も同じように圧縮する。expand? なら、展開後の長さが %repeat-expand-limit
;; 以下の既存のリピートを先に展開し、窓幅 %repeat-expand-window で圧縮する
(define (%sxmml-optimize-repeat lis expand? :optional (max-depth %repeat-depth-max))
  (let1 items (%repeat-structure lis)
    (%repeat-compress (if expand? (%repeat-expand-small items %repeat-expand-limit) items)
                      0 (%repeat-settings (if expand? %repeat-expand-window %repeat-window))
                      #f max-depth)))

(define (%large-search-notifier notify)
  (^[count]
    (when (and notify (> count 3072))
      (notify count)
      (set! notify #f))))

;; 基本最適化と展開可能な有限反復の全展開を行ったうえで各区間の全幅で反復圧縮する（`-O 9` 相当）。
;; 入力に展開可能な有限反復がある場合は、先に展開してから基本最適化＋圧縮した結果と比較して短い方を返す（同数は基本最適化先行）。
;; `notify` が手続きのときは探索要素数が 3,072 を超えた最初の区間について 1 度だけ要素数を渡して呼ぶ。
(define (sxmml-ir-optimize-full-repeat ir :optional (notify #f) (max-depth %repeat-depth-max)
                                       (local-target? #f) (state-target? #f))
  ;; C側の実際の探索幅は区間長と設定値の小さい方。
  (define limit (%max-depth-check max-depth))
  (define local-pred (%target-predicate-check "local-target?" local-target?))
  (define state-pred (%target-predicate-check "state-target?" state-target?))
  (define settings (%repeat-settings (greatest-fixnum)))
  (define before-search (%large-search-notifier notify))
  (define (compress items) (%repeat-compress items 0 settings before-search limit))
  (define (optimize seq) (sxmml-ir-optimize seq :local-target? local-pred :state-target? state-pred))
  (define (expandable? block)
    (and (positive? (slot-ref (%repeat-block-end block) 'value))
         (not (%repeat-loop? block))
         (not (any (cut is-a? <> <sxmml-mml-repeat-break>) (or (%repeat-block-back block) '())))))
  (let* ([basic (%repeat-structure (optimize ir))]
         [first (compress (%repeat-expansion basic '() expandable?))])
    (if (not (any (cut is-a? <> <sxmml-mml-repeat-start>) ir))
      first
      (let* ([expanded? #f]
             [items (%repeat-expansion (%repeat-structure ir) '()
                      (^[block] (and (expandable? block) (begin (set! expanded? #t) #t))))])
        (if expanded?
          (let1 second (compress (%repeat-structure (optimize (%repeat-flatten items '()))))
            (if (< (length second) (length first)) second first))
          first)))))

;; 回数が 1 以上で、展開後の長さが limit 以下のブロックを、内側から順に展開する。
;; 展開した列は元のインスタンスを並べ、複製しない
(define (%repeat-expand-small items limit)
  (fold-right
   (^[i tail]
     (if (%repeat-block? i)
       (let1 b (%make-repeat-block (%repeat-block-start i)
                                  (%repeat-expand-small (%repeat-block-front i) limit)
                                  (%repeat-block-break i)
                                  (and-let1 back (%repeat-block-back i)
                                    (%repeat-expand-small back limit))
                                  (%repeat-block-end i))
         (if (and (>= (slot-ref (%repeat-block-end b) 'value) 1)
                  (not (%repeat-loop? b))
                  (not (any (cut is-a? <> <sxmml-mml-repeat-break>) (or (%repeat-block-back b) ())))
                  (<= (%repeat-expanded-length (list b)) limit))
           (%repeat-expansion (list b) tail)
           (cons b tail)))
       (cons i tail)))
   () items))

;; %repeat-expansion の長さ。入れ子の深いリピートでも展開せずに求める
(define (%repeat-expanded-length items)
  (fold (^[i total]
          (+ total
             (if (%repeat-block? i)
               (let ([r (slot-ref (%repeat-block-end i) 'value)]
                     [front (%repeat-expanded-length (%repeat-block-front i))]
                     [back (%repeat-expanded-length (or (%repeat-block-back i) ()))])
                 (+ (* (- r 1) (+ front back)) front))
               1)))
        0 items))

;; 要素のリスト items を圧縮した平坦なオブジェクトのリストを返す。depth は外側の
;; ブロックの深さ。L、L を含むブロック、ブロックの 2 個目以降の : の前後は別の区間として
;; 圧縮し、これらをループに入れない。& は音符の直後に置くので、音符と後に続く & を
;; 一つの要素（オブジェクトのリスト）にまとめ、間にループの境界を入れない
(define (%repeat-compress items depth settings :optional (before-search #f) (max-depth %repeat-depth-max))
  ;; ブロックは本文を圧縮した出力を持つ原子にする。(要素 . 出力)
  (define (atom i)
    (cons i (if (%repeat-block? i)
              `(,(%repeat-block-start i) ,@(%repeat-compress (%repeat-block-front i) (+ depth 1) settings before-search max-depth)
                ,@(if (%repeat-block-break i)
                    `(,(%repeat-block-break i)
                      ,@(%repeat-compress (%repeat-block-back i) (+ depth 1) settings before-search max-depth))
                    ())
                ,(%repeat-block-end i))
              (list i))))
  (define (segment atoms count)
    (if (zero? count)
      ()
      (let ([elements (make-vector count)] [outputs (make-vector count)] [weights (make-vector count)])
        (let fill ([rest atoms] [index (- count 1)])
          (unless (null? rest)
            (let* ([entry (car rest)] [group? (pair? (car entry))]
                   [element (if group? (reverse! (car entry)) (car entry))]
                   [output (if group? element (cdr entry))])
              (vector-set! elements index element)
              (vector-set! outputs index output)
              (vector-set! weights index (length output))
              (fill (cdr rest) (- index 1)))))
        (when before-search (before-search count))
        (receive (cost tree) (%optimizer-repeat-tree-compress elements weights settings)
          (let* ([compressed (%repeat-tree->ir tree outputs ())]
                 [compressed-depth (%repeat-depth compressed)])
            (if (> (+ depth compressed-depth) max-depth)
              (let1 raw (let loop ([index (- count 1)] [tail ()])
                          (if (< index 0) tail
                              (loop (- index 1) (fold-right cons tail (vector-ref outputs index)))))
                (if (> compressed-depth (%repeat-depth raw)) raw compressed))
              compressed))))))
  (define (barrier? element)
    (or (is-a? element <sxmml-mml-loop>) (is-a? element <sxmml-mml-repeat-break>)
        (and (%repeat-block? element) (%repeat-loop? element))))
  (let loop ([rest items] [atoms ()] [count 0] [result ()])
    (cond [(null? rest)
           (fold (^[part tail] (fold-right cons tail part)) () (cons (segment atoms count) result))]
          [(barrier? (car rest))
           (loop (cdr rest) () 0 (cons* (cdr (atom (car rest))) (segment atoms count) result))]
          [(and (is-a? (car rest) <sxmml-mml-tie>) (pair? atoms)
                (not (%repeat-block? (caar atoms))))
           (let1 group (cons (car rest) (if (pair? (caar atoms)) (caar atoms) (list (caar atoms))))
             (loop (cdr rest) (cons (cons group group) (cdr atoms)) count result))]
          [else (loop (cdr rest) (cons (atom (car rest)) atoms) (+ count 1) result)])))

;; ブロックの本文（入れ子を含む）に L があるか
(define (%repeat-loop? block)
  (define (loop? i)
    (if (%repeat-block? i) (%repeat-loop? i) (is-a? i <sxmml-mml-loop>)))
  (or (any loop? (%repeat-block-front block))
      (any loop? (or (%repeat-block-back block) ()))))

;; 圧縮木の葉を出力テンプレートに置き換え、tailの前へIRを構築する。
(define (%repeat-tree->ir tree outputs tail)
  (cond [(literal? tree) (fold-right cons tail (vector-ref outputs (literal-index tree)))]
        [(concat? tree) (%repeat-tree->ir (concat-left tree) outputs
                                         (%repeat-tree->ir (concat-right tree) outputs tail))]
        [(repeat? tree)
         (cons (make <sxmml-mml-repeat-start>)
               (%repeat-tree->ir (repeat-body tree) outputs
                                 (cons (make <sxmml-mml-repeat-end> :value (repeat-count tree)) tail)))]
        [(final? tree)
         (cons (make <sxmml-mml-repeat-start>)
               (%repeat-tree->ir
                (final-prefix tree) outputs
                (cons (make <sxmml-mml-repeat-break>)
                      (%repeat-tree->ir (final-suffix tree) outputs
                                        (cons (make <sxmml-mml-repeat-end> :value (final-count tree)) tail)))))]))

;; 平坦なオブジェクトのリストの、リピートの入れ子の最大の深さ
(define (%repeat-depth lis)
  (let loop ([rest lis] [depth 0] [deepest 0])
    (cond [(null? rest) deepest]
          [(is-a? (car rest) <sxmml-mml-repeat-start>) (loop (cdr rest) (+ depth 1) (max deepest (+ depth 1)))]
          [(is-a? (car rest) <sxmml-mml-repeat-end>) (loop (cdr rest) (- depth 1) deepest)]
          [else (loop (cdr rest) depth deepest)])))
