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

(define-module sxmml.processor
  (use util.match)
  (use text.tree)
  (use sxmml.classes)
  (use sxmml.command)
  (use sxmml.environment)
  (use sxmml.compiler)
  (use sxmml.form)
  (export mml-repeat mml-echo mml-delay
          ))
(select-module sxmml.processor)

;;;
;;; 構文
;;;

;; トラック名の指定として受け付けるか。空のリストは受け付けない
(define (%track-spec? x)
  (not (null? x)))

;; トラック名一つか、トラック名のリストを、トラック名のリストにする
(define (%track->track-list track)
  (if (list? track) track (list track)))

(define (%processor-track-name-check form macro-name track)
  (unless (identifier? track)
    (sxmml-form-error form "invalid ~a track name: ~s (expected a symbol)"
                     macro-name (unwrap-syntax track))))

;; `(mml-repeat track times (body1 ...) [(body2 ...) [(body3 ...)]])` — 1 つ以上のトラックに反復の開始・脱出・終了を挟む公開マクロ。
;; 1 本文形は開始と終了、2 本文形は間に脱出を置き、3 本文形は終了後に第 3 本文を置く（複数トラックでは第 3 本文先頭に脱出対象トラックを指定）。
;; 回数式 `times` は最後の反復本文の後に 1 度評価して全対象トラックで共有する。形式・トラック名違反は `<sxmml-form-syntax-error>`。
(define-syntax mml-repeat
  (er-macro-transformer
    (^[form rename id=?]
      ;; 各トラックの文脈で共通コマンドを実行し、IRを登録する。
      (define (build-registration tracks command check? . args)
        (map (^[t]
               (when check? (%processor-track-name-check form "mml-repeat" t))
               (sxmml-form-wrap form rename
                     (quasirename rename
                       `(%repeat-command-register! ',t ,(rename command) ,@args))))
             tracks))
      ;; 脱出位置は breaks のトラックに置く。breaks が空なら置かない
      (define (expand tracks times body1 breaks body2 body3)
        (let* ([starts (build-registration tracks 'sxmml-command-repeat-start! #t)]
               [breaks (build-registration breaks 'sxmml-command-repeat-break! #t)])
          (quasirename rename
            `(begin
               ,@starts
               ,@body1
               ,@breaks
               ,@body2
               ,(quasirename rename
                  `(let ([count ,(sxmml-form-wrap form rename times)])
                     ,@(build-registration tracks 'sxmml-command-repeat-end! #f (rename 'count))))
               ,@body3))))
      (match form
        ;; 第1書式
        [(_ (? %track-spec? track) times (body ...))
         (expand (%track->track-list track) times body () () ())]
        ;; 第2書式
        [(_ (? %track-spec? track) times (body1 ...) (body2 ...))
         (let1 tracks (%track->track-list track)
           (expand tracks times body1 tracks body2 ()))]
        ;; 第3書式
        [(_ (track ..1) times (body1 ...) (body2 ...) ((break ...) body3 ...))
         (expand track times body1 break body2 body3)]
        [(_ (track ..1) times (body1 ...) (body2 ...) (break body3 ...))
         (expand track times body1 (list break) body2 body3)]
        [(_ (? %track-spec? track) times (body1 ...) (body2 ...) (body3 ...))
         (expand (list track) times body1 (list track) body2 body3)]
        [_ (sxmml-form-error form "invalid mml-repeat form: expected (mml-repeat track count (body1 ...) [(body2 ...) [(body3 ...)]])")]))))

;; 文字列のコンパイルと同じトラック文脈を付け、生成したIRだけを登録する。
(define (%repeat-command-register! track command . args)
  (let* ([ctx (sxmml-track-get track)]
         [context (make-condition <sxmml-track-context> 'track-name track)])
    (guard (e [(sxmml-error? e) (raise (sxmml-error-with-context e context))])
      (unless ctx
        (errorf <sxmml-reference-error> "undefined track: ~a" track))
      (sxmml-ir-register! (list (apply command ctx args)) track))))

;; 加工マクロ macro の値 name を検査する。誤りは、マクロと値の名前を示すエラーとする
(define (%processor-value-check macro name value ok? expected)
  (unless (ok? value)
    (errorf <sxmml-value-error> "invalid ~a value: ~a is ~s (expected ~a)" macro name value expected)))

(define (%positive-integer? x)
  (and (exact-integer? x) (positive? x)))


;;;
;;; エコー・ディレイ
;;;

;; 原型の実クラスと `ticks` 以外の `:instance` スロット（未束縛状態を含む）を浅く保った複製を作る。
(define (%ir-copy-with-ticks obj ticks)
  (let* ([cls (class-of obj)]
         [copy (allocate-instance cls '())])
    (dolist [s (class-slots cls)]
      (when (eq? (slot-definition-allocation s) :instance)
        (let1 name (slot-definition-name s)
          (when (and (not (eq? name 'ticks))
                     (slot-bound? obj name))
            (slot-set! copy name (slot-ref obj name))))))
    (slot-set! copy 'ticks ticks)
    copy))

(define (%ir-self-echo ir fir vol rep)
  (define (build-vol val)
    (make <sxmml-mml-volume-change> :value val))
  (define (build-prev nn t)
    (make <sxmml-mml-note> :value nn :ticks t))
  (define (push-restore vol? acc)
    (if vol? (cons (build-vol (- vol)) acc) acc))
  (define (self-echo obj prev)
    (let* ([t (slot-ref obj 'ticks)]
           [len (ash t -1)])
      (list (%ir-copy-with-ticks obj len) (build-vol vol) (build-prev prev (- t len)))))
  (define (rest-echo obj prev)
    (let* ([t (slot-ref obj 'ticks)]
           [len (ash t -1)])
      (list (build-vol rep) (build-prev prev len) (%ir-copy-with-ticks obj (- t len))
            (build-vol (- (+ vol rep))))))
  (define (first-note-number-find)
    (if-let1 note (find (cut is-a? <> <sxmml-mml-note>)
                        (sxmml-compile-mml! fir (make <sxmml-mml-context>)))
      (slot-ref note 'value)
      (errorf <sxmml-value-error> "invalid mml-echo first note: ~s (expected MML containing a note)" fir)))
  (%processor-value-check "mml-echo" "voldown" vol exact-integer? "an integer")
  (%processor-value-check "mml-echo" "restdown" rep exact-integer? "an integer")
  ;; 複数呼び出しをまたぐ反復断片も受理できるよう、反復木へ変換せず 1 パスで走査する。
  ;; 反復境界（[・:・]）では常に通常音量（vol? = #f）へ戻し、rstack で各段の脱出音高を保つ。
  ;; 休符は直前が音符（vol? = #t）のときだけ加工し、通常音量時の休符はそのまま残して音量ドリフトを防ぐ。
  (let loop ([rest ir]
             [prev (first-note-number-find)]
             [vol? #f]
             [rstack '()]
             [acc '()])
    (if (null? rest)
      (reverse! (push-restore vol? acc))
      (let1 obj (car rest)
        (cond [(is-a? obj <sxmml-mml-rest>)
               (loop (cdr rest) prev #f rstack
                     (if vol? (fold cons acc (rest-echo obj prev)) (cons obj acc)))]
              [(is-a? obj <sxmml-mml-note>)
               (loop (cdr rest) (slot-ref obj 'value) #t rstack
                     (fold cons (push-restore vol? acc) (self-echo obj prev)))]
              [(is-a? obj <sxmml-mml-repeat-start>)
               (loop (cdr rest) prev #f (cons #f rstack) (cons obj (push-restore vol? acc)))]
              [(is-a? obj <sxmml-mml-repeat-break>)
               (loop (cdr rest) prev #f
                     (if (pair? rstack) (cons (or (car rstack) prev) (cdr rstack)) rstack)
                     (cons obj (push-restore vol? acc)))]
              [(is-a? obj <sxmml-mml-repeat-end>)
               (loop (cdr rest)
                     (if (pair? rstack) (or (car rstack) prev) prev)
                     #f
                     (if (pair? rstack) (cdr rstack) rstack)
                     (cons obj (push-restore vol? acc)))]
              [else
               (loop (cdr rest) prev vol? rstack (cons obj acc))])))))

;; `(mml-echo track (firstnote voldown restdown) body ...)` — 単一トラックの MML に自己エコー加工を施して登録する公開マクロ。
;; `firstnote`・`voldown`・`restdown` を実行時に評価し、コンパイル結果へ非破壊でエコー加工を適用する。
;; 形式・トラック名違反は `<sxmml-form-syntax-error>`、値違反は `<sxmml-value-error>`、未登録トラックは `<sxmml-reference-error>`。
(define-syntax mml-echo
  (er-macro-transformer
    (^[form rename id=?]
      (match form
        [(_ track (firstnote voldown restdown) body ...)
         (%processor-track-name-check form "mml-echo" track)
         (sxmml-form-wrap form rename
           (quasirename rename
             `(sxmml-ir-register!
               (%ir-self-echo (sxmml-compile-track-mml ',track (write-to-string (list ,@body) write-tree))
                              ,firstnote ,voldown ,restdown)
               ',track)))]
        [_ (sxmml-form-error form "invalid mml-echo form: expected (mml-echo track (firstnote voldown restdown) body ...)")]))))


(define (%ir-self-delay ir tick vol rep)
  (define (build-vol val)
    (make <sxmml-mml-volume-change> :value val))
  (define (build-prev nn t)
    (make <sxmml-mml-note> :value nn :ticks t))
  ;; 休符を先頭 tick と減衰反復音へ展開し、逆順の累積列 acc へ直接積む。
  (define (push-self-delay obj prev acc)
    (let1 orig-tick (slot-ref obj 'ticks)
      (if (>= tick orig-tick)
        (cons obj acc)
        (let loop ([rem (- orig-tick tick)]
                   [total-vol vol]
                   [acc (cons* (build-vol vol)
                               (%ir-copy-with-ticks obj tick)
                               acc)])
          (if (<= rem 0)
            (cons (build-vol (- total-vol)) acc)
            (loop (- rem tick)
                  (+ total-vol rep)
                  (cons* (build-vol rep)
                         (build-prev prev (min rem tick))
                         acc)))))))
  (%processor-value-check "mml-delay" "ticks" tick %positive-integer? "a positive integer")
  (%processor-value-check "mml-delay" "voldown" vol exact-integer? "an integer")
  (%processor-value-check "mml-delay" "restdown" rep exact-integer? "an integer")
  (let loop ([rest ir] [prev #f] [acc '()])
    (if (null? rest)
      (reverse! acc)
      (let1 obj (car rest)
        (cond [(and prev (is-a? obj <sxmml-mml-rest>))
               (loop (cdr rest) #f (push-self-delay obj prev acc))]
              [(is-a? obj <sxmml-mml-rest>)
               (loop (cdr rest) #f (cons obj acc))]
              [(is-a? obj <sxmml-mml-note>)
               (loop (cdr rest) (slot-ref obj 'value) (cons obj acc))]
              [else
               (loop (cdr rest) prev (cons obj acc))])))))

;; `(mml-delay track (ticks voldown restdown) body ...)` — 1 つ以上のトラックの MML にディレイ加工を施して登録する公開マクロ。
;; `ticks`・`voldown`・`restdown` と `body ...` をそれぞれ 1 度だけ評価して共有し、指定トラック順にコンパイル・加工・登録する。
;; 形式・トラック名違反は `<sxmml-form-syntax-error>`、値違反は `<sxmml-value-error>`、未登録トラックは `<sxmml-reference-error>`。
(define-syntax mml-delay
  (er-macro-transformer
    (^[form rename id=?]
      (define (build-registration track)
        (%processor-track-name-check form "mml-delay" track)
        (quasirename rename
          `(sxmml-ir-register!
            (%ir-self-delay (sxmml-compile-track-mml ',track text)
                            ticks voldown restdown)
            ',track)))
      (match form
        [(_ (? %track-spec? track) (ticks voldown restdown) body ...)
         (let1 registrations (map build-registration (%track->track-list track))
           (sxmml-form-wrap form rename
             (quasirename rename
               `(let ([ticks ,ticks] [voldown ,voldown] [restdown ,restdown]
                      [text (write-to-string (list ,@body) write-tree)])
                  ,@registrations))))]
        [_ (sxmml-form-error form "invalid mml-delay form: expected (mml-delay track (ticks voldown restdown) body ...)")]))))
