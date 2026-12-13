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

;;; 文脈を明示的に受け取り、設定の更新・音長の集計・IR生成を行う。

(define-module sxmml.command
  (use sxmml.classes)
  (export sxmml-command-default-length-set! sxmml-command-octave-set!
          sxmml-command-octave-shift! sxmml-command-note-transpose-set!
          sxmml-command-volume-up sxmml-command-volume-down
          sxmml-command-note! sxmml-command-rest! sxmml-command-portamento!
          sxmml-command-loop! sxmml-command-rhythm-on!
          sxmml-command-repeat-start! sxmml-command-repeat-break! sxmml-command-repeat-end!
          sxmml-command-note-pitch sxmml-command-note-length->ticks))
(select-module sxmml.command)

;; `ctx` の `default-length` スロットを `denominator` に更新し、`#f` を返す。
;; `denominator` が `0` の場合は `<sxmml-value-error>` を送出する。
(define (sxmml-command-default-length-set! ctx denominator)
  (%check-note-length denominator)
  (slot-set! ctx 'default-length denominator)
  #f)

;; `ctx` の `current-octave` スロットを `octave` に更新し、`#f` を返す。
(define (sxmml-command-octave-set! ctx octave)
  (slot-set! ctx 'current-octave octave)
  #f)

;; `ctx` の `current-octave` スロットへオクターブ単位の差分 `delta` を加算し、`#f` を返す。
(define (sxmml-command-octave-shift! ctx delta)
  (slot-set! ctx 'current-octave (+ (slot-ref ctx 'current-octave) delta))
  #f)

;; `K$` に相当する `ctx` の `current-transpose` スロットを半音単位の `semitones` に設定し、`#f` を返す。
(define (sxmml-command-note-transpose-set! ctx semitones)
  (slot-set! ctx 'current-transpose semitones)
  #f)

;; `ctx` の `volume-delta` を `value` に持つ `<sxmml-mml-volume-change>` を返す。`ctx` は変更しない。
(define (sxmml-command-volume-up ctx)
  (make <sxmml-mml-volume-change> :value (slot-ref ctx 'volume-delta)))

;; `ctx` の `volume-delta` の符号を反転した値を `value` に持つ `<sxmml-mml-volume-change>` を返す。`ctx` は変更しない。
(define (sxmml-command-volume-down ctx)
  (make <sxmml-mml-volume-change> :value (- (slot-ref ctx 'volume-delta))))

(define (%record-ticks! ctx ticks)
  (let1 current (car (slot-ref ctx 'current-ticks))
    (set-car! current (+ (car current) ticks)))
  (hash-table-update! (slot-ref ctx 'ticks-statistics) ticks (cut + 1 <>) 0))

;; tick を記録し、`value` に `pitch`、`ticks` に `ticks` を持つ `<sxmml-mml-note>` を返す。
(define (sxmml-command-note! ctx pitch ticks)
  (%record-ticks! ctx ticks)
  (make <sxmml-mml-note> :value pitch :ticks ticks))

;; tick を記録し、`value` が `#f`、`ticks` に `ticks` を持つ `<sxmml-mml-rest>` を返す。
(define (sxmml-command-rest! ctx ticks)
  (%record-ticks! ctx ticks)
  (make <sxmml-mml-rest> :value #f :ticks ticks))

;; tick を記録し、`value` に `(start-pitch . end-pitch)`、`ticks` に `ticks` を持つ `<sxmml-mml-portamento>` を返す。
(define (sxmml-command-portamento! ctx start-pitch end-pitch ticks)
  (%record-ticks! ctx ticks)
  (make <sxmml-mml-portamento> :value (cons start-pitch end-pitch) :ticks ticks))

;; `loop-exists` を `#t` にし、`current-ticks` 先頭ペアの `cdr` へ現在累計 tick を記録して `<sxmml-mml-loop>` を返す。
;; 反復の内側または同一トラック内の 2 回目以降は `<sxmml-value-error>` を送出する。
(define (sxmml-command-loop! ctx)
  (unless (null? (slot-ref ctx 'repeat-stack))
    (error <sxmml-value-error> "loop command cannot be used inside repeats"))
  (when (slot-ref ctx 'loop-exists)
    (error <sxmml-value-error> "loop command can be used only once in a track"))
  (slot-set! ctx 'loop-exists #t)
  (let1 current (car (slot-ref ctx 'current-ticks))
    (set-cdr! current (car current)))
  (make <sxmml-mml-loop>))

;; tick を記録し、指定楽器スロットを `#t` に設定した `<sxmml-rhythm-emit>` を返す。
;; `instruments` は `bass`・`snare`・`tom`・`cymbal`・`hihat`・`rimshot` のシンボルリスト。
(define (sxmml-command-rhythm-on! ctx instruments ticks)
  (let1 args (fold (^[instrument rest]
                     (cons* (make-keyword instrument) #t rest))
                   () instruments)
    (%record-ticks! ctx ticks)
    (apply make <sxmml-rhythm-emit> :value #t :ticks ticks args)))

;; `repeat-stack` へ `#f`、`current-ticks` へ `(0 . 0)` を積み、`<sxmml-mml-repeat-start>` を返す。
(define (sxmml-command-repeat-start! ctx)
  (slot-push! ctx 'repeat-stack #f)
  (slot-push! ctx 'current-ticks (cons 0 0))
  (make <sxmml-mml-repeat-start>))

;; 反復脱出位置の tick を記録し、`repeat-stack` 先頭へ現在の `(default-length current-octave current-transpose)` を保存して
;; `<sxmml-mml-repeat-break>` を返す。反復外または同一反復内の 2 回目以降は `<sxmml-value-error>` を送出する。
(define (sxmml-command-repeat-break! ctx)
  (let1 stack (slot-ref ctx 'repeat-stack)
    (cond [(null? stack)
           (error <sxmml-value-error> "break command cannot be used outside of repeats")]
          [(car stack)
           (error <sxmml-value-error> "break command can be used only once in a repeat")])
    (let1 current (car (slot-ref ctx 'current-ticks))
      (set-cdr! current (car current)))
    (set-car! stack (list (slot-ref ctx 'default-length)
                          (slot-ref ctx 'current-octave)
                          (slot-ref ctx 'current-transpose)))
    (make <sxmml-mml-repeat-break>)))

;; 反復を終了して tick を親累計へ加算し（脱出があれば復元状態も戻す）、`value` に `count` を持つ `<sxmml-mml-repeat-end>` を返す。
;; 対応する反復開始がない場合、または `count` が正の正確な整数でない場合は `<sxmml-value-error>` を送出する。
(define (sxmml-command-repeat-end! ctx count)
  (when (null? (slot-ref ctx 'repeat-stack))
    (error <sxmml-value-error> "repeat end appeared before repeat start"))
  (unless (and (exact-integer? count) (positive? count))
    (errorf <sxmml-value-error> "invalid repeat count: ~s (expected a positive exact integer)" count))
  (let* ([settings (slot-pop! ctx 'repeat-stack)]
         [repeat-ticks (slot-pop! ctx 'current-ticks)]
         [current (car (slot-ref ctx 'current-ticks))]
         [ticks (- (* (car repeat-ticks) count)
                   (if settings (- (car repeat-ticks) (cdr repeat-ticks)) 0))])
    (set-car! current (+ (car current) ticks))
    (when settings
      (slot-set! ctx 'default-length (car settings))
      (slot-set! ctx 'current-octave (cadr settings))
      (slot-set! ctx 'current-transpose (caddr settings)))
    (make <sxmml-mml-repeat-end> :value count)))

;; `current-octave * 12 + pitch-class + accidental + current-transpose` を計算して返す。`ctx` は変更しない。
(define (sxmml-command-note-pitch ctx pitch-class accidental)
  (+ (* (slot-ref ctx 'current-octave) 12) pitch-class accidental
     (slot-ref ctx 'current-transpose)))

(define (%check-note-length denominator)
  (when (eqv? denominator 0)
    (error <sxmml-value-error> "invalid note length: 0 (expected an integer >= 1)")))

;; 分解能 `resolution`、分母 `denominator`（`#f` は `ctx` の `default-length`）、付点数 `dots` から音長（tick 数）を計算して返す。
;; 分母が `0` または付点計算で 2 で割り切れなくなった場合は `<sxmml-value-error>` を送出する。`ctx` は変更しない。
(define (sxmml-command-note-length->ticks ctx resolution denominator dots)
  (let* ([length (or denominator (slot-ref ctx 'default-length))]
         [base (begin (%check-note-length length) (/ (* resolution 4) length))])
    (let loop ([value base]
               [extra base]
               [remaining dots])
      (cond [(zero? remaining) value]
            [(not (logbit? 0 extra))
             (let1 half (ash extra -1)
               (loop (+ value half) half (- remaining 1)))]
            [else (error <sxmml-value-error> "number of dots exceeded resolution range")]))))
