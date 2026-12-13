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

(define-module sxmml.util
  (use sxmml.environment)
  (use sxmml.classes)
  (export sxmml-bpm->timer-b))
(select-module sxmml.util)

;; 正の BPM `bpm` と解像度 `res` から PMD 用の Timer B 値を計算して返す。
;; `res` を省略するか `#f` にした場合は、現在の環境の `sxmml-resolution-get` を使用する。環境は変更しない。
;;
;; 計算式は `floor(256 - 208000 / (bpm * res))` である。
;; 算出結果が 0～255 の範囲外になった場合は `<sxmml-value-error>` を送出する。
;; ゼロ除算や非数値引数など Gauche の演算エラーは捕捉せずそのまま送出する。
(define (sxmml-bpm->timer-b bpm :optional (res #f))
  (let1 timerb (floor (- 256 (/ 208000 (* bpm (or res (sxmml-resolution-get))))))
    (when (or (< timerb 0)
              (> timerb 255))
      (errorf <sxmml-value-error> "invalid calculated Timer-B: ~s (from BPM ~s; expected an integer from 0 to 255)" timerb bpm))
    timerb))
