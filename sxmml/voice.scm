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

(define-module sxmml.voice
  (use util.match)
  (use sxmml.classes)
  (use sxmml.environment)
  (use sxmml.form)
  (export define-opn-voice sxmml-opn-voice-set!
          sxmml-voice-set! sxmml-voice-table-find
          define-opm-voice sxmml-opm-voice-set! define-pcm-voice sxmml-pcm-voice-set!
          define-waveform sxmml-waveform-set!
          sxmml-opmn-operator-zip))
(select-module sxmml.voice)

;;;
;;; 音色・波形
;;;

;; 4 つの演算子値列 `op1`・`op2`・`op3`・`op4` から、スロット 1・3・2・4 の順で同位置の要素を交互に並べ、
;; 末尾に `afb` を加えた新しいリストを返す。4 列の長さが揃っていることを前提とする。
(define (sxmml-opmn-operator-zip op1 op2 op3 op4 afb)
  (reverse!
   (cons afb
         (fold (^(v1 v2 v3 v4 r)
                 (cons* v4 v3 v2 v1 r))
               () op1 op3 op2 op4))))

(define (%4op-voice-shape form id openum)
  (match form
    [(ar dr sr rr sl tl ks ml dt dt2 seg am)
     form]
    [(ar dr sr rr sl tl ks ml dt seg am)
     (%4op-voice-shape (list ar dr sr rr sl tl ks ml dt 0 seg am) id openum)]
    [(ar dr sr rr sl tl ks ml dt am)
     (%4op-voice-shape (list ar dr sr rr sl tl ks ml dt 0 0 am) id openum)]
    [(ar dr sr rr sl tl ks ml dt)
     (%4op-voice-shape (list ar dr sr rr sl tl ks ml dt 0 0 0) id openum)]
    [else
     (errorf <sxmml-value-error> "invalid voice @~a operator(~a): ~s (expected a list of 9 to 12 values)" id openum form)]))

(define %voice-alfb-ranges '((AL 0 7) (FB 0 7)))
(define %voice-operator-ranges
  '((AR 0 31) (DR 0 31) (SR 0 31) (RR 0 15) (SL 0 15) (TL 0 127)
    (KS 0 3) (ML 0 15) (DT -3 7) (DT2 0 3) (SEG 0 15) (AM 0 1)))

;; OPN 音色を検査・正規化し、新しい `<sxmml-opn-voice>` を現在の環境の `opn` 表へ登録・置換する。
;; `alfb` は 2 要素、各演算子 `op1`～`op4` は 9～12 要素（省略項目は `0` で 12 要素へ補完）を要求し、
;; 範囲検査後に負の `DT`（−1～−3）を 5～7 へ正規化する。違反時は `<sxmml-value-error>`。
(define (sxmml-opn-voice-set! id alfb op1 op2 op3 op4)
  (unless (symbol? id)
    (errorf <sxmml-value-error> "invalid voice id: ~s (expected a symbol)" id))
  (unless (%voice-alfb-form? alfb)
    (errorf <sxmml-value-error> "invalid voice @~a al/fb: ~s (expected a list of 2 values)" id alfb))
  (for-each (^[op openum]
              (unless (%voice-operator-form? op)
                (errorf <sxmml-value-error> "invalid voice @~a operator(~a): ~s (expected a list of 9 to 12 values)" id openum op)))
            (list op1 op2 op3 op4) '(1 2 3 4))
  (let* ([ops (map (cut %4op-voice-shape <> id <>) (list op1 op2 op3 op4) '(1 2 3 4))]
         [checked-alfb (%voice-values-check alfb %voice-alfb-ranges id #f)]
         [checked-ops (map (^[op openum]
                             (%voice-values-check op %voice-operator-ranges id #"operator(~openum)"))
                           ops '(1 2 3 4))])
    (sxmml-voice-set! 'opn
                    (make <sxmml-opn-voice> :id id :value (cons checked-alfb checked-ops)))))

(define (%voice-values-check values ranges id place)
  (map (^[v range]
         (match range
           [(name low high)
            (unless (and (exact-integer? v) (<= low v high))
              (errorf <sxmml-value-error>
                      "invalid voice @~a~a ~a: ~s (expected an integer from ~a to ~a)"
                      id (if place (format #f " ~a" place) "") name v low high))
            (if (and (eq? name 'DT) (negative? v)) (+ 4 (abs v)) v)]))
       values ranges))

;; 音色の枠の要素の数の規則。マクロの展開時と、登録の手続きの両方で使う
(define (%voice-alfb-form? x)
  (and (list? x) (= (length x) 2)))
(define (%voice-operator-form? x)
  (and (list? x) (<= 9 (length x) 12)))

;; `(define-opn-voice id (al fb) op1 op2 op3 op4)` — OPN 音色を登録する公開マクロ。
;; 展開時に枠の個数・要素数と `id` を検査し、各枠の要素を式として評価する `(list ...)` へ展開して `sxmml-opn-voice-set!` を呼ぶ。
;; 構文・枠・名前違反は `<sxmml-form-syntax-error>`、実行時の値違反はフォーム位置付き `<sxmml-value-error>`。
(define-syntax define-opn-voice
  (er-macro-transformer
    (^[form rename id=?]
      (define (form-error)
        (sxmml-form-error form "invalid define-opn-voice form: expected (define-opn-voice id (al fb) op1 op2 op3 op4)"))
      (match form
        [(_ id alfb . ops)
         (unless (and (list? ops) (= (length ops) 4) (every list? (cons alfb ops)))
           (form-error))
         (unless (%voice-alfb-form? alfb)
           (sxmml-form-error form "invalid voice @~a al/fb: ~s (expected a list of 2 values)" (unwrap-syntax id) alfb))
         (for-each (^[op openum]
                     (unless (%voice-operator-form? op)
                       (sxmml-form-error form "invalid voice @~a operator(~a): ~s (expected a list of 9 to 12 values)" (unwrap-syntax id) openum op)))
                   ops '(1 2 3 4))
         (let1 idsym (sxmml-form-name->symbol form "define-opn-voice" id)
           (sxmml-form-wrap form rename
             (quasirename rename
               `(sxmml-opn-voice-set! ',idsym (list ,@alfb)
                                      ,@(map (^[op] (cons (rename 'list) op)) ops)))))]
        [_ (form-error)]))))

;; 環境オブジェクト `env` の `voice` スロットから、種類シンボル `kind` に対応するハッシュ表を返す。
;; 該当する種類の表が未登録の場合は表を作成せず `#f` を返す。
(define (sxmml-voice-table-find env kind)
  (hash-table-get (slot-ref env 'voice) kind #f))

;; 現在の登録環境の `voice` 表に、種類シンボル `kind`・名前 `id` 別で `<sxmml-voice>` オブジェクト `voice` を登録・上書きする。
;; `kind` や `voice` の型違反、`id` スロットがシンボルでない場合は `<sxmml-value-error>` を送出する。
(define (sxmml-voice-set! kind voice)
  (unless (symbol? kind)
    (errorf <sxmml-value-error> "invalid voice kind: ~s (expected a symbol)" kind))
  (unless (is-a? voice <sxmml-voice>)
    (errorf <sxmml-value-error> "invalid voice definition: ~s" voice))
  (let1 id (slot-ref voice 'id)
    (unless (symbol? id)
      (errorf <sxmml-value-error> "invalid voice id: ~s (expected a symbol)" id))
    (let* ([tables (slot-ref (sxmml-environment) 'voice)]
           [voices (or (hash-table-get tables kind #f)
                       (let1 ht (make-hash-table eq-comparator)
                         (hash-table-put! tables kind ht)
                         ht))])
      (hash-table-put! voices id voice))))

;; PCM 音色の参照値 `value` を持つ `<sxmml-voice>` を現在の環境の `pcm` 表へ登録・置換する。
;; `value` の型は登録時には制限せず、各バックエンドが参照時に検査する。
(define (sxmml-pcm-voice-set! id value)
  (sxmml-voice-set! 'pcm (make <sxmml-voice> :id id :value value)))

;; OPM 音色を検査・正規化し、新しい `<sxmml-opm-voice>` を現在の環境の `opm` 表へ登録・置換する。
;; `alfb` は 2 要素、各演算子 `op1`～`op4` は 11 要素 `(ar dr sr rr sl tl ks ml dt dt2 am)` を要求し、`seg = 0` を補って範囲検査と `DT` 正規化を行う。
;; 違反時は `<sxmml-value-error>`。
(define (sxmml-opm-voice-set! id alfb op1 op2 op3 op4)
  (define (operator op index)
    (match op
      [(ar dr sr rr sl tl ks ml dt dt2 am)
       (%voice-values-check (list ar dr sr rr sl tl ks ml dt dt2 0 am)
                            %voice-operator-ranges id #"operator(~index)")]
      [_ (errorf <sxmml-value-error> "invalid voice @~a operator(~a): ~s (expected a list of 11 values)"
                 id index op)]))
  (unless (%voice-alfb-form? alfb)
    (errorf <sxmml-value-error> "invalid voice @~a al/fb: ~s (expected a list of 2 values)" id alfb))
  (sxmml-voice-set! 'opm
    (make <sxmml-opm-voice> :id id
          :value (cons (%voice-values-check alfb %voice-alfb-ranges id #f)
                       (map operator (list op1 op2 op3 op4) '(1 2 3 4))))))

;; `(define-opm-voice id alfb op1 op2 op3 op4)` — OPM 音色を登録する公開マクロ。
;; `id` を正規化し、`alfb`・`op1`～`op4` をリストを返す Scheme 式としてそのまま `sxmml-opm-voice-set!` へ渡す。
;; 引数個数・名前違反は `<sxmml-form-syntax-error>`。
(define-syntax define-opm-voice
  (er-macro-transformer
   (^[form rename id=?]
     (match form
       [(_ id af op1 op2 op3 op4)
        (let1 name (sxmml-form-name->symbol form "define-opm-voice" id)
          (sxmml-form-wrap form rename
            (quasirename rename `(sxmml-opm-voice-set! ',name ,af ,op1 ,op2 ,op3 ,op4))))]
       [_ (sxmml-form-error form "invalid define-opm-voice form: expected id al/fb and four operators")]))))

;; `(define-pcm-voice id value)` — PCM 音色を登録する公開マクロ。
;; `id` を正規化し、`value` 式を評価して `sxmml-pcm-voice-set!` へ渡す。引数個数・名前違反は `<sxmml-form-syntax-error>`。
(define-syntax define-pcm-voice
  (er-macro-transformer
   (^[form rename id=?]
     (match form
       [(_ id value)
        (let1 name (sxmml-form-name->symbol form "define-pcm-voice" id)
          (sxmml-form-wrap form rename
            (quasirename rename `(sxmml-pcm-voice-set! ',name ,value))))]
       [_ (sxmml-form-error form "invalid define-pcm-voice form: expected id and value")]))))

;; シンボル `id` の波形メモリ定義（`<sxmml-voice>`）をプロパーリスト `samples` で現在の環境の `waveform` 表へ登録・置換する。
;; `samples` がプロパーリストでない場合は `<sxmml-value-error>`。サンプル数や振幅範囲はバックエンド出力時に検査する。
(define (sxmml-waveform-set! id samples)
  (unless (list? samples)
    (errorf <sxmml-value-error> "invalid waveform ~s: expected a proper list" id))
  (sxmml-voice-set! 'waveform (make <sxmml-voice> :id id :value samples)))

;; `(define-waveform id value)` — 波形メモリを登録する公開マクロ。
;; `id` を正規化し、`value` 式を評価して `sxmml-waveform-set!` へ渡す。引数個数・名前違反は `<sxmml-form-syntax-error>`。
(define-syntax define-waveform
  (er-macro-transformer
   (^[form rename id=?]
     (match form
       [(_ id value)
        (let1 name (sxmml-form-name->symbol form "define-waveform" id)
          (sxmml-form-wrap form rename
            (quasirename rename `(sxmml-waveform-set! ',name ,value))))]
       [_ (sxmml-form-error form "invalid define-waveform form: expected id and value")]))))
