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

;;; 定義・設定のマクロと加工マクロの誤りと警告を、ソースの位置付きで知らせる。

(define-module sxmml.form
  (use util.match)
  (use srfi.13)
  (use sxmml.classes)
  (export sxmml-form-location sxmml-form-error sxmml-form-warn sxmml-form-warn-at sxmml-form-call sxmml-form-wrap sxmml-error-with-context
          sxmml-form-name->symbol))
(select-module sxmml.form)

;; `debug-source-info` からフォーム `form` の開始位置を `"ファイル:行"` 形式の文字列で返す。取得できなければ `#f`。
(define (sxmml-form-location form)
  (match (debug-source-info form)
    [(file line . _) #"~|file|:~|line|"]
    [_ #f]))

;; `e` が `<sxmml-error>` であり、`context` が真かつ同クラスのコンディションを `e` がまだ持たない場合に
;; `make-compound-condition` で合成して返す。それ以外は `e` をそのまま返す（元のコンディションは変更しない）。
(define (sxmml-error-with-context e context)
  (if (and (sxmml-error? e) context
           (not (condition-has-type? e (class-of context))))
    (make-compound-condition e context)
    e))

;; `fmt` と `args` から本文を組み立てた `<sxmml-form-syntax-error>` を生成し、
;; `sxmml-form-location` で位置が取得できる場合のみ `<sxmml-source-context>` を添えて送出する。
(define (sxmml-form-error form fmt . args)
  (let1 location (sxmml-form-location form)
    (raise (sxmml-error-with-context
            (make-condition <sxmml-form-syntax-error> 'message (apply format #f fmt args))
            (and location (make-condition <sxmml-source-context> 'source-location location))))))

;; MML 用の定義名 `name` を検査し、interned なシンボルへ正規化して返す。
;; 識別子（シンボル）または数値を受け付け、空文字列・空白文字・波括弧（`{`・`}`）を含まないことを検査する。
;; 違反時は `sxmml-form-error` で `<sxmml-form-syntax-error>` を送出する。種類名・メタデータキー・トラック名には使わない。
(define (sxmml-form-name->symbol form macro-name name)
  (let* ([sym (cond [(identifier? name) (identifier->symbol name)]
                    [(number? name) (string->symbol (number->string name))]
                    [else (sxmml-form-error form "invalid ~a name: ~s (expected a symbol or number)"
                                           macro-name (unwrap-syntax name))])]
         [text (symbol->string sym)])
    (unless (and (not (string-null? text)) (not (string-any #[\s{}] text)))
      (sxmml-form-error form "invalid ~a name: ~s (expected a non-empty name without whitespace or braces)"
                       macro-name sym))
    (string->symbol text)))

;; sxlc を通さず直接モジュールを呼んだ場合でも、Gauche の標準報告にフォーム位置を表示する。
(define-method report-additional-condition ((context <sxmml-source-context>) out)
  (format out "    at ~a\n" (sxmml-source-context-location context)))

;; `sxmml-form-location` で `form` の位置を取得し、`sxmml-form-warn-at` で標準エラー出力へ警告を表示する。
(define (sxmml-form-warn form fmt . args)
  (apply sxmml-form-warn-at (sxmml-form-location form) fmt args))

;; 展開時に取得した位置文字列 `location`（または `#f`）と本文から、
;; `warning: 位置: 本文`（`location` が `#f` なら `warning: 本文`）を標準エラー出力へ 1 行表示する。
(define (sxmml-form-warn-at location fmt . args)
  (format (current-error-port) "warning: ~a\n"
          (%message->located-message location (apply format #f fmt args))))

;; `thunk` を呼び出して戻り値を返す。`location` が真のとき、実行中に既知の `<sxmml-error>` が送出された場合だけ
;; `<sxmml-source-context>` を添えて再送出する。未知の例外はそのまま通す。
(define (sxmml-form-call location thunk)
  (if location
    (guard (e [(sxmml-error? e)
               (raise (sxmml-error-with-context e
                        (make-condition <sxmml-source-context> 'source-location location)))])
      (thunk))
    (thunk)))

;; マクロ展開時に登録呼び出し `call` を `(sxmml-form-call 位置 (lambda () call))` の形へ包んだ式を返す。
;; `sxmml-form-call` と `lambda` は `rename` でリネームする。
(define (sxmml-form-wrap form rename call)
  `(,(rename 'sxmml-form-call) ,(sxmml-form-location form) (,(rename 'lambda) () ,call)))

(define (%message->located-message location message)
  (if location #"~|location|: ~message" message))
