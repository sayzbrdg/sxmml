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

(define-module sxmml.compiler
  (use util.match)
  (use parser.peg)
  (use gauche.generator)
  (use text.tree)
  (use sxmml.classes)
  (use sxmml.environment)
  (use sxmml.mml)
  (use sxmml.form)
  (export sxmml-compile-mml! sxmml-compile-rhythm! sxmml-compile-string! sxmml-compile-track-mml sxmml-compile-track-rhythm
          mml rhythm
          ))
(select-module sxmml.compiler)

;;;
;;; コンパイラ
;;;

;; `ctx` に対応する通常 MML パーサーを使い、`sxmml-compile-string!` で文字列 `str` を解析して IR 列と更新後 `ctx` を 2 値で返す。
(define (sxmml-compile-mml! str ctx)
  (sxmml-compile-string! (make-sxmml-mml-parser ctx) str ctx))

;; `ctx` に対応するリズム MML パーサーを使い、`sxmml-compile-string!` で文字列 `str` を解析して IR 列と更新後 `ctx` を 2 値で返す。
(define (sxmml-compile-rhythm! str ctx)
  (sxmml-compile-string! (make-sxmml-rhythm-parser ctx) str ctx))

;; 文字列 `str` を `parser` で解析し、生成した IR のリスト（`#f` は除外）と更新後の `ctx` を 2 値で返す。
;; `str` が文字列でない場合は `<sxmml-value-error>`、PEG の `<parse-error>` は `<sxmml-mml-syntax-error>` に変換し、
;; 取得できるトラック名を `<sxmml-track-context>` として添える。未知の Gauche 例外はそのまま送出する。
(define (sxmml-compile-string! parser str ctx)
  (let* ([ch (slot-ref ctx 'track)]
         [context (and ch (make-condition <sxmml-track-context> 'track-name ch))])
    (guard (e [(condition-has-type? e <parse-error>)
               (let1 message
                   (match (list (slot-ref e 'type) (slot-ref e 'objects))
                     [('fail-error (_ ('fail-message . (? string? reason))))
                      reason]
                     [_ (format #f "invalid MML syntax near ~s"
                                (tree->string (slot-ref e 'rest)))])
                 (raise (sxmml-error-with-context
                         (make-condition <sxmml-mml-syntax-error> 'message message) context)))]
              [(sxmml-error? e)
               (raise (sxmml-error-with-context e context))])
      (unless (string? str)
        (errorf <sxmml-value-error> "invalid MML input: ~s (expected a string)" str))
      (values
       (generator->list
        (gfilter values (peg-parser->generator parser (generator->lseq (string->generator str)))))
       ctx))))

;; 登録済みトラック `track` の文脈を取得して `sxmml-compile-mml!` を呼ぶ。
;; 未登録トラックの場合は `<sxmml-track-context>` を添えた `<sxmml-reference-error>` を送出する。
(define (sxmml-compile-track-mml track str)
  (let1 ctx (sxmml-track-get track)
    (unless ctx
      (raise (sxmml-error-with-context
              (make-condition <sxmml-reference-error> 'message (format #f "undefined track: ~a" track))
              (make-condition <sxmml-track-context> 'track-name track))))
    (sxmml-compile-mml! str ctx)))

;; 登録済みトラック `track` の文脈を取得して `sxmml-compile-rhythm!` を呼ぶ。
;; 未登録トラックの場合は `<sxmml-track-context>` を添えた `<sxmml-reference-error>` を送出する。
(define (sxmml-compile-track-rhythm track str)
  (let1 ctx (sxmml-track-get track)
    (unless ctx
      (raise (sxmml-error-with-context
              (make-condition <sxmml-reference-error> 'message (format #f "undefined track: ~a" track))
              (make-condition <sxmml-track-context> 'track-name track))))
    (sxmml-compile-rhythm! str ctx)))

;;;
;;; 構文
;;;

(define (%mml-form-expand form rename macro-name compile-name)
  (define (build-registration track)
    (unless (identifier? track)
      (sxmml-form-error form "invalid ~a track name: ~s (expected a symbol)"
                       macro-name (unwrap-syntax track)))
    (quasirename rename
      `(sxmml-ir-register! (,(rename compile-name) ',track text) ',track)))
  (define (expand tracks body)
    (sxmml-form-wrap form rename
      (quasirename rename
        `(let ([text (write-to-string (list ,@body) write-tree)])
           ,@(map build-registration tracks)))))
  (match form
    [(_ () body ...)
     (sxmml-form-error form "~a requires at least one track name" macro-name)]
    [(_ (track ..1) body ...)
     (expand track body)]
    [(_ track body ...)
     (expand (list track) body)]
    [_ (sxmml-form-error form "invalid ~a form: expected (~a track body ...) or (~a (track ...) body ...)"
                         macro-name macro-name macro-name)]))

;; `(mml track body ...)` / `(mml (track ...) body ...)` — 本文を 1 度評価して `write-tree` で文字列化し、
;; 指定トラック順に通常 MML としてコンパイル・登録する公開マクロ。形式・トラック名違反は `<sxmml-form-syntax-error>`。
(define-syntax mml
  (er-macro-transformer
    (^[form rename id=?]
      (%mml-form-expand form rename 'mml 'sxmml-compile-track-mml))))

;; `(rhythm track body ...)` / `(rhythm (track ...) body ...)` — `mml` と同じ書式で、
;; 本文をリズム MML としてコンパイル・登録する公開マクロ。
(define-syntax rhythm
  (er-macro-transformer
    (^[form rename id=?]
      (%mml-form-expand form rename 'rhythm 'sxmml-compile-track-rhythm))))
