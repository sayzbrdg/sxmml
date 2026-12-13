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

;;; 登録環境から出力に必要な情報を準備する。

(define-module sxmml.output
  (use gauche.collection)
  (use sxmml.classes)
  (export make-sxmml-output-environment sxmml-ir-flatten sxmml-output-track-find
          sxmml-output-track-most-frequent-ticks))
(select-module sxmml.output)

;; 登録時に cons 木として蓄積された `ir-tree` を、出現順序を保った平坦な IR リストへ変換して返す。
;; 空リストの枝は除く。反復命令は展開せず最適化も行わない。入力 `ir-tree` は変更しない。
(define (sxmml-ir-flatten ir-tree)
  (reverse!
   (let recur ([rest ir-tree] [result ()])
     (cond [(null? rest) result]
           [(pair? (car rest)) (recur (cdr rest) (recur (car rest) result))]
           [(null? (car rest))
            (recur (cdr rest) result)]
           [else (recur (cdr rest) (cons (car rest) result))]))))

;; 登録環境 `registered-environment` から新しい `<sxmml-output-environment>` を生成して返す。
;;
;; * `:output`（必須）: 省略時は `<sxmml-value-error>`。明示的な `#f` は受理する。
;; * `:optimize`（必須）: 最適化レベル要求値。省略時は `<sxmml-value-error>`。
;; * `:source`（省略時 `#f`）: 入力ソースファイル情報。
;; * `:jobs`（省略時 `1`）: 並列ワーカー数。正の正確な整数でない場合は `<sxmml-value-error>`。
;;
;; `track` 表と各 `<sxmml-output-track>` は新しく作成し、`compiled-data` を `sxmml-ir-flatten` で平坦化して
;; `total-ticks`・`loop-ticks`・`loop-exists`・`ticks-statistics` を設定する。登録環境自体は変更しないが、
;; 定義表・`ticks-statistics`・未変更 IR 要素は共有する。
(define (make-sxmml-output-environment registered-environment
                                      :key (output (undefined)) (optimize (undefined)) (source #f) (jobs 1))
  (when (undefined? output)
    (error <sxmml-value-error> "make-sxmml-output-environment requires :output"))
  (when (undefined? optimize)
    (error <sxmml-value-error> "make-sxmml-output-environment requires :optimize"))
  (unless (and (exact-integer? jobs) (positive? jobs))
    (error <sxmml-value-error> "jobs must be a positive integer"))
  (rlet1 prepared
      (make <sxmml-output-environment>
        :resolution (slot-ref registered-environment 'resolution)
        :metadata (slot-ref registered-environment 'metadata)
        :voice (slot-ref registered-environment 'voice)
        :envelope (slot-ref registered-environment 'envelope)
        :lfo (slot-ref registered-environment 'lfo)
        :output output :jobs jobs :optimize optimize :source source)
    (hash-table-for-each
     (slot-ref registered-environment 'track)
     (^[name context]
       (let1 ticks (car (slot-ref context 'current-ticks))
         (hash-table-set!
          (slot-ref prepared 'track) name
          (make <sxmml-output-track>
            :name (slot-ref context 'track) :part (slot-ref context 'part)
            :sound-source (slot-ref context 'sound-source)
            :ir (sxmml-ir-flatten (slot-ref context 'compiled-data))
            :total-ticks (car ticks) :loop-ticks (- (car ticks) (cdr ticks))
            :loop-exists (slot-ref context 'loop-exists)
            :ticks-statistics (slot-ref context 'ticks-statistics))))))))

;; 出力トラック `track` の `ticks-statistics` を参照し、出現回数が最大の tick 数を返す。
;; 統計が空の場合は `#f` を返す。
(define (sxmml-output-track-most-frequent-ticks track)
  (and-let1 mode-pair (find-max (slot-ref track 'ticks-statistics) :key (^p (cdr p)))
    (car mode-pair)))

;; 出力環境 `output-environment` の `track` 表から、`part` が真かつ `part` スロットが `eq?` で一致する
;; 最初の `<sxmml-output-track>` を返す。該当なしまたは `part` が `#f` の場合は `#f` を返す。
(define (sxmml-output-track-find output-environment part)
  (hash-table-find (slot-ref output-environment 'track)
                   (^[name track] (and part (eq? (slot-ref track 'part) part) track))))
