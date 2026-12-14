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

;;; 各バックエンドで共通に利用する非固有の補助手続きを提供する。

(define-module sxmml.backend-util
  (use file.util)
  (use gauche.charconv)
  (use util.match)
  (use sxmml.classes)
  (use sxmml.form)
  (use sxmml.optimizer)
  (export sxmml-backend-with-track-context
          sxmml-backend-bounded-integer
          sxmml-backend-table-lookup
          sxmml-backend-csv
          sxmml-backend-output-file-atomic
          sxmml-backend-output-text-file
          sxmml-backend-warn-ignored-track
          sxmml-backend-ir-copy
          sxmml-backend-hardware-lfo-command?
          sxmml-backend-lfo-extract-paired-switch
          sxmml-backend-repeat-tree-parse
          sxmml-backend-repeat-tree-flatten
          sxmml-backend-repeat-tree-map
          sxmml-backend-ir-optimize))
(select-module sxmml.backend-util)

;;; エラー文脈・検査・参照・整形

;; `thunk` を実行して戻り値を返す。実行中に `<sxmml-error>` が送出された場合は、
;; まだ `<sxmml-track-context>` を持たないときに限り `track` の `name` を文脈として合成して再送出する。
;; 未知の例外はそのまま通す。
(define (sxmml-backend-with-track-context track thunk)
  (guard (e [(sxmml-error? e)
             (raise (sxmml-error-with-context
                     e (make-condition <sxmml-track-context> 'track-name (slot-ref track 'name))))])
    (thunk)))

;; `value` が `low` 以上 `high` 以下の正確な整数であることを検査し、`value` をそのまま返す。
;; 違反時は項目名 `label` を含む `<sxmml-value-error>` を送出する。
(define (sxmml-backend-bounded-integer label value low high)
  (unless (and (exact-integer? value) (<= low value high))
    (errorf <sxmml-value-error> "invalid ~a: ~s (expected an integer from ~a to ~a)" label value low high))
  value)

;; ハッシュ表 `table` からキー `id` の登録値を取得して返す。
;; `table` が `#f` または未登録の場合は、種別名 `label` を含む `<sxmml-reference-error>` を送出する。
(define (sxmml-backend-table-lookup table id label)
  (or (and table (hash-table-get table id #f))
      (errorf <sxmml-reference-error> "undefined ~a: ~a" label id)))

;; 数値リスト `values` をコンマ区切りの文字列へ整形して返す。
(define (sxmml-backend-csv values)
  (string-join (map number->string values) ","))

;;; ファイル出力・警告

;; `path` の親ディレクトリに一時ファイルを作成し、出力ポートを引数として `(proc port)` を実行したあと、
;; ポートを閉じて `path` へ原子的に置換する。途中で例外が発生した場合は一時ファイルを削除し既存の `path` を変更しない。
(define (sxmml-backend-output-file-atomic path proc)
  (call-with-temporary-file
   (^[port name]
     (proc port)
     (close-port port)
     (sys-rename name path))
   :directory (sys-dirname path)))

;; `sxmml-backend-output-file-atomic` を使い、文字コード変換（`:encoding encoding`）を張った出力先へ
;; `(thunk)` の標準出力内容を書き出して `path` へ原子的に置換する。
(define (sxmml-backend-output-text-file path encoding thunk)
  (sxmml-backend-output-file-atomic
   path
   (^[port]
     (with-output-conversion port thunk :encoding encoding))))

;; モード `mode-name` で対応しない音源種別を持つトラック `track` を無視する旨の警告を標準エラーへ出力する。
(define (sxmml-backend-warn-ignored-track mode-name track)
  (format (current-error-port)
          "warning: ~a: ignoring track ~a (unsupported sound-source: ~s)~%"
          mode-name (slot-ref track 'name) (slot-ref track 'sound-source)))

;;; IR 操作・LFO 補助

;; IR オブジェクト `obj` と同じ実クラスの新しいインスタンスを作成し、束縛済みの `:instance` スロットを浅くコピーする。
;; `overrides` に `slot value ...` の偶数個の組が与えられた場合は該当スロットを上書きして返す。元の `obj` は変更しない。
(define (sxmml-backend-ir-copy obj . overrides)
  (unless (even? (length overrides))
    (errorf <sxmml-value-error> "odd number of slot overrides: ~s" overrides))
  (rlet1 result (allocate-instance (class-of obj) ())
    (for-each (^[definition]
                (let1 slot (slot-definition-name definition)
                  (when (and (eq? (slot-definition-allocation definition) :instance)
                             (slot-bound? obj slot))
                    (slot-set! result slot (slot-ref obj slot)))))
              (class-slots (class-of obj)))
    (let loop ([rest overrides])
      (when (pair? rest)
        (slot-set! result (car rest) (cadr rest))
        (loop (cddr rest))))))

;; `obj` が `channel` スロットに `'hardware` を持つ `<sxmml-mml-lfo-command>` かどうかを真偽値で返す。
(define (sxmml-backend-hardware-lfo-command? obj)
  (and (is-a? obj <sxmml-mml-lfo-command>)
       (eq? (slot-ref obj 'channel) 'hardware)))

;; LFO 定義命令の直後に続く列 `rest` から、同一時刻の設定命令（`<sxmml-mml-setting>`）を跨いで
;; 同一チャンネル `channel` の最初の `<sxmml-mml-lfo-switch>` を取り出し、`(values switch remaining)` を返す。
;; 発音・休符などの非設定命令や同一チャンネルの次の `<sxmml-mml-lfo>` に到達した場合は `#f` と元の `rest` を返す。
(define (sxmml-backend-lfo-extract-paired-switch rest channel)
  (let loop ([xs rest] [skipped '()])
    (cond [(null? xs) (values #f rest)]
          [(pair? (car xs)) (values #f rest)]
          [(and (is-a? (car xs) <sxmml-mml-lfo-switch>)
                (eq? (slot-ref (car xs) 'channel) channel))
           (values (car xs) (append (reverse! skipped) (cdr xs)))]
          [(and (is-a? (car xs) <sxmml-mml-lfo>)
                (eq? (slot-ref (car xs) 'channel) channel))
           (values #f rest)]
          [(is-a? (car xs) <sxmml-mml-setting>)
           (loop (cdr xs) (cons (car xs) skipped))]
          [else (values #f rest)])))

;;; 反復木ヘルパー

;; 平坦な IR 列 `ir` から `('repeat start front escape back end)` 形式の反復木を構築して返す。
;; 反復の対応・脱出区切り・回数（1～255）・`L` の位置（反復外かつ単一）を検査し、
;; `:max-depth` に整数を指定した場合は入れ子段数上限も検査する。違反時は `backend-name` を含む `<sxmml-value-error>`。
(define (sxmml-backend-repeat-tree-parse ir backend-name :key (max-depth #f))
  (define (sequence xs depth)
    (let loop ([rest xs] [acc '()] [loop-seen? #f])
      (cond [(null? rest) (values (reverse! acc) rest)]
            [(is-a? (car rest) <sxmml-mml-repeat-start>)
             (when (and max-depth (>= depth max-depth))
               (errorf <sxmml-value-error> "~a repeat nesting exceeds max depth ~d" backend-name max-depth))
             (receive (node tail) (block (car rest) (cdr rest) (+ depth 1))
               (loop tail (cons node acc) loop-seen?))]
            [(or (is-a? (car rest) <sxmml-mml-repeat-break>)
                 (is-a? (car rest) <sxmml-mml-repeat-end>))
             (values (reverse! acc) rest)]
            [(is-a? (car rest) <sxmml-mml-loop>)
             (when (or (> depth 0) loop-seen?)
               (errorf <sxmml-value-error> "invalid ~a loop position" backend-name))
             (loop (cdr rest) (cons (car rest) acc) #t)]
            [else (loop (cdr rest) (cons (car rest) acc) loop-seen?)])))
  (define (block start body depth)
    (receive (front stop) (sequence body depth)
      (let1 escape (and (pair? stop) (is-a? (car stop) <sxmml-mml-repeat-break>) (car stop))
        (receive (back tail) (if escape (sequence (cdr stop) depth) (values '() stop))
          (unless (and (pair? tail) (is-a? (car tail) <sxmml-mml-repeat-end>))
            (errorf <sxmml-value-error> "missing ~a repeat end" backend-name))
          (sxmml-backend-bounded-integer "repeat count" (slot-ref (car tail) 'value) 1 255)
          (values (list 'repeat start front escape back (car tail)) (cdr tail))))))
  (receive (tree rest) (sequence ir 0)
    (unless (null? rest)
      (errorf <sxmml-value-error> "unexpected ~a repeat delimiter" backend-name))
    tree))

;; `('repeat start front escape back end)` 形式の反復木 `nodes` を、元の区切り IR を保った平坦な IR リストへ戻す。
(define (sxmml-backend-repeat-tree-flatten nodes)
  (define (collect xs rev)
    (let loop ([rest xs] [acc rev])
      (cond [(null? rest) acc]
            [(and (pair? (car rest)) (eq? (caar rest) 'repeat))
             (match-let1 ('repeat start front escape back end) (car rest)
               (let* ([acc1 (collect front (cons start acc))]
                      [acc2 (if escape (collect back (cons escape acc1)) acc1)])
                 (loop (cdr rest) (cons end acc2))))]
            [else (loop (cdr rest) (cons (car rest) acc))])))
  (reverse! (collect nodes '())))

;; `('repeat start front escape back end)` 形式の反復木 `nodes` の構造を保ったまま、各葉要素に `proc` を適用した新しい木を返す。
(define (sxmml-backend-repeat-tree-map proc nodes)
  (map (^[node]
         (match node
           [('repeat start front escape back end)
            (list 'repeat start
                  (sxmml-backend-repeat-tree-map proc front)
                  escape
                  (sxmml-backend-repeat-tree-map proc back)
                  end)]
           [obj (proc obj)]))
       nodes))

;;; 最適化ディスパッチ

(define (%warn-large-search track-name count)
  (format (current-error-port)
          "warning: ~afull-width repeat search over ~a elements may take a long time. Press Ctrl-C to interrupt. If there is no response, press Ctrl-C again.\n"
          (if track-name (format #f "track ~a: " track-name) "") count))

;; 整列済み IR 列 `ir` へ最適化レベル `level`（0 以下・1・2・3・9・その他＝4 相当）に応じた最適化を適用して返す。
;; `level = 9` で 3,072 要素を超える最初の探索区間では標準エラーへ警告を出力する（`track-name` が真ならトラック名を添える）。
;; `:max-depth`（既定 32）・`:local-target?`・`:state-target?` は `sxmml.optimizer` の各手続きへ引き渡す。
(define (sxmml-backend-ir-optimize ir level
                                   :key (track-name #f) (max-depth 32)
                                        (local-target? #f) (state-target? #f))
  (cond [(<= level 0) ir]
        [(= level 9) (sxmml-ir-optimize-full-repeat ir (cut %warn-large-search track-name <>)
                                                    max-depth local-target? state-target?)]
        [(= level 1) (sxmml-ir-optimize-local ir :target? local-target?)]
        [(= level 2) (sxmml-ir-optimize ir :local-target? local-target? :state-target? state-target?)]
        [(= level 3) (sxmml-ir-optimize-with-repeats ir :max-depth max-depth
                                                     :local-target? local-target? :state-target? state-target?)]
        [else (sxmml-ir-optimize-with-repeat-expansion ir :max-depth max-depth
                                                       :local-target? local-target? :state-target? state-target?)]))
