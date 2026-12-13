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

(define-module sxmml.backend.fmp7
  (use srfi.1)
  (use util.match)
  (use sxmml.classes)
  (use sxmml.optimizer)
  (use sxmml.backend-util)
  (export <sxmml-fmp7-lfo-set>
          sxmml-fmp7-ir-prepare sxmml-fmp7-tracks-prepare sxmml-fmp7-ir-optimize
          sxmml-fmp7-for-each-track-ir
          sxmml-fmp7-lfo-values sxmml-fmp7-envelope-values sxmml-fmp7-pcm-reference-resolve))
(select-module sxmml.backend.fmp7)

;; 最適化前に到達状態と同一時刻内の先頭スイッチ吸収を解決した FMP7 ソフトウェア LFO 設定命令クラス。
;; `sxmml-ir-setting-key` / `sxmml-ir-state-key` には登録しない（Pass 1 境界かつ Pass 2 対象外）。
;; `value`（継承）は LFO 定義 ID、`channel` は正規化済みチャンネル（`'A`～`'D`）、
;; `suffix` は直後に出力するスイッチ指定（`#f`: 付加なし、`0`: `S<ch>0`、`1`: `S<ch>1`）。
(define-class <sxmml-fmp7-lfo-set> (<sxmml-mml-track-setting>)
  ([channel :init-keyword :channel :init-value 'A]
   [suffix :init-keyword :suffix :init-value #f]))

(define (%part-name part)
  (let1 name (and (symbol? part) (symbol->string part))
    (unless (and name (#/^[A-Z][0-9]?$/ name))
      (errorf <sxmml-value-error> "invalid FMP7 part: ~s (expected A-Z or A0-Z9)" part))
    (if (= (string-length name) 1) (string-append name "0") name)))

(define (%part-index->name index)
  (format #f "~a~a" (integer->char (+ (char->integer #\A) (quotient index 10)))
          (remainder index 10)))

;; 出力環境 `env` から FMP7 対応音源（`opn`・`opm`・`ssg`・`pcm`）のトラックを集め、
;; パート名昇順の `(出力トラック パート名文字列 音源種別)` リストを返す。
;; 音源未指定・パート重複・上限超過（合計 64 本・音源別 32 本）は `<sxmml-value-error>`、未対応音源は警告して除外する。
(define (sxmml-fmp7-tracks-prepare env)
  (define (collect name track tracks)
    (let1 kind (slot-ref track 'sound-source)
      (cond [(memq kind '(opn opm ssg pcm)) (cons track tracks)]
            [(not kind)
             (errorf <sxmml-value-error> "invalid FMP7 track ~a sound-source: ~s" name kind)]
            [else
             (sxmml-backend-warn-ignored-track 'fmp7-source track)
             tracks])))
  (let* ([tracks (hash-table-fold (slot-ref env 'track) collect '())]
         [occupied (make-hash-table string-comparator)]
         [counts (make-hash-table eq-comparator)])
    (define (entry track part)
      (list track part (slot-ref track 'sound-source)))
    (when (> (length tracks) 64)
      (errorf <sxmml-value-error> "too many FMP7 tracks: ~a (max 64)" (length tracks)))
    (let1 pending
        (filter (^[track]
                  (let ([kind (slot-ref track 'sound-source)] [part (slot-ref track 'part)])
                    (when (> (hash-table-update! counts kind (cut + 1 <>) 0) 32)
                      (errorf <sxmml-value-error> "too many FMP7 ~a tracks (max 32)" kind))
                    (when part
                      (let1 native (%part-name part)
                        (when (hash-table-exists? occupied native)
                          (errorf <sxmml-value-error> "duplicate FMP7 part: ~a" native))
                        (hash-table-put! occupied native (entry track native))))
                    (not part)))
                tracks)
      (let allocate ([rest (sort-by pending (^[t] (symbol->string (slot-ref t 'name))))]
                     [index 0])
        (cond [(null? rest) (sort-by (hash-table-values occupied) cadr)]
              [else
               (let1 name (%part-index->name index)
                 (if (hash-table-exists? occupied name)
                   (allocate rest (+ index 1))
                   (begin (hash-table-put! occupied name (entry (car rest) name))
                          (allocate (cdr rest) (+ index 1)))))])))))

(define (%canonical-lfo obj)
  (let1 ch (slot-ref obj 'channel)
    (cond [(not ch) (sxmml-backend-ir-copy obj 'channel 'A)]
          [(memq ch '(A B C D)) obj]
          [else (errorf <sxmml-value-error> "invalid LFO channel: ~s (expected A, B, C or D)" ch)])))

;; IR 列 `ir` の反復構造と `L` 位置を検査し、`<sxmml-mml-lfo-command>` を含む場合はチャンネル正規化（`#f` → `'A`）と
;; 到達状態解析・先頭スイッチ吸収・`<sxmml-fmp7-lfo-set>` 化を行って元の反復区切りを保った平坦 IR 列を返す。
;; 反復構造・チャンネル・曖昧な LFO 状態の違反は `<sxmml-value-error>`。
(define (sxmml-fmp7-ir-prepare ir)
  (let1 tree (sxmml-backend-repeat-tree-parse ir "FMP7")
    (if (any (cut is-a? <> <sxmml-mml-lfo-command>) ir)
      (sxmml-backend-repeat-tree-flatten
       (%lfo-resolve
        (sxmml-backend-repeat-tree-map
         (^[obj] (if (is-a? obj <sxmml-mml-lfo-command>) (%canonical-lfo obj) obj))
         tree)))
      ir)))

(define %fmp7-repeat-depth-max 32)

;; FMP7 では LFO 定義コマンド (M) に暗黙のスイッチ有効化があるため、
;; LFO 関連命令を Pass 1（局所整理）および Pass 2（冗長除去）の対象外とする。
(define (%fmp7-optimize-target? obj)
  (not (is-a? obj <sxmml-mml-lfo-command>)))

(define (%ir-optimize-prepared normalized level track-name)
  (sxmml-backend-ir-optimize normalized level
                             :track-name track-name
                             :max-depth %fmp7-repeat-depth-max
                             :local-target? %fmp7-optimize-target?
                             :state-target? %fmp7-optimize-target?))

;; `sxmml-fmp7-ir-prepare` で前処理した IR 列へ、最適化レベル `level`（0〜4, 9）に応じた最適化を適用して返す。
;; LFO 関連命令は Pass 1・Pass 2 の対象外とする。`level = 9` で 3,072 要素を超える最初の区間は標準エラーへ警告する。
(define (sxmml-fmp7-ir-optimize ir level :optional (track-name #f))
  (%ir-optimize-prepared (sxmml-fmp7-ir-prepare ir) level track-name))

;; `tracks` の各 IR へ前処理と最適化（必要に応じ並列反復圧縮）を行い、パート順に `(emit track part kind ir)` を呼ぶ。
;; いずれの経路でも `<sxmml-error>` には `<sxmml-track-context>` を付加する。
(define (sxmml-fmp7-for-each-track-ir emit tracks env)
  (define level (slot-ref env 'optimize))
  (define jobs (slot-ref env 'jobs))
  (define prepared
    (map (match-lambda
           [(track _ _)
            (let1 ir (slot-ref track 'ir)
              (if (pair? ir)
                (sxmml-backend-with-track-context track (cut sxmml-fmp7-ir-prepare ir))
                '()))])
         tracks))
  (define (task row ir)
    (and (pair? ir)
         (let1 track (car row)
           (cut sxmml-backend-with-track-context track
                (cut %ir-optimize-prepared ir level (slot-ref track 'name))))))
  (cond [(= level 9)
         (for-each (^[row ir]
                     (match-let1 (track part kind) row
                       (emit track part kind ir)))
                   tracks
                   (sxmml-run-compression-jobs (map task tracks prepared) jobs))]
        [(and (>= level 3) (> jobs 1) (> (count pair? prepared) 1))
         (let* ([optimized
                 (map (^[row ir]
                        (if (pair? ir)
                          (sxmml-backend-with-track-context (car row)
                                                            (cut sxmml-ir-optimize ir
                                                                 :local-target? %fmp7-optimize-target?
                                                                 :state-target? %fmp7-optimize-target?))
                          '()))
                      tracks prepared)]
                [compressed
                 (sxmml-run-compression-jobs
                  (map (^[row ir]
                         (and (pair? ir)
                              (cut sxmml-backend-with-track-context (car row)
                                   (cut sxmml-ir-compress-repeats ir
                                        :expand-small (> level 3)
                                        :max-depth %fmp7-repeat-depth-max))))
                       tracks optimized)
                  jobs)])
           (for-each (^[row ir]
                       (match-let1 (track part kind) row
                         (emit track part kind ir)))
                     tracks compressed))]
        [else
         (for-each (^[row ir]
                     (match-let1 (track part kind) row
                       (emit track part kind
                             (if (pair? ir)
                               (sxmml-backend-with-track-context track
                                                                 (cut %ir-optimize-prepared ir level (slot-ref track 'name)))
                               '()))))
                   tracks prepared)]))

;; 効果は各チャネルの最後のスイッチ値。0は変更なし、1は無効、2は有効。
;; 到達状態では両方の可能性を3で表し、到達しない区間を#fとする。
(define %channels '(A B C D))
(define %keep '(0 0 0 0))
(define (%after effect state)
  (and state (map (^[new old] (if (zero? new) old new)) effect state)))
(define (%join a b)
  (cond [(not a) b] [(not b) a] [else (map logior a b)]))

;; 区間は効果と、入口状態から注釈付きの列を求める手続きの対。
(define (%lfo-region nodes)
  (define (sequence regions)
    (cons (fold (^[r s] (%after (car r) s)) %keep regions)
          (^[entry]
            (let loop ([rest regions] [state entry] [rev '()])
              (if (null? rest) (reverse! rev)
                  (let1 r (car rest)
                    (loop (cdr rest) (%after (car r) state)
                          (cons ((cdr r) state) rev))))))))
  (define (repeat-region start front escape back end)
    (let* ([f (%lfo-region front)] [b (%lfo-region back)]
           [cycle (%after (car b) (car f))] [n (slot-ref end 'value)])
      (cons (if (= n 1) (car f) (%after (car f) cycle))
            (^[s]
              (let* ([later (%after cycle s)]
                     [front-in (if (= n 1) s (%join s later))]
                     [back-in (case n [(1) #f] [(2) (%after (car f) s)]
                                    [else (%after (car f) front-in)])])
                (list 'repeat start ((cdr f) front-in) escape ((cdr b) back-in) end))))))
  (define (switch-effect obj)
    (map (^[ch] (if (eq? ch (slot-ref obj 'channel))
                  (if (slot-ref obj 'value) 2 1) 0)) %channels))
  (define (setting obj switch)
    (let* ([ch (slot-ref obj 'channel)]
           [index (list-index (cut eq? <> ch) %channels)])
      (cons (if switch (switch-effect switch) %keep)
            (^[s]
              (let1 state (and s (list-ref s index))
                (when (and (eqv? state 3) (not switch))
                  (errorf <sxmml-value-error> "ambiguous LFO switch state: ~a" ch))
                (make <sxmml-fmp7-lfo-set>
                  :value (slot-ref obj 'value)
                  :channel ch
                  :suffix (cond [switch (if (slot-ref switch 'value) 1 0)]
                                [(eqv? state 2) #f]
                                [else 0])))))))
  (let loop ([xs nodes] [acc '()])
    (match xs
      [() (sequence (reverse! acc))]
      [(('repeat start f escape b end) . rest)
       (loop rest (cons (repeat-region start f escape b end) acc))]
      [(obj . rest)
       (cond [(is-a? obj <sxmml-mml-lfo-switch>)
              (loop rest (cons (cons (switch-effect obj) (^_ obj)) acc))]
             [(is-a? obj <sxmml-mml-lfo>)
              (receive (paired next-rest) (sxmml-backend-lfo-extract-paired-switch rest (slot-ref obj 'channel))
                (loop next-rest (cons (setting obj paired) acc)))]
             [else (loop rest (cons (cons %keep (^_ obj)) acc))])])))

(define (%lfo-resolve nodes)
  (receive (prefix tail) (break (cut is-a? <> <sxmml-mml-loop>) nodes)
    (let* ([first (%lfo-region prefix)] [initial '(2 2 2 2)]
           [head ((cdr first) initial)])
      (if (null? tail) head
          (let* ([cycle (%lfo-region (cdr tail))]
                 [entry (%after (car first) initial)])
            (append! head (cons (car tail) ((cdr cycle) (%join entry (%after (car cycle) entry))))))))))

;; `<sxmml-lfo>` の種類（`default`/`triangle`/`saw`/`square`/`one-shot`/`random`）と 4～6 個の値を検査し、
;; FMP7 の `MV` 用 7 値リスト `(delay speed rate depth wave sync offset)` を返す。違反時は `<sxmml-value-error>`。
(define (sxmml-fmp7-lfo-values lfo)
  (let* ([type (slot-ref lfo 'type)]
         [wave (assq type '((default . 0) (triangle . 0) (saw . 1) (square . 2) (one-shot . 3) (random . 4)))]
         [data (slot-ref lfo 'value)])
    (unless wave (errorf <sxmml-value-error> "unsupported LFO type: ~s" type))
    (unless (and (list? data) (<= 4 (length data) 6))
      (errorf <sxmml-value-error> "invalid LFO values: ~s (expected 4 to 6 values)" data))
    (match-let1 (delay speed rate depth . options) data
      (list (sxmml-backend-bounded-integer "LFO delay" delay 0 128)
            (sxmml-backend-bounded-integer "LFO speed" speed 1 255)
            (sxmml-backend-bounded-integer "LFO rate" rate -32768 32767)
            (sxmml-backend-bounded-integer "LFO depth" depth -32768 32767)
            (cdr wave)
            (sxmml-backend-bounded-integer "LFO sync" (list-ref options 0 1) 0 1)
            (sxmml-backend-bounded-integer "LFO offset" (list-ref options 1 0) -32768 32767)))))

;; `<sxmml-envelope>` の種類（`default`: 6 値・タグ `E`、`extended`: 13 値・タグ `EX`、各 0～255）を検査し、
;; `(タグシンボル 値リスト)` を返す。違反時は `<sxmml-value-error>`。
(define (sxmml-fmp7-envelope-values env)
  (let* ([type (slot-ref env 'type)] [data (slot-ref env 'value)]
         [spec (assq type '((default E 6) (extended EX 13)))])
    (unless spec (errorf <sxmml-value-error> "unsupported envelope type: ~s" type))
    (unless (and (list? data) (= (length data) (caddr spec)))
      (errorf <sxmml-value-error> "invalid envelope values: ~s (expected ~a values)" data (caddr spec)))
    (for-each (cut sxmml-backend-bounded-integer "envelope value" <> 0 255) data)
    (list (cadr spec) data)))

;; 出力環境 `env` の `pcmfile` メタデータと PCM 音色オブジェクト `voice` から `(ファイル名 サンプル番号)` を解決して返す。
;; 形式不正・添字やサンプル番号（0～65535）の範囲外・ファイル名禁止文字（`/`・`\`・`"`・CR・LF）は `<sxmml-value-error>`。
(define (sxmml-fmp7-pcm-reference-resolve env voice)
  (define (indexed index)
    (let* ([files (hash-table-get (slot-ref env 'metadata) 'pcmfile '())]
           [names (if (string? files) (list files) files)])
      (unless (and (list? names) (every string? names) (exact-integer? index) (<= 0 index) (< index (length names)))
        (errorf <sxmml-value-error> "invalid PCM file index: ~s for pcmfile ~s" index files))
      (list-ref names index)))
  (define (reference file sample)
    (unless (and (string? file) (not (#/[\/\\"\r\n]/ file)))
      (errorf <sxmml-value-error> "invalid PCM filename: ~s" file))
    (list file (sxmml-backend-bounded-integer "PCM sample" sample 0 65535)))
  (match (slot-ref voice 'value)
    [((? string? file) sample) (reference file sample)]
    [(index sample) (reference (indexed index) sample)]
    [(? exact-integer? sample) (reference (indexed 0) sample)]
    [other (errorf <sxmml-value-error> "invalid PCM definition: ~s" other)]))
