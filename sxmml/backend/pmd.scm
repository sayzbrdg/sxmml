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

(define-module sxmml.backend.pmd
  (use srfi.1)
  (use util.match)
  (use sxmml.voice)
  (use gauche.sequence)
  (use sxmml.classes)
  (use sxmml.environment)
  (use sxmml.form)
  (use sxmml.optimizer)
  (export sxmml-pmd-fm3ex-parts sxmml-pmd-ppz-parts sxmml-pmd-for-each-track-ir sxmml-pmd-output-tracks-select sxmml-pmd-pcm-voice-number sxmml-pmd-setup! sxmml-pmd-ir-prepare sxmml-pmd-ir-optimize
          sxmml-pmd-slot-set! <sxmml-pmd-slot-mask>
          <sxmml-pmd-fm-voices> <sxmml-pmd-lfo-evolution> <sxmml-pmd-hardware-lfo> <sxmml-pmd-hardware-lfo-delay>
          sxmml-pmd-fm-voice-number! sxmml-pmd-for-each-fm-voice
          sxmml-pmd-extended-settings sxmml-pmd-metadata-value sxmml-pmd-lfo-values sxmml-pmd-hardware-osc-values sxmml-pmd-hardware-lfo-values sxmml-pmd-envelope-values
          sxmml-pmd-check-obsolete-metadata))
(select-module sxmml.backend.pmd)

(define %pmd-parts
  '((A opn 4) (B opn 4) (C opn 4) (D opn 4) (E opn 4) (F opn 4)
    (G ssg 1) (H ssg 1) (I ssg 1) (J pcm 16) (L rhythm 1)))

;; 現在の登録環境へ PMD の既定 11 トラック（`A`～`F`: `opn`・`volume-delta 4`、`G`～`I`: `ssg`・`1`、
;; `J`: `pcm`・`16`、`L`: `rhythm`・`1`）を登録する。
(define (sxmml-pmd-setup!)
  (for-each (match-lambda
              [(part source delta)
               (sxmml-track-set! part :part part :sound-source source :volume-delta delta)])
            %pmd-parts))

;; 出力環境 `env` から PMD 対象トラックを選び、先頭 11 要素に固定パート `A`～`J`・`L`（不在は `#f`）、
;; 続いて非空の `fm3ex`（最大 3 本）・`ppz8`（最大 8 本）トラックを名前昇順で並べたリストを返す。
;; パート競合・音源不一致・拡張トラックへの `:part` 明示・本数超過は `<sxmml-value-error>`、未対応音源は警告して除外する。
(define (sxmml-pmd-output-tracks-select env :optional (backend 'pmd-source))
  (define tracks (make-hash-table eq-comparator))
  (define fm3ex-tracks ())
  (define ppz-tracks ())
  (define (select part source)
    (let* ([explicit (hash-table-find tracks (^[name track] (and (eq? part (slot-ref track 'part)) track)))]
           [named (hash-table-get tracks part #f)]
           [implicit (and named (not (slot-ref named 'part)) named)]
           [track (or explicit implicit)])
      (when (and explicit implicit)
        (errorf <sxmml-value-error> "conflicting PMD part ~s: track ~s (implicit) and track ~s (explicit)"
                part part (slot-ref explicit 'name)))
      (when track
        (let1 requested (slot-ref track 'sound-source)
          (when (and requested (not (eq? requested source)))
            (errorf <sxmml-value-error> "invalid track ~s sound-source: ~s (expected ~s for part ~s)"
                    (slot-ref track 'name) requested source part))))
      track))
  (hash-table-for-each (slot-ref env 'track)
    (^[name track]
      (let1 kind (slot-ref track 'sound-source)
        (cond [(eq? kind 'fm3ex)
               (when (slot-ref track 'part)
                 (errorf <sxmml-value-error> "invalid track ~s part: ~s (:part cannot be specified for fm3ex tracks)"
                         name (slot-ref track 'part)))
               (when (pair? (slot-ref track 'ir)) (push! fm3ex-tracks track))]
              [(eq? kind 'ppz8)
               (when (slot-ref track 'part)
                 (errorf <sxmml-value-error> "invalid track ~s part: ~s (:part cannot be specified for ppz8 tracks)"
                         name (slot-ref track 'part)))
               (when (pair? (slot-ref track 'ir)) (push! ppz-tracks track))]
              [(or (not kind) (memq kind '(opn ssg pcm rhythm)))
               (hash-table-put! tracks name track)]
              [else
               (format (current-error-port) "warning: ~a: ignoring track ~a (unsupported sound-source: ~s)~%" backend name kind)]))))
  (when (> (length fm3ex-tracks) 3)
    (errorf <sxmml-value-error> "too many FM3EX tracks: ~d (max 3)" (length fm3ex-tracks)))
  (when (> (length ppz-tracks) 8)
    (errorf <sxmml-value-error> "too many PPZ8 tracks: ~d (max 8)" (length ppz-tracks)))
  (append (map (match-lambda [(part source _) (select part source)]) %pmd-parts)
          (sort-by fm3ex-tracks (^[t] (symbol->string (slot-ref t 'name))))
          (sort-by ppz-tracks (^[t] (symbol->string (slot-ref t 'name))))))

;; `tracks` の固定パート 11 本より後ろにある非 `#f` の `'fm3ex` トラック本数ぶん、拡張パート名（`X`～`Z`）のリストを返す。
(define (sxmml-pmd-fm3ex-parts tracks)
  (take '(X Y Z)
        (count (^[t] (and t (eq? (slot-ref t 'sound-source) 'fm3ex)))
               (drop tracks (length %pmd-parts)))))

;; `tracks` の固定パート 11 本より後ろにある非 `#f` の `'ppz8` トラック本数ぶん、拡張パート名（`a`～`h`）のリストを返す。
(define (sxmml-pmd-ppz-parts tracks)
  (take '(a b c d e f g h)
        (count (^[t] (and t (eq? (slot-ref t 'sound-source) 'ppz8)))
               (drop tracks (length %pmd-parts)))))

;; 出力環境 `env` の `pcm` 音色表・メタデータから音色名 `name` を PMD のネイティブ音色番号（0～255）へ解決する。
;; `source` は既定 `'pcm`、PPZ8 パートは `'ppz8`（`バンク × 128 + n`）。未定義は `<sxmml-reference-error>`、形式・範囲違反は `<sxmml-value-error>`。
(define (sxmml-pmd-pcm-voice-number env name :optional (source 'pcm))
  (define ppz? (eq? source 'ppz8))
  (define (sample n max)
    (unless (and (exact-integer? n) (<= 0 n max))
      (errorf <sxmml-value-error> "invalid PCM voice number: ~s (expected an integer from 0 to ~d)" n max))
    n)
  (define (resolve bank n)
    (if ppz? (+ (* bank 128) (sample n 127)) (sample n 255)))
  (define (file-bank file)
    (let* ([metadata (slot-ref env 'metadata)]
           [setting (sxmml-pmd-metadata-value metadata (if ppz? 'ppzfile 'pcmfile))]
           [files (cond [(not setting) ()]
                        [ppz? (string-split setting ",")]
                        [else (list setting)])]
           [bank (list-index (cut equal? file <>) files)])
      (if (and bank (< bank 2)) bank
        (errorf <sxmml-value-error> "unknown PCM file: ~s" file))))
  (if-let1 voice (and-let* ([table (sxmml-voice-table-find env 'pcm)]) (hash-table-get table name #f))
    (match (slot-ref voice 'value)
      [(0 n) (resolve 0 n)]
      [(1 n) (if ppz? (resolve 1 n)
               (errorf <sxmml-value-error> "invalid PCM definition ~a: ~s" name (slot-ref voice 'value)))]
      [((? string? file) n) (resolve (file-bank file) n)]
      [(? number? n) (resolve 0 n)]
      [other (errorf <sxmml-value-error> "invalid PCM definition ~a: ~s" name other)])
    (if-let1 n (string->number (symbol->string name))
      (sample n 255)
      (errorf <sxmml-reference-error> "undefined PCM voice: ~a" name))))

;; メタデータ表から曲単位拡張設定 `detune`・`envelopespeed`・`lfospeed` の登録済み項目を `(キー . 値)` 連想リストで返す。
;; 各値は `'normal` または `'extend` に限り、それ以外は `<sxmml-value-error>`。
(define (sxmml-pmd-extended-settings metadata)
  (filter-map
   (^[key]
     (and (hash-table-exists? metadata key)
          (let1 value (hash-table-get metadata key)
            (unless (memq value '(normal extend))
              (errorf <sxmml-value-error> "invalid metadata value: ~a is ~s (expected normal or extend)"
                      key value))
            (cons key value))))
   '(detune envelopespeed lfospeed)))

;; メタデータ表 `metadata` から `key` を取得し、PMD の形式（`pcmfile` 最大 1 件・`ppzfile` 最大 2 件を `,` 連結、`memo` は文字列リスト、他は文字列または `#f`）で検査して返す。
;; 型・件数違反は `<sxmml-value-error>`。
(define (sxmml-pmd-metadata-value metadata key)
  (let1 value (hash-table-get metadata key #f)
    (cond [(and value (memq key '(pcmfile ppzfile)) (not (string? value)))
           (let1 limit (if (eq? key 'pcmfile) 1 2)
             (unless (and (list? value) (every string? value) (<= (length value) limit))
               (errorf <sxmml-value-error> "invalid metadata value: ~a is ~s (expected a string or a list of up to ~a strings)" key value limit))
             (string-join value ","))]
          [(eq? key 'memo)
      (cond [(not value) ()]
            [(string? value) (list value)]
            [(and (list? value) (every string? value)) value]
            [else (errorf <sxmml-value-error> "invalid metadata value: memo is ~s (expected a string or a list of strings)" value)])]
      [else
        (unless (or (not value) (string? value))
          (errorf <sxmml-value-error> "invalid metadata value: ~a is ~s (expected a string)" key value))
        value])))

;; 出力 1 回分の FM 音色採番状態（0～255 番の番号表と順序ベクタ）を保持するクラス。
(define-class <sxmml-pmd-fm-voices> ()
  ([definitions :init-keyword :definitions]
   [numbers :init-form (make-hash-table eq-comparator)]
   [ordered :init-form (make-vector 256 #f)]))

;; `voices` で `id` に初出順の番号（0～255）を割り当てて返す（採番済みなら既存番号を返す）。
;; 未定義は `<sxmml-reference-error>`、257 種類目以降は `<sxmml-error>`。
(define (sxmml-pmd-fm-voice-number! voices id)
  (let1 numbers (slot-ref voices 'numbers)
    (or (hash-table-get numbers id #f)
        (let* ([definitions (slot-ref voices 'definitions)]
               [voice (and definitions (hash-table-get definitions id #f))]
               [number (hash-table-num-entries numbers)])
          (unless voice (errorf <sxmml-reference-error> "undefined voice: ~a" id))
          (when (= number 256)
            (errorf <sxmml-error> "too many voices: ~a (max 256)" (+ number 1)))
          (vector-set! (slot-ref voices 'ordered) number voice)
          (hash-table-put! numbers id number)
          number))))

;; `voices` に採番された全 FM 音色について、番号昇順に `(proc 番号 定義)` を呼び出し、使用件数を返す。
(define (sxmml-pmd-for-each-fm-voice proc voices)
  (let ([count (hash-table-num-entries (slot-ref voices 'numbers))]
        [ordered (slot-ref voices 'ordered)])
    (dotimes (number count)
      (proc number (vector-ref ordered number)))
    count))

(define %pmd-lfo-types '(default triangle evolution))

(define %pmd-lfo-ranges
  '((4 . ((0 255) (0 255) (-128 127) (0 255)))))

(define %pmd-lfo-evolution-ranges
  '((1 . ((0 255)))
    (2 . ((0 255) (-128 127)))
    (3 . ((0 255) (-128 127) (0 127)))))

(define %pmd-hardware-osc-types '(opna-osc))
(define %pmd-hardware-osc-ranges
  '((2 . ((0 1) (0 7)))))

(define %pmd-hardware-lfo-types '(hardware))
(define %pmd-hardware-lfo-ranges
  '((2 . ((0 7) (0 3)))
    (3 . ((0 7) (0 3) (0 255)))))

(define %pmd-envelope-types '(default))

(define %pmd-envelope-ranges
  '((4 . ((0 255) (-15 15) (0 255) (0 255)))
    (5 . ((0 31) (0 31) (0 31) (0 15) (0 15)))
    (6 . ((0 31) (0 31) (0 31) (0 15) (0 15) (0 15)))))

;; `<sxmml-lfo>` の種類（`default`/`triangle` は 4 値、`evolution` は 1～3 値で 1 値時は第 2 値 `0` を補完）と範囲を検査して値リストを返す。
;; 違反時は `<sxmml-value-error>`。
(define (sxmml-pmd-lfo-values lfo)
  (if (eq? (slot-ref lfo 'type) 'evolution)
    (let1 value (%pmd-definition-values "LFO" lfo %pmd-lfo-types %pmd-lfo-evolution-ranges "1, 2 or 3")
      (if (= (length value) 1) (list (car value) 0) value))
    (%pmd-definition-values "LFO" lfo %pmd-lfo-types %pmd-lfo-ranges "4")))

;; `<sxmml-lfo>` がハードウェア LFO 発振器定義（種類 `opna-osc`、2 値: 0～1・0～7）として妥当か検査して値リストを返す。違反時は `<sxmml-value-error>`。
(define (sxmml-pmd-hardware-osc-values lfo)
  (%pmd-definition-values "LFO" lfo %pmd-hardware-osc-types %pmd-hardware-osc-ranges "2"))

;; `<sxmml-lfo>` がハードウェア LFO パート感度定義（種類 `hardware`、2～3 値: 0～7・0～3・0～255）として妥当か検査して値リストを返す。違反時は `<sxmml-value-error>`。
(define (sxmml-pmd-hardware-lfo-values lfo)
  (%pmd-definition-values "LFO" lfo %pmd-hardware-lfo-types %pmd-hardware-lfo-ranges "2 or 3"))

;; `<sxmml-envelope>` の種類（`default`）と 4・5・6 値の範囲を検査して値リストを返す。違反時は `<sxmml-value-error>`。
(define (sxmml-pmd-envelope-values envelope)
  (%pmd-definition-values "envelope" envelope %pmd-envelope-types %pmd-envelope-ranges "4, 5 or 6"))

(define (%pmd-definition-values kind obj types ranges expected)
  (let ([id (slot-ref obj 'id)]
        [type (slot-ref obj 'type)]
        [value (slot-ref obj 'value)])
    (unless (memq type types)
      (errorf <sxmml-value-error> "unsupported ~a type: ~a in ~a (supported: ~a)"
              kind type id (string-join (map symbol->string types) ", ")))
    (let* ([count (length value)] [range (assv count ranges)])
      (unless range
        (errorf <sxmml-value-error> "invalid ~a values: ~a has ~a value~a (expected ~a)"
                kind id count (if (= count 1) "" "s") expected))
      (for-each-with-index (^[i v r]
                  (unless (and (exact-integer? v) (<= (car r) v (cadr r)))
                    (errorf <sxmml-value-error> "invalid ~a ~a value ~a: ~s (expected an integer from ~a to ~a)"
                            kind id (+ i 1) v (car r) (cadr r))))
                value (cdr range))
      value)))

;; メタデータ表に非推奨キー `filename` が登録されていれば標準エラー出力へ警告を表示する。
(define (sxmml-pmd-check-obsolete-metadata metadata)
  (when (hash-table-get metadata 'filename #f)
    (format (current-error-port)
            "warning: metadata 'filename' is ignored; use the -o option of sxlc to set the output file\n")))

;; PMD の `MD`/`MDB`（`evolution` LFO）を表す IR クラス。
;; 共通最適化器で通常の `<sxmml-mml-lfo>` と同じキーへまとめられないよう、最適化キーを持たない `<sxmml-mml-track-setting>` を継承する。
(define-class <sxmml-pmd-lfo-evolution> (<sxmml-mml-track-setting>)
  ([channel :init-keyword :channel :init-value #f]))

;; PMD の `H` コマンド（ハードウェア LFO のパート別 PMS・AMS 設定、`value` は `(pms . ams)`）を表す IR クラス。
;; `sxmml-ir-setting-key`・`sxmml-ir-state-key` に `'pmd-hardware-lfo` を登録し Pass 1・Pass 2 に参加する。
(define-class <sxmml-pmd-hardware-lfo> (<sxmml-mml-track-setting>) ())
;; PMD4 の `#D` コマンド（ハードウェア LFO のパート別ディレイ、`value` は 0～255、`id` は元 LFO 定義 ID）を表す IR クラス。
;; `sxmml-ir-setting-key`・`sxmml-ir-state-key` に `'pmd-hardware-lfo-delay` を登録し Pass 1・Pass 2 に参加する。
(define-class <sxmml-pmd-hardware-lfo-delay> (<sxmml-mml-track-setting>)
  ([id :init-keyword :id :init-value #f]))

;; PMD4 の `s` コマンド（FM スロット選択・マスク 0～15）を表す IR クラス。
;; `sxmml-ir-setting-key`・`sxmml-ir-state-key` に `'pmd-slot-mask` を登録し Pass 1・Pass 2・反復圧縮に参加する。
(define-class <sxmml-pmd-slot-mask> (<sxmml-mml-track-setting>) ())

(define-method sxmml-ir-setting-key ((obj <sxmml-pmd-hardware-lfo>)) 'pmd-hardware-lfo)
(define-method sxmml-ir-setting-key ((obj <sxmml-pmd-hardware-lfo-delay>)) 'pmd-hardware-lfo-delay)
(define-method sxmml-ir-setting-key ((obj <sxmml-pmd-slot-mask>)) 'pmd-slot-mask)
(define-method sxmml-ir-state-key ((obj <sxmml-pmd-hardware-lfo>)) 'pmd-hardware-lfo)
(define-method sxmml-ir-state-key ((obj <sxmml-pmd-hardware-lfo-delay>)) 'pmd-hardware-lfo-delay)
(define-method sxmml-ir-state-key ((obj <sxmml-pmd-slot-mask>)) 'pmd-slot-mask)

;; 現在の登録環境にあるトラック `track` へ、スロット番号リスト `slots`（1～4 の重複なし正確な整数リスト）に対応する
;; `<sxmml-pmd-slot-mask>` を登録する。型・範囲・重複違反は `<sxmml-value-error>`、未登録トラックは `<sxmml-reference-error>`。
(define (sxmml-pmd-slot-set! track slots)
  (unless (symbol? track)
    (errorf <sxmml-value-error> "invalid track name: ~s (expected a symbol)" track))
  (let1 context (make-condition <sxmml-track-context> 'track-name track)
    (guard (e [(sxmml-error? e) (raise (sxmml-error-with-context e context))])
      (unless (sxmml-track-get track)
        (errorf <sxmml-reference-error> "undefined track: ~a" track))
      (unless (list? slots)
        (errorf <sxmml-value-error> "invalid slot list: ~s (expected a list of integers from 1 to 4)" slots))
      (let1 mask
          (fold (^[n m]
                  (unless (and (exact-integer? n) (<= 1 n 4))
                    (errorf <sxmml-value-error> "invalid slot number: ~s (expected an integer from 1 to 4)" n))
                  (let1 bit (ash 1 (- n 1))
                    (when (logtest m bit)
                      (errorf <sxmml-value-error> "duplicate slot number: ~s" n))
                    (logior m bit)))
                0 slots)
        (sxmml-ir-register! (list (make <sxmml-pmd-slot-mask> :value mask)) track)))))

(define (%pmd-hardware-part-command? obj)
  (and (is-a? obj <sxmml-mml-lfo-command>)
       (eq? (slot-ref obj 'channel) 'hardware)))

(define (%pmd-hardware-lfo-command? obj)
  (or (is-a? obj <sxmml-mml-hardware-lfo>)
      (is-a? obj <sxmml-pmd-hardware-lfo>)
      (is-a? obj <sxmml-pmd-hardware-lfo-delay>)
      (%pmd-hardware-part-command? obj)))

;; channel = 'hardware の LFO 設定・スイッチを反復・L 跨ぎの到達状態解析で
;; <sxmml-pmd-hardware-lfo> / <sxmml-pmd-hardware-lfo-delay> へ解決する。
(define (%pmd-resolve-hardware-lfo ir lfos)
  (define (lookup-part id)
    (let1 lfo (and lfos (hash-table-get lfos id #f))
      (unless lfo
        (errorf <sxmml-reference-error> "undefined LFO: ~a" id))
      (let1 vals (sxmml-pmd-hardware-lfo-values lfo)
        (list id (car vals) (cadr vals) (if (= (length vals) 3) (caddr vals) #f)))))
  (define (part-nodes def)
    (match-let1 (id pms ams delay) def
      (let1 base (make <sxmml-pmd-hardware-lfo> :value (cons pms ams))
        (if delay
          (list base (make <sxmml-pmd-hardware-lfo-delay> :value delay :id id))
          (list base)))))
  (define (off-nodes)
    (list (make <sxmml-pmd-hardware-lfo> :value '(0 . 0))))
  (define (join-val a b)
    (cond [(equal? a b) a] [else 'ambiguous]))
  (define (state-join s1 s2)
    (cons (join-val (car s1) (car s2))
          (join-val (cdr s1) (cdr s2))))
  (define (parse-seq xs)
    (let loop ([rest xs] [acc '()])
      (cond [(null? rest) (values (reverse! acc) rest)]
            [(is-a? (car rest) <sxmml-mml-repeat-start>)
             (receive (front stop) (parse-seq (cdr rest))
               (let1 escape (and (pair? stop) (is-a? (car stop) <sxmml-mml-repeat-break>) (car stop))
                 (receive (back tail) (if escape (parse-seq (cdr stop)) (values '() stop))
                   (unless (and (pair? tail) (is-a? (car tail) <sxmml-mml-repeat-end>))
                     (error <sxmml-value-error> "missing PMD repeat end"))
                   (loop (cdr tail)
                         (cons (list 'repeat (car rest) front escape back (car tail)) acc)))))]
            [(or (is-a? (car rest) <sxmml-mml-repeat-break>)
                 (is-a? (car rest) <sxmml-mml-repeat-end>))
             (values (reverse! acc) rest)]
            [else (loop (cdr rest) (cons (car rest) acc))])))
  (define (repeat-fixpoint front escape back n entry)
    (if (<= n 1)
      (let1 f-out (transfer-seq front entry)
        (values entry f-out f-out))
      (if (= n 2)
        (let* ([f1 (transfer-seq front entry)]
               [b1 (transfer-seq back f1)]
               [f-in (state-join entry b1)]
               [f2 (transfer-seq front b1)])
          (values f-in f1 f2))
        (let loop ([f-in entry])
          (let* ([f-out (transfer-seq front f-in)]
                 [b-out (transfer-seq back f-out)]
                 [next (state-join entry b-out)])
            (if (equal? next f-in)
              (values f-in f-out (if escape (transfer-seq front b-out) b-out))
              (loop next)))))))
  (define (transfer-seq nodes state)
    (let loop ([rest nodes] [st state])
      (match rest
        [() st]
        [(('repeat _ front escape back end) . tail)
         (receive (_ _ exit) (repeat-fixpoint front escape back (slot-ref end 'value) st)
           (loop tail exit))]
        [(obj . tail)
         (cond [(and (is-a? obj <sxmml-mml-lfo>) (eq? (slot-ref obj 'channel) 'hardware))
                (let* ([def (lookup-part (slot-ref obj 'value))]
                       [paired (and (pair? tail)
                                    (is-a? (car tail) <sxmml-mml-lfo-switch>)
                                    (eq? (slot-ref (car tail) 'channel) 'hardware)
                                    (car tail))])
                  (if paired
                    (loop (cdr tail) (cons (slot-ref paired 'value) def))
                    (loop tail (cons (car st) def))))]
               [(and (is-a? obj <sxmml-mml-lfo-switch>) (eq? (slot-ref obj 'channel) 'hardware))
                (loop tail (cons (slot-ref obj 'value) (cdr st)))]
               [else (loop tail st)])])))
  (define (emit-seq nodes state)
    (let loop ([rest nodes] [st state] [rev '()])
      (match rest
        [() (reverse! rev)]
        [(('repeat start front escape back end) . tail)
         (receive (f-in b-in exit) (repeat-fixpoint front escape back (slot-ref end 'value) st)
           (let* ([f-out (emit-seq front f-in)]
                  [b-out (if escape (emit-seq back b-in) '())]
                  [chunk (append (list start) f-out (if escape (cons escape b-out) '()) (list end))])
             (loop tail exit (fold cons rev chunk))))]
        [(obj . tail)
         (cond [(and (is-a? obj <sxmml-mml-lfo>) (eq? (slot-ref obj 'channel) 'hardware))
                (let* ([def (lookup-part (slot-ref obj 'value))]
                       [paired (and (pair? tail)
                                    (is-a? (car tail) <sxmml-mml-lfo-switch>)
                                    (eq? (slot-ref (car tail) 'channel) 'hardware)
                                    (car tail))])
                  (cond [paired
                         (let1 on? (slot-ref paired 'value)
                           (loop (cdr tail) (cons on? def)
                                 (fold cons rev (if on? (part-nodes def) (off-nodes)))))]
                        [(eq? (car st) 'ambiguous)
                         (error <sxmml-value-error> "ambiguous PMD hardware LFO switch state")]
                        [(car st)
                         (loop tail (cons #t def) (fold cons rev (part-nodes def)))]
                        [else
                         (loop tail (cons #f def) rev)]))]
               [(and (is-a? obj <sxmml-mml-lfo-switch>) (eq? (slot-ref obj 'channel) 'hardware))
                (if (slot-ref obj 'value)
                  (let1 def (cdr st)
                    (cond [(not def)
                           (error <sxmml-value-error> "hardware LFO switch on requires a hardware LFO setting first")]
                          [(eq? def 'ambiguous)
                           (error <sxmml-value-error> "ambiguous PMD hardware LFO definition")]
                          [else
                           (loop tail (cons #t def) (fold cons rev (part-nodes def)))]))
                  (loop tail (cons #f (cdr st)) (fold cons rev (off-nodes))))]
               [else (loop tail st (cons obj rev))])])))
  (receive (tree rest) (parse-seq ir)
    (unless (null? rest)
      (error <sxmml-value-error> "unexpected PMD repeat delimiter"))
    (receive (prefix tail) (break (cut is-a? <> <sxmml-mml-loop>) tree)
      (let* ([initial (cons #t #f)]
             [head (emit-seq prefix initial)])
        (if (null? tail)
          head
          (let* ([entry (transfer-seq prefix initial)]
                 [body (cdr tail)]
                 [loop-in (let loop ([cur entry])
                            (let1 next (state-join entry (transfer-seq body cur))
                              (if (equal? next cur) cur (loop next))))])
            (append! head (cons (car tail) (emit-seq body loop-in)))))))))

;; LFO 命令の省略チャンネル (#f) を 'A へ非破壊で正規化する。
;; 'A・'B および不正値は変更せず、出力側の検査へ委ねる。
(define (%pmd-canonical-lfo obj)
  (if (slot-ref obj 'channel)
    obj
    (rlet1 result (allocate-instance (class-of obj) ())
      (for-each (^[definition]
                  (let1 slot (slot-definition-name definition)
                    (when (and (eq? (slot-definition-allocation definition) :instance)
                               (slot-bound? obj slot))
                      (slot-set! result slot (slot-ref obj slot)))))
                (class-slots (class-of obj)))
      (slot-set! result 'channel 'A))))

;; PMD 向けの IR 前処理を行う。非 FM トラックでのハードウェア LFO・スロット選択の拒否、
;; `channel = 'hardware` の不動点解決（`<sxmml-pmd-hardware-lfo>`・`<sxmml-pmd-hardware-lfo-delay>` 化）、
;; `evolution` LFO の `<sxmml-pmd-lfo-evolution>` 化、省略チャンネル `#f` の `'A` 正規化を行う（入力は変更しない）。
(define (sxmml-pmd-ir-prepare ir env :optional (source #f))
  (when (and source (not (memq source '(opn fm3ex)))
             (any %pmd-hardware-lfo-command? ir))
    (errorf <sxmml-value-error> "hardware LFO is only supported on FM (opn, fm3ex) tracks (got ~a)" source))
  (when (and source (not (memq source '(opn fm3ex)))
             (any (cut is-a? <> <sxmml-pmd-slot-mask>) ir))
    (errorf <sxmml-value-error> "slot mask is only supported on FM (opn, fm3ex) tracks (got ~a)" source))
  (let* ([lfos (slot-ref env 'lfo)]
         [ir1 (if (any %pmd-hardware-part-command? ir)
                (%pmd-resolve-hardware-lfo ir lfos)
                ir)])
    (define (evolution? obj)
      (and (is-a? obj <sxmml-mml-lfo>)
           (and-let1 def (hash-table-get lfos (slot-ref obj 'value) #f)
             (eq? (slot-ref def 'type) 'evolution))))
    (define (omitted-channel-lfo? obj)
      (and (or (is-a? obj <sxmml-mml-lfo-command>)
               (is-a? obj <sxmml-pmd-lfo-evolution>))
           (not (slot-ref obj 'channel))))
    (if (any (^[obj] (or (evolution? obj) (omitted-channel-lfo? obj))) ir1)
      (map (^[obj]
             (cond [(evolution? obj)
                    (make <sxmml-pmd-lfo-evolution>
                      :value (slot-ref obj 'value)
                      :channel (or (slot-ref obj 'channel) 'A))]
                   [(omitted-channel-lfo? obj)
                    (%pmd-canonical-lfo obj)]
                   [else obj]))
           ir1)
      ir1)))

(define %pmd-repeat-depth-max 32)

;; FM3EX 使用時の C・拡張パートおよびスロット選択を含む FM トラックでは、
;; 明示した音色指定（@）を Pass 1・Pass 2 の整理対象から外して保持する。
(define (%pmd-non-voice-target? obj)
  (not (is-a? obj <sxmml-mml-voice>)))

;; 選択済みトラック列 `tracks` の各 IR へ前処理と最適化（FM3EX 使用時の C・FM3EX やスロット選択使用トラックの `@` 保護、
;; 必要に応じた並列反復圧縮）を行い、固定・FM3EX・PPZ8 順に `(emit index part source track ir)` を呼ぶ。
(define (sxmml-pmd-for-each-track-ir emit tracks env)
  (define level (slot-ref env 'optimize))
  (define jobs (slot-ref env 'jobs))
  (define fm3ex-parts (sxmml-pmd-fm3ex-parts tracks))
  (define ppz-parts (sxmml-pmd-ppz-parts tracks))
  (define has-fm3ex? (pair? fm3ex-parts))
  (define specs (append %pmd-parts
                        (map (cut list <> 'fm3ex) fm3ex-parts)
                        (map (cut list <> 'ppz8) ppz-parts)))
  (define prepared
    (map (^[spec t] (if t (sxmml-pmd-ir-prepare (slot-ref t 'ir) env (cadr spec)) '()))
         specs tracks))
  (define protects
    (map (^[spec ir]
           (or (and has-fm3ex? (or (eq? (car spec) 'C) (eq? (cadr spec) 'fm3ex)))
               (any (cut is-a? <> <sxmml-pmd-slot-mask>) ir)))
         specs prepared))
  (define (output i spec track commands)
    (emit i (car spec) (cadr spec) track commands))
  (define (task track ir protect?)
    (and (pair? ir)
         (cut sxmml-pmd-ir-optimize ir level (slot-ref track 'name) protect?)))
  (cond [(= level 9)
         (for-each output (iota (length tracks)) specs tracks
                   (sxmml-run-compression-jobs (map task tracks prepared protects) jobs))]
        [(and (>= level 3) (> jobs 1) (> (count pair? prepared) 1))
         (let* ([optimized
                 (map (^[ir protect?]
                        (if (pair? ir)
                          (let1 target? (and protect? %pmd-non-voice-target?)
                            (sxmml-ir-optimize ir :local-target? target? :state-target? target?))
                          '()))
                      prepared protects)]
                [compressed
                 (sxmml-ir-compress-repeats-batch optimized :jobs jobs :expand-small (> level 3))])
           (for-each output (iota (length tracks)) specs tracks compressed))]
        [else
         (for-each (^[i spec t ir protect?]
                     (output i spec t (if t (sxmml-pmd-ir-optimize ir level #f protect?) '())))
                   (iota (length tracks)) specs tracks prepared protects)]))

;; 整列済み IR 列 `ir` へ最適化レベル `level`（0～4, 9）に応じた最適化を適用して返す（入力は変更しない）。
;; `protect-voice?` が真または `<sxmml-pmd-slot-mask>` を含む場合は `<sxmml-mml-voice>` を整理・冗長除去の対象外とする。
(define (sxmml-pmd-ir-optimize ir level :optional (track-name #f) (protect-voice? #f))
  (define (warn count)
    (format (current-error-port)
            "warning: ~afull-width repeat search over ~a elements may take a long time. Press Ctrl-C to interrupt. If there is no response, press Ctrl-C again.\n"
            (if track-name (format #f "track ~a: " track-name) "") count))
  (let1 target? (and (or protect-voice? (any (cut is-a? <> <sxmml-pmd-slot-mask>) ir))
                     %pmd-non-voice-target?)
    (cond [(<= level 0) ir]
          [(= level 9) (sxmml-ir-optimize-full-repeat ir warn %pmd-repeat-depth-max target? target?)]
          [(= level 1) (sxmml-ir-optimize-local ir :target? target?)]
          [(= level 2) (sxmml-ir-optimize ir :local-target? target? :state-target? target?)]
          [(= level 3) (sxmml-ir-optimize-with-repeats ir :local-target? target? :state-target? target?)]
          [else (sxmml-ir-optimize-with-repeat-expansion ir :local-target? target? :state-target? target?)])))
