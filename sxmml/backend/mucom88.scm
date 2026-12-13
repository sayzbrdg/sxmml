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

(define-module sxmml.backend.mucom88
  (use srfi.1)
  (use util.match)
  (use gauche.sequence)
  (use sxmml.classes)
  (use sxmml.environment)
  (use sxmml.voice)
  (use sxmml.optimizer)
  (use sxmml.backend-util)
  (export <sxmml-mucom88-lfo-set>
          sxmml-mucom88-setup! sxmml-mucom88-tracks-rename-native!
          sxmml-mucom88-tracks-select sxmml-mucom88-ir-prepare
          sxmml-mucom88-ir-optimize sxmml-mucom88-for-each-track-ir
          sxmml-mucom88-default-osc-speed sxmml-mucom88-track-prepare
          <sxmml-mucom88-fm-voices> sxmml-mucom88-fm-voice-number! sxmml-mucom88-for-each-fm-voice
          sxmml-mucom88-pcm-voice-number sxmml-mucom88-lfo-values
          sxmml-mucom88-hardware-osc-values sxmml-mucom88-hardware-lfo-values
          sxmml-mucom88-envelope-values sxmml-mucom88-metadata-entries))
(select-module sxmml.backend.mucom88)

;; 最適化前に到達状態と同一時刻内の先頭スイッチ吸収を解決した MUCOM88 ソフトウェア LFO 設定命令クラス。
;; `sxmml-ir-setting-key` / `sxmml-ir-state-key` には登録しない（Pass 1 境界かつ Pass 2 対象外）。
;; `value`（継承）は LFO 定義 ID、`channel` は正規化済みチャンネル（`'A`）、
;; `enabled` は実行後の有効状態（`#f` のとき出力側で `MF0` を補う）。
(define-class <sxmml-mucom88-lfo-set> (<sxmml-mml-track-setting>)
  ([channel :init-keyword :channel :init-value 'A]
   [enabled :init-keyword :enabled :init-value #t]))

;; (PMD互換パート名 MUCOM88出力パート名 音源種別 既定volume-delta)
(define %mucom88-parts
  '((A A opn 4) (B B opn 4) (C C opn 4)
    (D H opn 4) (E I opn 4) (F J opn 4)
    (G D ssg 1) (H E ssg 1) (I F ssg 1)
    (J K pcm 16) (L G rhythm 1)))

(define %mucom88-repeat-depth-max 16)
(define %mucom88-fm-voice-max 32)

;; PMD モードと同一の 11 トラック構成（`A`～`F`: `opn`・`volume-delta 4`、`G`～`I`: `ssg`・`1`、
;; `J`: `pcm`・`16`、`L`: `rhythm`・`1`）を現在の楽曲環境へ登録する。
(define (sxmml-mucom88-setup!)
  (for-each (match-lambda
              [(part _ source delta)
               (sxmml-track-set! part :part part :sound-source source :volume-delta delta)])
            %mucom88-parts))

;; 現在の楽曲環境のトラック表から `:part` が PMD 互換パート（`A`～`J`・`L`）のトラックを
;; MUCOM88 出力パート名（`A`～`C`・`H`～`J`・`D`～`F`・`K`・`G`）へ一括改名する（`:part` や IR は保持、冪等）。
;; 移動先と同名の無関係トラックが存在する場合は `<sxmml-value-error>`。
(define (sxmml-mucom88-tracks-rename-native!)
  (let* ([table (slot-ref (sxmml-environment) 'track)]
         [moves
          (filter-map
           (^[entry]
             (let* ([name (car entry)] [ctx (cdr entry)]
                    [spec (assq (slot-ref ctx 'part) %mucom88-parts)]
                    [target (and spec (cadr spec))])
               (and target (not (eq? name target)) (list name target ctx))))
           (hash-table->alist table))]
         [sources (map car moves)])
    (for-each
     (match-lambda
       [(old target _)
        (when (and (hash-table-exists? table target) (not (memq target sources)))
          (errorf <sxmml-value-error>
                  "cannot rename track ~a to ~a: track ~a already exists" old target target))])
     moves)
    (for-each (match-lambda [(old _ _) (hash-table-delete! table old)]) moves)
    (for-each (match-lambda
                [(_ target ctx)
                 (slot-set! ctx 'track target)
                 (hash-table-put! table target ctx)])
              moves)))

;; 出力環境 `env` から MUCOM88 対象トラックを選び、`(出力トラック MUCOM88出力パート 音源種別)` のリストを返す。
;; 明示 `:part` と暗黙同名トラックの衝突・音源種別不一致は `<sxmml-value-error>`、未対応音源は警告して除外する。
(define (sxmml-mucom88-tracks-select env :optional (backend 'mucom88-source))
  (define tracks (make-hash-table eq-comparator))
  (define (select part source)
    (let* ([explicit (hash-table-find tracks (^[name track] (and (eq? part (slot-ref track 'part)) track)))]
           [named (hash-table-get tracks part #f)]
           [implicit (and named (not (slot-ref named 'part)) named)]
           [track (or explicit implicit)])
      (when (and explicit implicit)
        (errorf <sxmml-value-error> "conflicting MUCOM88 part ~s: track ~s (implicit) and track ~s (explicit)"
                part part (slot-ref explicit 'name)))
      (when track
        (let1 requested (slot-ref track 'sound-source)
          (when (and requested (not (eq? requested source)))
            (errorf <sxmml-value-error> "invalid track ~s sound-source: ~s (expected ~s for part ~s)"
                    (slot-ref track 'name) requested source part))))
      track))
  (hash-table-for-each
   (slot-ref env 'track)
   (^[name track]
     (let1 kind (slot-ref track 'sound-source)
       (if (or (not kind) (memq kind '(opn ssg pcm rhythm)))
         (hash-table-put! tracks name track)
         (sxmml-backend-warn-ignored-track backend track)))))
  (filter-map
   (match-lambda
     [(part mucom-part source _)
      (and-let1 track (select part source)
        (list track mucom-part source))])
   %mucom88-parts))

;; MUCOM88 では共有レジスタ 0x22 に作用する H および LFO 関連命令全体（ソフトウェア・ハードウェア）を
;; Pass 1（順序並べ替え・畳み込み）と Pass 2（冗長除去）の両方の対象外とする。
(define (%mucom88-optimize-target? obj)
  (not (or (is-a? obj <sxmml-mml-hardware-lfo>)
           (is-a? obj <sxmml-mml-lfo-command>))))

(define (%canonical-lfo obj)
  (let1 ch (slot-ref obj 'channel)
    (cond [(not ch) (sxmml-backend-ir-copy obj 'channel 'A)]
          [(memq ch '(A hardware)) obj]
          [else (errorf <sxmml-value-error> "invalid MUCOM88 LFO channel: ~s (expected #f, A or hardware)" ch)])))

(define (%normalize-lfo-tree tree)
  (sxmml-backend-repeat-tree-map
   (^[obj] (if (is-a? obj <sxmml-mml-lfo-command>) (%canonical-lfo obj) obj))
   tree))

;; IR 列 `ir` の反復構造・回数（1～255）・入れ子上限（16 段）・`L` 位置と LFO チャンネル（`#f` → `'A`）を検査・正規化し、
;; ソフトウェア LFO 命令を含む場合は到達状態解析と先頭スイッチ吸収により `<sxmml-mucom88-lfo-set>` へ変換して平坦 IR 列を返す。
;; 反復構造・チャンネル・曖昧な LFO 状態の違反は `<sxmml-value-error>`。
(define (sxmml-mucom88-ir-prepare ir)
  (let1 tree (sxmml-backend-repeat-tree-parse ir "MUCOM88" :max-depth %mucom88-repeat-depth-max)
    (if (any (^[obj] (and (is-a? obj <sxmml-mml-lfo-command>)
                          (not (sxmml-backend-hardware-lfo-command? obj))))
             ir)
      (sxmml-backend-repeat-tree-flatten (%lfo-resolve (%normalize-lfo-tree tree)))
      ir)))

(define (%ir-optimize-prepared normalized level track-name)
  (sxmml-backend-ir-optimize normalized level
                             :track-name track-name
                             :max-depth %mucom88-repeat-depth-max
                             :local-target? %mucom88-optimize-target?
                             :state-target? %mucom88-optimize-target?))

;; `sxmml-mucom88-ir-prepare` で前処理した IR 列へ、最適化レベル `level`（0～4, 9、反復深さ上限 16）に応じた最適化を適用する。
;; ハードウェア・ソフトウェア双方の LFO 命令は Pass 1・Pass 2 の対象外とする。`level = 9` で 3,072 要素超は標準エラーへ警告する。
(define (sxmml-mucom88-ir-optimize ir level :optional (track-name #f))
  (%ir-optimize-prepared (sxmml-mucom88-ir-prepare ir) level track-name))

;; 採用トラック列 `tracks` の各 IR へ前処理と最適化（必要に応じ並列反復圧縮）を行い、
;; `(emit part source track ir)` を順に呼ぶ。エラー発生時は `<sxmml-track-context>` を付加する。
(define (sxmml-mucom88-for-each-track-ir emit tracks env)
  (define level (slot-ref env 'optimize))
  (define jobs (slot-ref env 'jobs))
  (define prepared
    (map (match-lambda
           [(track part source)
            (let1 ir (slot-ref track 'ir)
              (if (pair? ir)
                (sxmml-backend-with-track-context track (cut sxmml-mucom88-ir-prepare ir))
                '()))])
         tracks))
  (define (task row ir)
    (and (pair? ir)
         (let1 track (car row)
           (cut sxmml-backend-with-track-context track
                (cut %ir-optimize-prepared ir level (slot-ref track 'name))))))
  (cond [(= level 9)
         (for-each (^[row ir]
                     (match-let1 (track part source) row
                       (emit part source track ir)))
                   tracks
                   (sxmml-run-compression-jobs (map task tracks prepared) jobs))]
        [(and (>= level 3) (> jobs 1) (> (count pair? prepared) 1))
         (let* ([optimized
                 (map (^[row ir]
                        (if (pair? ir)
                          (sxmml-backend-with-track-context (car row)
                                                            (cut sxmml-ir-optimize ir
                                                                 :local-target? %mucom88-optimize-target?
                                                                 :state-target? %mucom88-optimize-target?))
                          '()))
                      tracks prepared)]
                [compressed
                 (sxmml-run-compression-jobs
                  (map (^[row ir]
                         (and (pair? ir)
                              (cut sxmml-backend-with-track-context (car row)
                                   (cut sxmml-ir-compress-repeats ir
                                        :expand-small (> level 3)
                                        :max-depth %mucom88-repeat-depth-max))))
                       tracks optimized)
                  jobs)])
           (for-each (^[row ir]
                       (match-let1 (track part source) row
                         (emit part source track ir)))
                     tracks compressed))]
        [else
         (for-each (^[row ir]
                     (match-let1 (track part source) row
                       (emit part source track
                             (if (pair? ir)
                               (sxmml-backend-with-track-context track (cut %ir-optimize-prepared ir level (slot-ref track 'name)))
                               '()))))
                   tracks prepared)]))

;;;
;;; FM音色（初出順に 1〜32 を採番。@0は使用不可）
;;;

;; 参照された FM 音色の採番表（1～32）と順序ベクタを保持するクラス。
(define-class <sxmml-mucom88-fm-voices> ()
  ([definitions :init-keyword :definitions]
   [numbers :init-form (make-hash-table eq-comparator)]
   [ordered :init-form (make-vector %mucom88-fm-voice-max #f)]))

;; `voices` の `opn` 定義表から `id` を引き、初出順に 1～32 の番号を割り当てて返す（`@0` は不使用）。
;; 未定義参照は `<sxmml-reference-error>`、33 音色目以上は `<sxmml-value-error>`。
(define (sxmml-mucom88-fm-voice-number! voices id)
  (let1 numbers (slot-ref voices 'numbers)
    (or (hash-table-get numbers id #f)
        (let* ([voice (sxmml-backend-table-lookup (slot-ref voices 'definitions) id "voice")]
               [count (hash-table-num-entries numbers)])
          (when (>= count %mucom88-fm-voice-max)
            (errorf <sxmml-value-error> "too many MUCOM88 FM voices: ~a (max ~d)"
                    (+ count 1) %mucom88-fm-voice-max))
          (let1 number (+ count 1)
            (vector-set! (slot-ref voices 'ordered) count voice)
            (hash-table-put! numbers id number)
            number)))))

;; 採番済みの FM 音色を 1 番から順に `(proc number voice)` へ渡し、採番件数を返す。
(define (sxmml-mucom88-for-each-fm-voice proc voices)
  (let ([count (hash-table-num-entries (slot-ref voices 'numbers))]
        [ordered (slot-ref voices 'ordered)])
    (dotimes (i count)
      (proc (+ i 1) (vector-ref ordered i)))
    count))

;;;
;;; 値検証（PCM・LFO・エンベロープ・メタデータ）
;;;

;; `pcm` 音色表の単一整数定義または数値シンボルから ADPCM 音色番号（0～255）を解決して返す。
;; 未定義シンボルは `<sxmml-reference-error>`、不正形式や範囲外は `<sxmml-value-error>`。
(define (sxmml-mucom88-pcm-voice-number env name)
  (if-let1 voice (and-let* ([table (sxmml-voice-table-find env 'pcm)])
                   (hash-table-get table name #f))
    (let1 value (slot-ref voice 'value)
      (if (exact-integer? value)
        (sxmml-backend-bounded-integer "PCM voice number" value 0 255)
        (errorf <sxmml-value-error> "invalid MUCOM88 PCM definition ~a: ~s (expected an integer from 0 to 255)"
                name value)))
    (if-let1 n (and (symbol? name) (string->number (symbol->string name)))
      (sxmml-backend-bounded-integer "PCM voice number" n 0 255)
      (errorf <sxmml-reference-error> "undefined PCM voice: ~a" name))))

;; `<sxmml-lfo>` の種類（`default`・`triangle`）と 4 値（`delay` 0～255・`clock` 0～255・`amp` −32768～32767・`count` −128～255）を検査して返す。
;; 違反時は `<sxmml-value-error>`。
(define (sxmml-mucom88-lfo-values lfo)
  (let ([id (slot-ref lfo 'id)] [type (slot-ref lfo 'type)] [data (slot-ref lfo 'value)])
    (unless (memq type '(default triangle))
      (errorf <sxmml-value-error> "unsupported MUCOM88 LFO type: ~s in ~a (supported: default, triangle)" type id))
    (unless (and (list? data) (= (length data) 4))
      (errorf <sxmml-value-error> "invalid MUCOM88 LFO values: ~a has ~a values (expected 4)" id (length data)))
    (match-let1 (delay clock amp count) data
      (list (sxmml-backend-bounded-integer "LFO delay" delay 0 255)
            (sxmml-backend-bounded-integer "LFO clock" clock 0 255)
            (sxmml-backend-bounded-integer "LFO amplitude" amp -32768 32767)
            (sxmml-backend-bounded-integer "LFO count" count -128 255)))))

;; `<sxmml-lfo>` の種類（`opna-osc`）と 2 値（`enable` 0～1・`speed` 0～7）を検査して返す。違反時は `<sxmml-value-error>`。
(define (sxmml-mucom88-hardware-osc-values lfo)
  (let ([id (slot-ref lfo 'id)] [type (slot-ref lfo 'type)] [data (slot-ref lfo 'value)])
    (unless (eq? type 'opna-osc)
      (errorf <sxmml-value-error>
              "unsupported MUCOM88 hardware LFO oscillator type: ~s in ~a (supported: opna-osc)" type id))
    (unless (and (list? data) (= (length data) 2))
      (errorf <sxmml-value-error>
              "invalid MUCOM88 hardware LFO oscillator values: ~a has ~a values (expected 2)"
              id (if (list? data) (length data) data)))
    (match-let1 (enable speed) data
      (list (sxmml-backend-bounded-integer "hardware LFO enable" enable 0 1)
            (sxmml-backend-bounded-integer "hardware LFO speed" speed 0 7)))))

;; `<sxmml-lfo>` の種類（`hardware`）と 2 値（`pms` 0～7・`ams` 0～3）を検査して返す。
;; 3 値定義（PMD4 のディレイ付き）や種類・範囲違反は `<sxmml-value-error>`。
(define (sxmml-mucom88-hardware-lfo-values lfo)
  (let ([id (slot-ref lfo 'id)] [type (slot-ref lfo 'type)] [data (slot-ref lfo 'value)])
    (unless (eq? type 'hardware)
      (errorf <sxmml-value-error>
              "unsupported MUCOM88 hardware LFO type: ~s in ~a (supported: hardware)" type id))
    (unless (and (list? data) (= (length data) 2))
      (errorf <sxmml-value-error>
              "invalid MUCOM88 hardware LFO values: ~a has ~a values (expected 2)"
              id (if (list? data) (length data) data)))
    (match-let1 (pms ams) data
      (list (sxmml-backend-bounded-integer "hardware LFO PMS" pms 0 7)
            (sxmml-backend-bounded-integer "hardware LFO AMS" ams 0 3)))))

;; 選択済み `opn` トラックの未最適化 IR から `<sxmml-mml-hardware-lfo>` を全走査・検査し、
;; `enable = 1` の `speed` が 1 種類ならその整数、0 種類なら `#f`、2 種類以上なら `'ambiguous` を返す。
;; 未定義 ID は `<sxmml-reference-error>`、値違反は `<sxmml-value-error>`。
(define (sxmml-mucom88-default-osc-speed env tracks)
  (let1 speeds '()
    (for-each
     (match-lambda
       [(track _ source)
        (when (eq? source 'opn)
          (sxmml-backend-with-track-context
           track
           (^[]
             (for-each
              (^[obj]
                (when (is-a? obj <sxmml-mml-hardware-lfo>)
                  (match-let1 (enable speed)
                      (sxmml-mucom88-hardware-osc-values
                       (sxmml-backend-table-lookup (slot-ref env 'lfo) (slot-ref obj 'value) "LFO"))
                    (when (and (= enable 1) (not (memv speed speeds)))
                      (push! speeds speed)))))
              (slot-ref track 'ir)))))])
     tracks)
    (cond [(null? speeds) #f]
          [(null? (cdr speeds)) (car speeds)]
          [else 'ambiguous])))

;; `<sxmml-envelope>` の種類（`default`）と 6 値（各 0～255）を検査して返す。違反時は `<sxmml-value-error>`。
(define (sxmml-mucom88-envelope-values envelope)
  (let ([id (slot-ref envelope 'id)] [type (slot-ref envelope 'type)] [data (slot-ref envelope 'value)])
    (unless (eq? type 'default)
      (errorf <sxmml-value-error> "unsupported MUCOM88 envelope type: ~s in ~a (supported: default)" type id))
    (unless (and (list? data) (= (length data) 6))
      (errorf <sxmml-value-error> "invalid MUCOM88 envelope values: ~a has ~a values (expected 6)" id (length data)))
    (map (cut sxmml-backend-bounded-integer "envelope value" <> 0 255) data)))

;; メタデータ表から `(タグ名 . 値文字列)` リストを既定順（`title`・`composer`・`author`/`creator`・`date`・`memo`・`pcmfile`・`driver`）で返す。
;; `author`/`creator` の併用・改行混入・非文字列値は `<sxmml-value-error>`。
(define (sxmml-mucom88-metadata-entries metadata)
  (define (check-line key value)
    (unless (and (string? value) (not (#/[\r\n]/ value)))
      (errorf <sxmml-value-error> "invalid MUCOM88 metadata ~a: ~s (expected a single-line string)" key value))
    value)
  (when (and (hash-table-exists? metadata 'author) (hash-table-exists? metadata 'creator))
    (error <sxmml-value-error> "conflicting MUCOM88 metadata: both author and creator are defined"))
  (let1 entries '()
    (define (add! tag value) (push! entries (cons tag value)))
    (for-each
     (match-lambda
       [(key tag)
        (when (hash-table-exists? metadata key)
          (let1 v (hash-table-get metadata key)
            (cond [(eq? key 'memo)
                   (let1 items (if (list? v) v (list v))
                     (unless (and (list? items) (every string? items))
                       (errorf <sxmml-value-error> "invalid MUCOM88 metadata memo: ~s" v))
                     (for-each (^[s] (add! tag (check-line key s))) items))]
                  [else (add! tag (check-line key v))])))])
     '((title "title") (composer "composer") (author "author") (creator "author")
       (date "date") (memo "comment") (pcmfile "pcm") (driver "driver")))
    (reverse! entries)))

;;;
;;; ソフトウェア LFO 到達状態解析
;;;

;; 1系統（A へ正規化済み）、初期状態は有効 = 2。
;; 効果: 0=変化なし, 1=無効, 2=有効。到達状態: 3=有効/無効が混在, #f=到達しない。

(define (%lfo-after effect state)
  (and state (if (zero? effect) state effect)))

(define (%lfo-join a b)
  (cond [(not a) b] [(not b) a] [else (logior a b)]))

(define (%lfo-region nodes)
  (define (sequence regions)
    (cons (fold (^[r s] (%lfo-after (car r) s)) 0 regions)
          (^[entry]
            (let loop ([rs regions] [state entry] [rev '()])
              (if (null? rs) (reverse! rev)
                  (let1 r (car rs)
                    (loop (cdr rs) (%lfo-after (car r) state)
                          (cons ((cdr r) state) rev))))))))
  (define (repeat-region start front escape back end)
    (let* ([f (%lfo-region front)] [b (%lfo-region back)]
           [cycle (%lfo-after (car b) (car f))]
           [n (slot-ref end 'value)])
      (cons (if (= n 1) (car f) (%lfo-after (car f) cycle))
            (^[s]
              (let* ([later (%lfo-after cycle s)]
                     [front-in (if (= n 1) s (%lfo-join s later))]
                     [back-in (case n [(1) #f] [(2) (%lfo-after (car f) s)]
                                    [else (%lfo-after (car f) front-in)])])
                (list 'repeat start ((cdr f) front-in) escape ((cdr b) back-in) end))))))
  (define (switch-effect obj)
    (if (slot-ref obj 'value) 2 1))
  (define (setting obj switch)
    (cons (if switch (switch-effect switch) 0)
          (^[s]
            (when (and (eqv? s 3) (not switch))
              (error <sxmml-value-error> "ambiguous MUCOM88 LFO switch state"))
            (make <sxmml-mucom88-lfo-set>
              :value (slot-ref obj 'value)
              :channel (slot-ref obj 'channel)
              :enabled (if switch (boolean (slot-ref switch 'value)) (eqv? s 2))))))
  (let loop ([xs nodes] [acc '()])
    (match xs
      [() (sequence (reverse! acc))]
      [(('repeat start f escape b end) . rest)
       (loop rest (cons (repeat-region start f escape b end) acc))]
      [(obj . rest)
       (cond [(and (is-a? obj <sxmml-mml-lfo-switch>)
                   (not (sxmml-backend-hardware-lfo-command? obj)))
              (loop rest (cons (cons (switch-effect obj) (^_ obj)) acc))]
             [(and (is-a? obj <sxmml-mml-lfo>)
                   (not (sxmml-backend-hardware-lfo-command? obj)))
              (receive (paired next-rest) (sxmml-backend-lfo-extract-paired-switch rest (slot-ref obj 'channel))
                (loop next-rest (cons (setting obj paired) acc)))]
             [else (loop rest (cons (cons 0 (^_ obj)) acc))])])))

(define (%lfo-resolve nodes)
  (receive (prefix tail) (break (cut is-a? <> <sxmml-mml-loop>) nodes)
    (let* ([first (%lfo-region prefix)] [initial 2]
           [head ((cdr first) initial)])
      (if (null? tail) head
          (let* ([cycle (%lfo-region (cdr tail))]
                 [entry (%lfo-after (car first) initial)])
            (append! head (cons (car tail) ((cdr cycle) (%lfo-join entry (%lfo-after (car cycle) entry))))))))))

;;;
;;; FMキャリアTL・移調・リズム7値音量の状態解決と必要時の有限反復展開
;;;

(define (%carrier-slots al)
  (case al
    [(0 1 2 3) '(4)]
    [(4) '(2 4)]
    [(5 6) '(2 3 4)]
    [(7) '(1 2 3 4)]
    [else (errorf <sxmml-value-error> "invalid AL: ~s (expected an integer from 0 to 7)" al)]))

(define (%fm-voice-carriers env id)
  (let1 voice (sxmml-backend-table-lookup (sxmml-voice-table-find env 'opn) id "voice")
    (match (slot-ref voice 'value)
      [((al fb) op1 op2 op3 op4)
       (sxmml-backend-bounded-integer "AL" al 0 7)
       (let1 ops (vector #f op1 op2 op3 op4)
         (cons id
               (map (^[slot]
                      (let1 op (vector-ref ops slot)
                        (unless (and (list? op) (>= (length op) 6))
                          (errorf <sxmml-value-error> "invalid FM operator: ~s" op))
                        (cons slot (sxmml-backend-bounded-integer "TL" (list-ref op 5) 0 127))))
                    (%carrier-slots al))))]
      [other (errorf <sxmml-value-error> "invalid FM definition ~a: ~s" id other)])))

(define (%make-ytl-node carriers volume)
  (let1 delta (- 127 volume)
    (cons 'ytl (map (^[entry] (cons (car entry) (clamp (+ (cdr entry) delta) 0 127)))
                    (cdr carriers)))))

(define (%note-shift obj delta)
  (cond [(zero? delta) obj]
        [(is-a? obj <sxmml-mml-portamento>)
         (match (slot-ref obj 'value)
           [((? exact-integer? a) . (? exact-integer? b))
            (make <sxmml-mml-portamento> :value (cons (+ a delta) (+ b delta)) :ticks (slot-ref obj 'ticks))]
           [other (errorf <sxmml-value-error> "invalid portamento: ~s" other)])]
        [(is-a? obj <sxmml-mml-note>)
         (let1 v (slot-ref obj 'value)
           (unless (exact-integer? v)
             (errorf <sxmml-value-error> "invalid note value: ~s" v))
           (make <sxmml-mml-note> :value (+ v delta) :ticks (slot-ref obj 'ticks)))]
        [else obj]))

(define %rhythm-volume-slots
  ;; (sxmmlスロット名 MUCOM88出力順インデックス 上限)
  '((value 0 63) (bass 1 31) (snare 2 31) (cymbal 3 31) (hihat 4 31) (tom 5 31) (rimshot 6 31)))

(define (%rhythm-volume-update vec obj relative?)
  (let1 next (vector-copy vec)
    (for-each
     (match-lambda
       [(slot idx hi)
        (and-let* ([v (slot-ref obj slot)])
          (unless (exact-integer? v)
            (errorf <sxmml-value-error> "invalid rhythm volume ~a: ~s" slot v))
          (let1 updated (if relative? (+ (vector-ref next idx) v) v)
            (sxmml-backend-bounded-integer (format #f "rhythm volume ~a" slot) updated 0 hi)
            (vector-set! next idx updated)))])
     %rhythm-volume-slots)
    next))

(define (%state-resolve env source nodes default-osc-speed)
  (define initial-state
    (case source
      ;; (voice-carriers volume transpose ytl-dirty? hw-osc hw-lfo hw-enabled? hw-pending-osc)
      [(opn) (list #f #f 0 #f 'unset #f #t #f)]
      [(ssg pcm) (list 0)]              ; (transpose)
      [(rhythm) (list #(0 0 0 0 0 0 0))] ; (rhythm-vol-vec)
      [else (list)]))

  (define (resolve-hw-speed hw-osc)
    (cond [(exact-integer? hw-osc) hw-osc]
          [(eq? hw-osc 'off)
           (error <sxmml-value-error>
                  "MUCOM88 hardware LFO oscillator is disabled (re-enable with H{osc} before M/Mt/Mf{hardware})")]
          [(exact-integer? default-osc-speed) default-osc-speed]
          [(eq? default-osc-speed 'ambiguous)
           (error <sxmml-value-error>
                  "ambiguous MUCOM88 hardware LFO oscillator speed (multiple opna-osc speeds exist; specify H{osc} in this track)")]
          [else
           (error <sxmml-value-error>
                  "MUCOM88 hardware LFO oscillator speed is not set (specify H{osc} with enable=1 first)")]))

  (define (consume-pending-osc hw-pend speed)
    (if (and hw-pend (= (car hw-pend) 1) (= (cdr hw-pend) speed)) #f hw-pend))

  ;; 保留中のハードウェアLFO発振器設定(hw-osc)とFMキャリアTL(yTL)を発音・制御境界の直前で出力する。
  ;; 順序は hw-osc -> yTL に固定する。
  (define (flush-pending state)
    (if (eq? source 'opn)
      (match-let1 (voice vol tr dirty? hw-osc hw-lfo hw-en? hw-pend) state
        (let* ([osc (if hw-pend (list (list 'hw-osc (car hw-pend) (cdr hw-pend))) '())]
               [ytl (if (and dirty? voice vol) (list (%make-ytl-node voice vol)) '())]
               [out (if (null? osc) ytl (append osc ytl))])
          (if (null? out)
            (values '() state)
            (values out (list voice vol tr #f hw-osc hw-lfo hw-en? #f)))))
      (values '() state)))

  ;; ハードウェア LFO の M{id hardware} と直後の Mt/Mf{hardware} を1命令へ統合する。
  (define (step-hw-lfo-pair setting switch state)
    (match-let1 (voice vol tr dirty? hw-osc _ _ hw-pend) state
      (match-let1 (pms ams)
          (sxmml-mucom88-hardware-lfo-values
           (sxmml-backend-table-lookup (slot-ref env 'lfo) (slot-ref setting 'value) "LFO"))
        (let* ([next-lfo (cons pms ams)]
               [on? (slot-ref switch 'value)]
               [speed (resolve-hw-speed hw-osc)]
               [next-pend (consume-pending-osc hw-pend speed)]
               [node (if on? (list 'hw-lfo speed pms ams) (list 'hw-lfo speed 0 0))])
          (values (list node) (list voice vol tr dirty? hw-osc next-lfo on? next-pend))))))

  ;; 1ノードの変換。(values 出力ノードリスト 次状態)
  (define (step node state)
    (cond
     [(and (pair? node) (eq? (car node) 'repeat))
      (receive (pre st1) (flush-pending state)
        (receive (out st2) (resolve-repeat node st1)
          (values (if (null? pre) out (append! pre out)) st2)))]
     [(eq? source 'opn)
      (match-let1 (voice vol tr dirty? hw-osc hw-lfo hw-en? hw-pend) state
        (cond [(is-a? node <sxmml-mml-voice>)
               (let1 next-voice (%fm-voice-carriers env (slot-ref node 'value))
                 (values (list node) (list next-voice vol tr (boolean vol) hw-osc hw-lfo hw-en? hw-pend)))]
              [(is-a? node <sxmml-mml-volume>)
               (let1 v (sxmml-backend-bounded-integer "FM volume" (slot-ref node 'value) 0 127)
                 (values '() (list voice v tr (boolean voice) hw-osc hw-lfo hw-en? hw-pend)))]
              [(is-a? node <sxmml-mml-volume-change>)
               (let1 dv (sxmml-backend-bounded-integer "relative FM volume" (slot-ref node 'value) -127 127)
                 (unless vol
                   (error <sxmml-value-error> "relative FM volume requires an absolute volume first"))
                 (let1 v (sxmml-backend-bounded-integer "FM volume" (+ vol dv) 0 127)
                   (values '() (list voice v tr (boolean voice) hw-osc hw-lfo hw-en? hw-pend))))]
              [(is-a? node <sxmml-mml-transpose>)
               (values '() (list voice vol (sxmml-backend-bounded-integer "transpose" (slot-ref node 'value) -128 127)
                                 dirty? hw-osc hw-lfo hw-en? hw-pend))]
              [(is-a? node <sxmml-mml-transpose-change>)
               (let1 d (sxmml-backend-bounded-integer "relative transpose" (slot-ref node 'value) -128 127)
                 (values '() (list voice vol (+ tr d) dirty? hw-osc hw-lfo hw-en? hw-pend)))]
              [(is-a? node <sxmml-mml-hardware-lfo>)
               (match-let1 (enable speed)
                   (sxmml-mucom88-hardware-osc-values
                    (sxmml-backend-table-lookup (slot-ref env 'lfo) (slot-ref node 'value) "LFO"))
                 (let ([pre (if hw-pend (list (list 'hw-osc (car hw-pend) (cdr hw-pend))) '())]
                       [next-osc (if (= enable 1) speed 'off)])
                   (values pre (list voice vol tr dirty? next-osc hw-lfo hw-en? (cons enable speed)))))]
              [(and (is-a? node <sxmml-mml-lfo>) (sxmml-backend-hardware-lfo-command? node))
               (match-let1 (pms ams)
                   (sxmml-mucom88-hardware-lfo-values
                    (sxmml-backend-table-lookup (slot-ref env 'lfo) (slot-ref node 'value) "LFO"))
                 (let1 next-lfo (cons pms ams)
                   (if hw-en?
                     (let* ([speed (resolve-hw-speed hw-osc)]
                            [next-pend (consume-pending-osc hw-pend speed)])
                       (values (list (list 'hw-lfo speed pms ams))
                               (list voice vol tr dirty? hw-osc next-lfo #t next-pend)))
                     (values '() (list voice vol tr dirty? hw-osc next-lfo #f hw-pend)))))]
              [(and (is-a? node <sxmml-mml-lfo-switch>) (sxmml-backend-hardware-lfo-command? node))
               (if (slot-ref node 'value)
                 (begin
                   (unless hw-lfo
                     (error <sxmml-value-error>
                            "MUCOM88 hardware LFO Mt{hardware} requires M{id hardware} first"))
                   (let* ([speed (resolve-hw-speed hw-osc)]
                          [next-pend (consume-pending-osc hw-pend speed)])
                     (values (list (list 'hw-lfo speed (car hw-lfo) (cdr hw-lfo)))
                             (list voice vol tr dirty? hw-osc hw-lfo #t next-pend))))
                 (let* ([speed (resolve-hw-speed hw-osc)]
                        [next-pend (consume-pending-osc hw-pend speed)])
                   (values (list (list 'hw-lfo speed 0 0))
                           (list voice vol tr dirty? hw-osc hw-lfo #f next-pend))))]
              [(is-a? node <sxmml-mml-timed>)
               (receive (pre st1) (flush-pending state)
                 (let1 shifted (%note-shift node tr)
                   (values (if (null? pre) (list shifted) (append! pre (list shifted))) st1)))]
              [(is-a? node <sxmml-mml-tie>)
               (receive (pre st1) (flush-pending state)
                 (values (if (null? pre) (list node) (append! pre (list node))) st1))]
              [else (values (list node) state)]))]
     [(memq source '(ssg pcm))
      (match-let1 (tr) state
        (cond [(is-a? node <sxmml-mml-transpose>)
               (values '() (list (sxmml-backend-bounded-integer "transpose" (slot-ref node 'value) -128 127)))]
              [(is-a? node <sxmml-mml-transpose-change>)
               (let1 d (sxmml-backend-bounded-integer "relative transpose" (slot-ref node 'value) -128 127)
                 (values '() (list (+ tr d))))]
              [(is-a? node <sxmml-mml-timed>)
               (values (list (%note-shift node tr)) state)]
              [else (values (list node) state)]))]
     [(eq? source 'rhythm)
      (match-let1 (rvol) state
        (cond [(is-a? node <sxmml-rhythm-volume>)
               (let1 next (%rhythm-volume-update rvol node #f)
                 (values (list (cons 'rhythm-volume (vector->list next))) (list next)))]
              [(is-a? node <sxmml-rhythm-volume-change>)
               (let1 next (%rhythm-volume-update rvol node #t)
                 (values (list (cons 'rhythm-volume (vector->list next))) (list next)))]
              [else (values (list node) state)]))]
     [else (values (list node) state)]))

  (define (resolve-seq xs state)
    (let loop ([rest xs] [st state] [rev '()])
      (cond [(null? rest) (values (reverse! rev) st)]
            [(and (eq? source 'opn)
                  (is-a? (car rest) <sxmml-mml-lfo>)
                  (sxmml-backend-hardware-lfo-command? (car rest))
                  (pair? (cdr rest))
                  (is-a? (cadr rest) <sxmml-mml-lfo-switch>)
                  (sxmml-backend-hardware-lfo-command? (cadr rest)))
             (receive (out next) (step-hw-lfo-pair (car rest) (cadr rest) st)
               (loop (cddr rest) next (fold cons rev out)))]
            [else
             (receive (out next) (step (car rest) st)
               (loop (cdr rest) next (fold cons rev out)))])))

  (define (resolve-seq/flush xs state)
    (receive (out st) (resolve-seq xs state)
      (receive (tail st2) (flush-pending st)
        (values (if (null? tail) out (append! out tail)) st2))))

  (define (resolve-repeat node state)
    (match-let1 ('repeat start front escape back end) node
      (let1 n (slot-ref end 'value)
        (if (= n 1)
          (resolve-seq front state)
          (receive (front-out mid-state) (resolve-seq/flush front state)
            (receive (back-out after-one) (resolve-seq/flush back mid-state)
              (define (keep exit-state)
                (values (list (list 'repeat start front-out escape back-out end))
                        exit-state))
              (define (expand)
                ;; 周回で出力または終了状態が収束しない有限反復は展開して確定値を出力する。
                (let loop ([k (- n 1)] [st state] [rev '()])
                  (receive (f-out f-st) (resolve-seq front st)
                    (let1 rev1 (fold cons rev f-out)
                      (if (zero? k)
                        (values (reverse! rev1) f-st)
                        (receive (b-out b-st) (resolve-seq back f-st)
                          (loop (- k 1) b-st (fold cons rev1 b-out))))))))
              (cond
               [(equal? state after-one)
                ;; 高速パス: 1周前後で状態が不変なら2周目を評価せず反復構造を維持する。
                ;; 脱出がある場合の出口状態は最終回のfront終了状態(mid-state)。
                (keep (if escape mid-state after-one))]
               [(not escape)
                ;; 脱出なし: 2周目の出力と終了状態が1周目と一致する不動点なら維持する。
                (receive (front-out2 after-two) (resolve-seq/flush front after-one)
                  (if (and (nodes-equal? front-out front-out2)
                           (equal? after-one after-two))
                    (keep after-one)
                    (expand)))]
               [(= n 2)
                ;; 脱出あり・2回反復: 2周目はfrontのみで脱出するため未到達のbackは評価せず、
                ;; frontの出力一致のみで維持し、出口状態は2周目front終了状態(mid-state2)とする。
                (receive (front-out2 mid-state2) (resolve-seq/flush front after-one)
                  (if (nodes-equal? front-out front-out2)
                    (keep mid-state2)
                    (expand)))]
               [else
                ;; 脱出あり・3回以上: 2周目のfront/back双方の出力と終了状態が1周目と一致する不動点なら
                ;; 維持し、最終回のfront終了状態(mid-state2)を出口状態とする。
                (receive (front-out2 mid-state2) (resolve-seq/flush front after-one)
                  (receive (back-out2 after-two) (resolve-seq/flush back mid-state2)
                    (if (and (nodes-equal? front-out front-out2)
                             (nodes-equal? back-out back-out2)
                             (equal? after-one after-two))
                      (keep mid-state2)
                      (expand))))])))))))

  ;; 出力ノード同士の等価性比較（Lの2巡一致検査・有限反復の不動点比較用）
  (define (node-equal? a b)
    (cond [(and (pair? a) (pair? b))
           (and (eq? (car a) (car b))
                (case (car a)
                  [(repeat)
                   (and (= (length a) (length b))
                        (= (slot-ref (list-ref a 5) 'value) (slot-ref (list-ref b 5) 'value))
                        (boolean=? (boolean (list-ref a 3)) (boolean (list-ref b 3)))
                        (nodes-equal? (list-ref a 2) (list-ref b 2))
                        (nodes-equal? (list-ref a 4) (list-ref b 4)))]
                  [(ytl rhythm-volume hw-osc hw-lfo) (equal? (cdr a) (cdr b))]
                  [else (equal? a b)]))]
          [(and (or (is-a? a <sxmml-mml-note>) (is-a? a <sxmml-mml-portamento>))
                (eq? (class-of a) (class-of b)))
           (and (equal? (slot-ref a 'value) (slot-ref b 'value))
                (equal? (slot-ref a 'ticks) (slot-ref b 'ticks)))]
          [else (eq? a b)]))

  (define (nodes-equal? xs ys)
    (and (= (length xs) (length ys)) (every node-equal? xs ys)))

  (receive (prefix tail) (break (cut is-a? <> <sxmml-mml-loop>) nodes)
    (receive (head-out entry-state) (resolve-seq/flush prefix initial-state)
      (if (null? tail)
        head-out
        (let1 loop-body (cdr tail)
          (receive (pass1 st1) (resolve-seq/flush loop-body entry-state)
            (if (equal? entry-state st1)
              (append! head-out (cons (car tail) pass1))
              (receive (pass2 st2) (resolve-seq/flush loop-body st1)
                (unless (and (nodes-equal? pass1 pass2)
                             (equal? st1 st2))
                  (error <sxmml-value-error>
                         "MUCOM88 loop L changes tracked state across iterations"))
                (append! head-out (cons (car tail) pass1))))))))))

;; 1 トラック分の IR 列を反復構造化・LFO チャンネル正規化・非 FM ハードウェア LFO 禁止検査のうえ、
;; 状態解決（FM `yTL`・移調・リズム 7 値音量・ハードウェア LFO 統合・非収束反復の展開）を行った注釈付きノード列を返す。
;; 反復・LFO・状態変化の制約違反は `<sxmml-value-error>`。
(define (sxmml-mucom88-track-prepare env track source ir :optional (default-osc-speed #f))
  (sxmml-backend-with-track-context
   track
   (^[]
     (let* ([tree (sxmml-backend-repeat-tree-parse ir "MUCOM88" :max-depth %mucom88-repeat-depth-max)]
            [has-lfo? (any (cut is-a? <> <sxmml-mml-lfo-command>) ir)]
            [normalized-tree (if has-lfo? (%normalize-lfo-tree tree) tree)]
            [has-unresolved-soft-lfo?
             (any (^[obj] (and (is-a? obj <sxmml-mml-lfo>)
                               (not (sxmml-backend-hardware-lfo-command? obj))))
                  ir)])
       (when (and (not (eq? source 'opn))
                  (any (^[obj] (or (is-a? obj <sxmml-mml-hardware-lfo>)
                                   (sxmml-backend-hardware-lfo-command? obj)))
                       ir))
         (errorf <sxmml-value-error>
                 "hardware LFO is only supported on FM (opn) tracks (got ~s)" source))
       (%state-resolve env source
                       (if has-unresolved-soft-lfo?
                         (%lfo-resolve normalized-tree)
                         normalized-tree)
                       default-osc-speed)))))
