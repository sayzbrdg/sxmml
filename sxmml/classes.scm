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

(define-module sxmml.classes
  (export-all))
(select-module sxmml.classes)


;;;
;;; 環境
;;;

;; バックエンドモードの登録情報を保持するクラス。
;; 生成しただけでは共有表への登録や初期設定は行わず、型と名前衝突の検査は `sxmml-mode-register!` で行う。
;; `name` は正式名シンボル、`aliases` は別名シンボルリスト、`setup` は選択時に呼ぶ 0 引数手続きまたは `#f`、
;; `backend` は `<sxmml-output-environment>` を受けて `<sxmml-output-result>` を返す手続き、
;; `output-extension` は既定の出力拡張子文字列または `#f`。
(define-class <sxmml-mode> ()
  ([name :init-keyword :name :init-value #f]
   [aliases :init-keyword :aliases :init-value ()]
   [setup :init-keyword :setup :init-value #f]
   [backend :init-keyword :backend :init-value #f]
   [output-extension :init-keyword :output-extension :init-value #f]))

;; 楽曲コンパイル全体の設定と登録表を保持するクラス。
;; `resolution` は四分音符あたりの tick 数、`options` は利用者設定表、`default-output-path` は既定出力先、
;; `metadata`・`lfo`・`envelope`・`voice`・`track` は各種登録表（`voice` は種類別→名前別の 2 段表）、
;; `mode` は選択中の `<sxmml-mode>`。
(define-class <sxmml-environment> ()
  ([resolution :init-keyword :resolution :init-value 24]
   [options :init-form (make-hash-table eq-comparator)]
   [default-output-path :init-value #f]
   [metadata :init-form (make-hash-table eq-comparator)]
   [lfo :init-form (make-hash-table eq-comparator)]
   [envelope :init-form (make-hash-table eq-comparator)]
   [voice :init-form (make-hash-table eq-comparator)]
   [track :init-form (make-hash-table eq-comparator)]
   [mode :init-keyword :mode :init-value #f]
   ))

;;; 出力準備と出力結果

;; 各バックエンドへ渡す出力用の定義表・設定・トラック表を保持するクラス。
;; `make-sxmml-output-environment` 経由で生成する場合は `:output` と `:optimize` が必須。
(define-class <sxmml-output-environment> ()
  ([resolution :init-keyword :resolution :init-value 24]
   [metadata :init-keyword :metadata :init-form (make-hash-table eq-comparator)]
   [voice :init-keyword :voice :init-form (make-hash-table eq-comparator)]
   [envelope :init-keyword :envelope :init-form (make-hash-table eq-comparator)]
   [lfo :init-keyword :lfo :init-form (make-hash-table eq-comparator)]
   [track :init-keyword :track :init-form (make-hash-table eq-comparator)]
   [jobs :init-keyword :jobs :init-value 1]
   [optimize :init-keyword :optimize :init-value 0]
   [output :init-keyword :output :init-value #f]
   [source :init-keyword :source :init-value #f]))

;; 平坦化済みの IR と確定した音長集計を保持する出力トラックのクラス。
;; `ir` は平坦化済み IR リスト、`total-ticks` は総 tick 数、`loop-ticks` はループ区間 tick 数、
;; `loop-exists` は `L` コマンドの有無、`ticks-statistics` は音長ごとの出現回数表。
(define-class <sxmml-output-track> ()
  ([name :init-keyword :name :init-value #f]
   [part :init-keyword :part :init-value #f]
   [sound-source :init-keyword :sound-source :init-value #f]
   [ir :init-keyword :ir :init-value ()]
   [total-ticks :init-keyword :total-ticks :init-value 0]
   [loop-ticks :init-keyword :loop-ticks :init-value 0]
   [loop-exists :init-keyword :loop-exists :init-value #f]
   [ticks-statistics :init-keyword :ticks-statistics :init-form (make-hash-table eqv-comparator)]))

;; バックエンドが出力した結果（実際の出力先 `output` と採用トラック名リスト `track-names`）を保持するクラス。
(define-class <sxmml-output-result> ()
  ([output :init-keyword :output :init-value #f]
   [track-names :init-keyword :track-names :init-value ()]))

;;;
;;; エラー
;;;

;; 既知の入力エラーの基底コンディション型。生成物サイズや音色数・トラック長などの制約違反にも直接使う。
(define-condition-type <sxmml-error> <error> sxmml-error?)

;; エラーの意味と、取得できる診断の文脈を分ける。

;; 構文および使用規則違反の共通基底コンディション型。
(define-condition-type <sxmml-syntax-error> <sxmml-error> sxmml-syntax-error?)
;; MML 文字列の構文・使用規則違反を表すコンディション型。
(define-condition-type <sxmml-mml-syntax-error> <sxmml-syntax-error> sxmml-mml-syntax-error?)
;; 独自マクロのフォーム形式違反を表すコンディション型。
(define-condition-type <sxmml-form-syntax-error> <sxmml-syntax-error> sxmml-form-syntax-error?)
;; 引数・設定値・出力値の不正を表すコンディション型。
(define-condition-type <sxmml-value-error> <sxmml-error> sxmml-value-error?)
;; 未定義のモード・トラック・音色・LFO・エンベロープへの参照を表すコンディション型。
(define-condition-type <sxmml-reference-error> <sxmml-error> sxmml-reference-error?)
;; 既知のエラーに添えるフォーム位置（`ファイル:行`）のミキシンコンディション型。
(define-condition-type <sxmml-source-context> <mixin-condition> sxmml-source-context?
  (source-location sxmml-source-context-location))
;; 既知のエラーに添えるトラック名のミキシンコンディション型。
(define-condition-type <sxmml-track-context> <mixin-condition> sxmml-track-context?
  (track-name sxmml-track-context-track))

;;;
;;; MML クラス
;;;

;; トラック単位の解析状態と蓄積済み IR を保持するクラス。
;; `default-length` は既定音長の分母、`volume-delta` は相対音量 `)` / `(` の変化幅、`current-octave` は現在オクターブ、
;; `current-transpose` は `K$` によるノート移調量、`current-ticks` は `(累計 tick . ループ／脱出位置 tick)` のスタック、
;; `compiled-data` は登録済み IR の cons 木、`repeat-stack` は反復ネストごとの復元状態スタック。
(define-class <sxmml-mml-context> ()
  ([track :init-value #f :init-keyword :track]
   [part :init-value #f :init-keyword :part]
   [sound-source :init-keyword :sound-source :init-value #f]
   [default-length :init-value 4 :init-keyword :default-length]
   [volume-delta :init-value 1 :init-keyword :volume-delta]
   [current-octave :init-value 4 :init-keyword :current-octave]
   [current-transpose :init-value 0 :init-keyword :current-transpose]
   [current-ticks :init-form (acons 0 0 ())]
   [loop-exists :init-value #f :init-keyword :loop-exists]
   [compiled-data :init-value ()]
   [repeat-stack :init-value ()]
   [ticks-statistics :init-form (make-hash-table eqv-comparator)]
   ))

;; すべての MML・リズム IR オブジェクトの基底クラス。インスタンス生成だけではトラックへ自動登録されない。
(define-class <sxmml-mml> ()
  ([value :init-keyword :value]))

;;; 役割・スコープ別の抽象基底クラス

;; 時間を消費するイベントの抽象基底クラス。`ticks` に消費 tick 数を保持する。
(define-class <sxmml-mml-timed> (<sxmml-mml>)
  ([ticks :init-value #f :init-keyword :ticks]))
;; 時間を消費しない発音・構造制御命令の抽象基底クラス。
(define-class <sxmml-mml-control> (<sxmml-mml>) ())
;; 状態を変更する設定命令の抽象基底クラス。
(define-class <sxmml-mml-setting> (<sxmml-mml>) ())
;; トラック（パート）局所の状態を変更する設定命令の抽象基底クラス。
(define-class <sxmml-mml-track-setting> (<sxmml-mml-setting>) ())
;; 音源全体または曲全体で共有される状態を変更する設定命令の抽象基底クラス。
;; 最適化器では第 1 パス（局所整理）のみ対象になり、第 2 パス（単一トラック状態追跡）では構造上対象外となる。
(define-class <sxmml-mml-shared-setting> (<sxmml-mml-setting>) ())

;;; 時間消費イベント（音符・休符・ポルタメント）

;; 単音の音符を表す IR クラス。
(define-class <sxmml-mml-note> (<sxmml-mml-timed>) ())
;; 休符を表す IR クラス。
(define-class <sxmml-mml-rest> (<sxmml-mml-timed>) ())
;; 開始音・終了音と長さを持つポルタメントを表す IR クラス。
(define-class <sxmml-mml-portamento> (<sxmml-mml-timed>) ())

;;; 制御命令

;; タイを表す IR クラス。
(define-class <sxmml-mml-tie> (<sxmml-mml-control>) ())
;; ループ位置（`L`）を表す IR クラス。
(define-class <sxmml-mml-loop> (<sxmml-mml-control>) ())
;; 反復開始（`[`）を表す IR クラス。
(define-class <sxmml-mml-repeat-start> (<sxmml-mml-control>) ())
;; 反復脱出位置（`:`）を表す IR クラス。
(define-class <sxmml-mml-repeat-break> (<sxmml-mml-control>) ())
;; 反復終了と回数（`]`）を表す IR クラス。
(define-class <sxmml-mml-repeat-end> (<sxmml-mml-control>) ())

;;; トラック固有の設定命令

;; 音量指定を表す IR クラス。
(define-class <sxmml-mml-volume> (<sxmml-mml-track-setting>) ())
;; 音量の相対変更を表す IR クラス。
(define-class <sxmml-mml-volume-change> (<sxmml-mml-track-setting>) ())
;; ゲート時間指定を表す IR クラス。
(define-class <sxmml-mml-gate-time> (<sxmml-mml-track-setting>) ())
;; 移調値指定を表す IR クラス。
(define-class <sxmml-mml-transpose> (<sxmml-mml-track-setting>) ())
;; 移調値の相対変更を表す IR クラス。
(define-class <sxmml-mml-transpose-change> (<sxmml-mml-track-setting>) ())
;; デチューン指定を表す IR クラス。
(define-class <sxmml-mml-detune> (<sxmml-mml-track-setting>) ())
;; 音色指定を表す IR クラス。
(define-class <sxmml-mml-voice> (<sxmml-mml-track-setting>) ())
;; パン指定を表す IR クラス。
(define-class <sxmml-mml-pan> (<sxmml-mml-track-setting>) ())
;; LFO の選択・切替に共通する抽象基底クラス。`channel` に対象 LFO チャンネル（または `#f`）を保持する。
(define-class <sxmml-mml-lfo-command> (<sxmml-mml-track-setting>)
  ([channel :init-keyword :channel :init-value #f]))
;; LFO 指定を表す IR クラス。
(define-class <sxmml-mml-lfo> (<sxmml-mml-lfo-command>) ())
;; LFO の有効化・無効化を表す IR クラス。
(define-class <sxmml-mml-lfo-switch> (<sxmml-mml-lfo-command>) ())
;; エンベロープ指定を表す IR クラス。
(define-class <sxmml-mml-envelope> (<sxmml-mml-track-setting>) ())
;; 出力切り替え指定を表す IR クラス。
(define-class <sxmml-mml-output-switch> (<sxmml-mml-track-setting>) ())

;;; 音源共有の設定命令

;; BPM によるテンポ指定を表す IR クラス。
(define-class <sxmml-mml-tempo> (<sxmml-mml-shared-setting>) ())
;; 絶対テンポ（Timer-B 値等）指定を表す IR クラス。
(define-class <sxmml-mml-tempo-absolute> (<sxmml-mml-shared-setting>) ())
;; ノイズ周波数指定を表す IR クラス。
(define-class <sxmml-mml-noise-frequency> (<sxmml-mml-shared-setting>) ())
;; ハードウェア LFO の音源共有発振器設定（`H数値` / `H{名前}`）を表す IR クラス。`value` に定義 ID シンボルを保持する。
(define-class <sxmml-mml-hardware-lfo> (<sxmml-mml-shared-setting>) ())

;;; リズム

;; 楽器別リズム値の基底クラス。6 楽器（`bass`・`snare`・`tom`・`cymbal`・`hihat`・`rimshot`）のスロットを持つ。
(define-class <sxmml-rhythm> (<sxmml-mml>)
  ([value :init-keyword :value :init-value #f]
   [bass :init-keyword :bass :init-value #f]
   [snare :init-keyword :snare :init-value #f]
   [tom :init-keyword :tom :init-value #f]
   [cymbal :init-keyword :cymbal :init-value #f]
   [hihat :init-keyword :hihat :init-value #f]
   [rimshot :init-keyword :rimshot :init-value #f]))
;; 時間を消費するリズム発音イベントを表す IR クラス。
(define-class <sxmml-rhythm-emit> (<sxmml-rhythm> <sxmml-mml-timed>) ())
;; 時間を消費しないリズム発音停止（ダンプ、`!`）を表す IR クラス。
(define-class <sxmml-rhythm-dump> (<sxmml-rhythm> <sxmml-mml-control>) ())
;; リズム音量指定を表す IR クラス。
(define-class <sxmml-rhythm-volume> (<sxmml-rhythm> <sxmml-mml-track-setting>) ())
;; 楽器ごとのリズム音量相対変更を表す IR クラス。
(define-class <sxmml-rhythm-volume-change> (<sxmml-rhythm> <sxmml-mml-track-setting>) ())
;; 楽器ごとのリズムパン指定を表す IR クラス。
(define-class <sxmml-rhythm-pan> (<sxmml-rhythm> <sxmml-mml-track-setting>) ())

;;; LFO

;; LFO 定義を表すクラス。
(define-class <sxmml-lfo> ()
  ([id :init-keyword :id]
   [type :init-keyword :type]
   [value :init-keyword :value]))

;;; エンベロープ

;; エンベロープ定義を表すクラス。
(define-class <sxmml-envelope> ()
  ([id :init-keyword :id]
   [type :init-keyword :type]
   [value :init-keyword :value]))

;;; 音色

;; 音色定義の基底クラス。音色番号はバックエンドが決定するため保持しない。
(define-class <sxmml-voice> ()
  ([id :init-keyword :id]
   [value :init-keyword :value]))

;; OPM・OPN に共通する 4 演算子音色のクラス。バックエンドによって使用するパラメータが異なる。
(define-class <sxmml-opmn-voice> (<sxmml-voice>) ())
;; OPM 音色を表すクラス。
(define-class <sxmml-opm-voice> (<sxmml-opmn-voice>) ())
;; OPN 音色を表すクラス。
(define-class <sxmml-opn-voice> (<sxmml-opmn-voice>) ())
