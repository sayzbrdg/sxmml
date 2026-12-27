;;; -*- lexical-binding: t; -*-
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

(require 'eldoc)
(require 'scheme)
(require 'subr-x)

(defconst sxmml-font-lock-keywords
  (eval-when-compile
    (let* ((sym "\\(?:\\sw\\|\\s_\\)+")
           (sym-list (concat sym "\\(?:[ \t\n]+" sym "\\)*"))
           (mode-forms (regexp-opt '("sxmml-mode" "sxmml-resolution")))
           (define-forms (regexp-opt '("define-lfo" "define-envelope" "define-metadata"
                                       "define-opn-voice" "define-opm-voice"
                                       "define-pcm-voice" "define-waveform")))
           (mml-forms (regexp-opt '("mml" "mml-delay" "mml-echo" "mml-repeat" "rhythm")))
           (proc-forms (regexp-opt '("sxmml-mode-select!"
                                     "sxmml-mode-get"
                                     "sxmml-mode-find"
                                     "sxmml-mode-selected?"
                                     "sxmml-mode-list"
                                     "sxmml-mode-register!"
                                     "sxmml-track-set!"
                                     "sxmml-track-list"
                                     "sxmml-track-rename!"
                                     "sxmml-option-get"
                                     "sxmml-option-set!"
                                     "sxmml-default-output-path-set!"
                                     "sxmml-default-output-path-get"
                                     "sxmml-environment"
                                     "make-sxmml-output-environment"
                                     "sxmml-pmd-source-output"
                                     "sxmml-pmd3-source-output"
                                     "sxmml-pmd-binary-output"
                                     "sxmml-pmd3-binary-output"
                                     "sxmml-fmp7-source-output"
                                     "sxmml-mucom88-source-output"
                                     "sxmml-nsdlib-source-output"
                                     "sxmml-resolution-set!"
                                     "sxmml-resolution-get"
                                     "sxmml-metadata-set!"
                                     "sxmml-metadata-get"
                                     "sxmml-lfo-set!"
                                     "sxmml-envelope-set!"
                                     "sxmml-opn-voice-set!"
                                     "sxmml-opm-voice-set!"
                                     "sxmml-pcm-voice-set!"
                                     "sxmml-waveform-set!"
                                     "sxmml-pmd-slot-set!"
                                     "sxmml-mucom88-tracks-rename-native!"))))
      (list
       (list (concat "(\\(" mode-forms "\\)\\_>")
             '(1 font-lock-keyword-face))
       (list (concat "(\\(" define-forms "\\)\\_>"
                     "\\(?:[ \t\n]+\\(" sym "\\)\\)?")
             '(1 font-lock-keyword-face)
             '(2 font-lock-variable-name-face nil t))
       (list (concat "(\\(define-track\\)\\_>[ \t\n]+([ \t\n]*\\(" sym-list "\\)[ \t\n]*)")
             '(1 font-lock-keyword-face)
             '(2 font-lock-type-face))
       (list (concat "(\\(define-track\\)\\_>"
                     "\\(?:[ \t\n]+\\(" sym "\\)\\)?")
             '(1 font-lock-keyword-face)
             '(2 font-lock-type-face nil t))
       (list (concat "(\\(rename-track\\)\\_>"
                     "\\(?:[ \t\n]+\\(" sym "\\)"
                     "\\(?:[ \t\n]+\\(" sym "\\)\\)?\\)?")
             '(1 font-lock-keyword-face)
             '(2 font-lock-type-face nil t)
             '(3 font-lock-type-face nil t))
       (list (concat "(\\(" mml-forms "\\)\\_>[ \t\n]+([ \t\n]*\\(" sym-list "\\)[ \t\n]*)")
             '(1 font-lock-builtin-face)
             '(2 font-lock-type-face))
       (list (concat "(\\(" mml-forms "\\)\\_>"
                     "\\(?:[ \t\n]+\\(" sym "\\)\\)?")
             '(1 font-lock-builtin-face)
             '(2 font-lock-type-face nil t))
       (list (concat "\\_<\\(" proc-forms "\\)\\_>")
             '(1 font-lock-function-name-face))
       (list (concat "\\_<\\(:" sym "\\)\\_>")
             '(1 font-lock-constant-face)))))
  "expressions to highlight in sxmml mode")

(defgroup sxmml nil "sxmml の編集とコンパイル。" :group 'languages)

(defcustom sxmml-default-mode nil
  "通常使う sxlc のモード。nil ならモードを指定しない。"
  :type '(choice (const nil) string)
  :safe #'sxmml--safe-mode-p)

(defcustom sxmml-default-optimization nil
  "通常使う最適化レベル。nil なら設定済みの引数に従う。"
  :type '(choice (const nil) natnum)
  :safe #'sxmml--safe-optimization-p)

(defcustom sxmml-type-option-name "type"
  "sxlc の -D オプションに渡す変数名。"
  :type 'string)

(defcustom sxmml-default-type nil
  "通常使う -D の値。nil なら -D を指定しない。"
  :type '(choice (const nil) string)
  :safe #'sxmml--safe-type-p)

(defcustom sxmml-type-settings nil
  "-D の値と :mode、:optimization、:output-filename-function の設定表。
:mode は sxlc のモード名、:optimization は非負の整数。
:output-filename-function はコンパイラ側の入力絶対パスを受け取り、
-o に渡す出力パス文字列または nil を返す 1 引数関数。"
  :type '(alist :key-type string :value-type plist))

(defun sxmml--safe-mode-p (value)
  (or (null value) (and (stringp value) (not (string-empty-p value)))))

(defun sxmml--safe-optimization-p (value)
  (or (null value) (natnump value)))

(defun sxmml--safe-type-p (value)
  (or (null value)
      (and (stringp value) (assoc value sxmml-type-settings) t)))

(defcustom sxmml-mode-settings nil
  "モード名と :compile-options、:player、:play-extension、:play-after-compile の設定表。
:player はプログラム名と引数のリスト。拡張子には先頭の点を含める。
:play-after-compile を省略すると sxmml-play-after-compile を継承する。"
  :type '(alist :key-type string :value-type plist))

(defcustom sxmml-compile-program-name "sxlc"
  "コンパイラのプログラム名。" :type 'string)
(defcustom sxmml-compile-program-options nil
  "全モード共通の sxlc 引数。" :type '(repeat string))
(defcustom sxmml-compile-filename-function #'identity
  "入力の絶対パスからコンパイラ側での絶対パスを返す関数。" :type 'function)
(defcustom sxmml-play-after-compile nil
  "コンパイルが成功したとき続けて再生する。" :type 'boolean)
(defcustom sxmml-mode-hook nil
  "sxmml-mode の開始時に実行するフック。" :type 'hook)
(defcustom sxmml-after-compile-hook nil
  "コンパイル成功時に曲のバッファで実行するフック。" :type 'hook)
(defcustom sxmml-after-compile-functions nil
  "コンパイル成功時に結果 plist を引数として曲のバッファで実行する異常フック。
引数 plist のキーは次のとおり:
  :mode        sxlc が出力したモード名（取得できない場合は nil）
  :type        コンパイル時の -D 値（未指定時は nil）
  :source      曲ファイルの絶対パス（Emacs 側パス）
  :output      sxlc が出力したパス（コンパイラ側パス、なければ nil）
  :file        :play-extension と `sxmml-normalize-filename-function' を
               適用した処理済ファイルパス（:output がなければ nil）
  :log-buffer  コンパイルログバッファ"
  :type 'hook)
(defcustom sxmml-normalize-filename-function #'convert-standard-filename
  "プレイヤーやコンパイル後フックに渡すファイル名の変換関数。" :type 'function)

(defvar-local sxmml--last-output nil
  "最後に成功したコンパイルの (モード名 . 出力パス)。")

(defconst sxmml-indent-rules
  '((mml . 1)
    (rhythm . 1)
    (mml-repeat . 2)
    (mml-echo . 2)
    (mml-delay . 2)
    (define-track . 1)
    (sxmml-track-set! . 1)
    (define-metadata . 1)
    (sxmml-metadata-set! . 1)
    (define-lfo . defun)
    (sxmml-lfo-set! . 2)
    (define-envelope . defun)
    (sxmml-envelope-set! . 2)
    (define-opn-voice . 2)
    (sxmml-opn-voice-set! . 2)
    (define-opm-voice . 2)
    (sxmml-opm-voice-set! . 2)
    (define-pcm-voice . 1)
    (sxmml-pcm-voice-set! . 1)
    (define-waveform . 1)
    (sxmml-waveform-set! . 1)
    (sxmml-option-set! . 1)
    (make-sxmml-output-environment . 1))
  "sxmml のマクロ・手続きに対する `scheme-indent-function' の設定一覧。")

(dolist (rule sxmml-indent-rules)
  (put (car rule) 'scheme-indent-function (cdr rule)))

(defconst sxmml-eldoc-alist
  '(;; モードとトラック
    ("sxmml-mode" macro
     "(モード) 出力モードを選択 (pmd/pmd-binary/fmp7/mucom88/nsdlib等)"
     "書式: (sxmml-mode モード名)\nソース内で出力モードを選択する（名前は評価しないシンボル）。\n正式名: pmd-source (別名 pmd, pmd4-source), pmd3-source (別名 pmd3),\npmd-binary (別名 pmd4-binary), pmd3-binary, fmp7, mucom88, nsdlib。\nsxlc -m 指定済みの場合は警告して無視する。")
    ("sxmml-mode-select!" proc
     "(モード) シンボル指定で出力モードを選択 (-m 指定後も可)"
     "書式: (sxmml-mode-select! モード名)\nシンボルで指定した出力モードを選択し、そのモードの初期設定を実行する。\nsxlc -m 指定後もソースから明示的に切り替えられる。")
    ("sxmml-mode-get" proc
     "() 選択中のモード情報を返す (未選択時 #f)"
     "書式: (sxmml-mode-get)\n現在選択中の <sxmml-mode> インスタンスを返す。未選択時は #f。\nスロット: name, aliases, setup, backend, output-extension。")
    ("sxmml-mode-find" proc
     "(モード) 登録済みモード情報を検索 (未登録時 #f)"
     "書式: (sxmml-mode-find モード名)\n正式名または別名のシンボルから登録済みの <sxmml-mode> を返す。未登録時は #f。")
    ("sxmml-mode-selected?" proc
     "(モード) 指定モードが選択中か判定 (別名も解決)"
     "書式: (sxmml-mode-selected? モード名)\n別名も解決したうえで、指定したモードが現在選択中かを真偽値で返す。")
    ("sxmml-mode-list" proc
     "() 登録済みモード情報のリストを返す"
     "書式: (sxmml-mode-list)\n登録済みの <sxmml-mode> インスタンスのリストを返す（別名重複なし、順序未規定）。")
    ("sxmml-mode-register!" proc
     "(情報) <sxmml-mode> のモード情報を登録"
     "書式: (sxmml-mode-register! 情報)\n<sxmml-mode> インスタンスをモード表へ登録する。")
    ("define-track" macro
     "(トラック [:part :sound-source :volume-delta]) トラックを登録"
     "書式: (define-track トラック名 [設定 ...]) / (define-track (トラック名 ...) [設定 ...])\nトラックを登録する。同名再定義では設定・MML・パートを引き継がない。\n設定: :part パート名 (複数トラック時は指定不可), :sound-source 音源種別, :volume-delta 数値 (既定 1)。")
    ("sxmml-track-set!" proc
     "(トラック [:part :sound-source :volume-delta]) 手続きで登録"
     "書式: (sxmml-track-set! トラック名 [設定 ...])\nシンボル指定でトラックを登録・再定義する。\n設定: :part パート名, :sound-source 音源種別, :volume-delta 数値 (既定 1)。")
    ("sxmml-track-list" proc
     "() 登録済みトラック名のリストを返す"
     "書式: (sxmml-track-list)\n現在の楽曲環境に登録されているトラック名シンボルのリストを返す（順序未規定）。")
    ("rename-track" macro
     "(旧名 新名) 状態・MMLを保ったままトラック名を変更"
     "書式: (rename-track 変更元名 変更先名)\nパート・設定・登録済み MML・音長やオクターブ状態を保ったままトラック名を変更する。\n名前は評価しないシンボル。")
    ("sxmml-track-rename!" proc
     "(旧名 新名) 手続きでトラック名を変更 (シンボル指定)"
     "書式: (sxmml-track-rename! 変更元名 変更先名)\nシンボル指定でトラック名を変更する。コンテキストと登録済み MML を引き継ぐ。")

    ;; 利用者定義の設定・出力先・手動出力
    ("sxmml-option-get" proc
     "(名前) -D 等の利用者設定値を取得 (未登録時 undefined)"
     "書式: (sxmml-option-get 名前)\nsxlc -D や sxmml-option-set! で登録した設定値を返す。\n未登録時は undefined（undefined? で判定）。登録済みの #f はそのまま返す。")
    ("sxmml-option-set!" proc
     "(名前 値) 楽曲環境へ利用者設定値を登録・置換"
     "書式: (sxmml-option-set! 名前 値)\nシンボル名で現在の楽曲環境へ利用者設定値を登録・置換する。\nモードを変更しても値は保持される。")
    ("sxmml-default-output-path-set!" proc
     "(パス|#f) ソースの既定出力先を指定 (#f で解除)"
     "書式: (sxmml-default-output-path-set! パス)\nsxlc の既定出力先を文字列で指定する。#f を渡すと解除する。\nCLI の -o 指定がある場合は -o が優先される。")
    ("sxmml-default-output-path-get" proc
     "() ソースの既定出力先を返す (未設定時 #f)"
     "書式: (sxmml-default-output-path-get)\n現在の楽曲環境に設定された既定出力先パスを返す（未設定時は #f）。")
    ("sxmml-environment" proc
     "() 現在の楽曲登録環境を返す"
     "書式: (sxmml-environment)\n現在の楽曲登録環境 (<sxmml-environment>) を返すパラメータ。")
    ("make-sxmml-output-environment" proc
     "(env :output :optimize [:source :jobs]) 出力環境を生成"
     "書式: (make-sxmml-output-environment env :output パス :optimize 数値 [:source パス] [:jobs 数値])\n登録環境から各トラックの IR を整列した出力環境を生成する。\n:output と :optimize は必須。:source 既定 #f、:jobs 既定 1。")
    ("sxmml-pmd-source-output" proc
     "(出力環境) PMD4 ソース (.mml) を手動出力"
     "書式: (sxmml-pmd-source-output 出力環境)\nsxmml.backend.pmd-source の出力手続き。出力環境から PMD4 ソースを生成する。")
    ("sxmml-pmd3-source-output" proc
     "(出力環境) PMD3 ソース (.mml) を手動出力"
     "書式: (sxmml-pmd3-source-output 出力環境)\nsxmml.backend.pmd-source の出力手続き。出力環境から PMD3 ソースを生成する。")
    ("sxmml-pmd-binary-output" proc
     "(出力環境) PMD4 バイナリ (.m) を手動出力"
     "書式: (sxmml-pmd-binary-output 出力環境)\nsxmml.backend.pmd-binary の出力手続き。出力環境から PMD4 バイナリを生成する。")
    ("sxmml-pmd3-binary-output" proc
     "(出力環境) PMD3 バイナリ (.m) を手動出力"
     "書式: (sxmml-pmd3-binary-output 出力環境)\nsxmml.backend.pmd-binary の出力手続き。出力環境から PMD3 バイナリを生成する。")
    ("sxmml-fmp7-source-output" proc
     "(出力環境) FMP7 ソース (.mwi) を手動出力"
     "書式: (sxmml-fmp7-source-output 出力環境)\nsxmml.backend.fmp7-source の出力手続き。出力環境から FMP7 ソースを生成する。")
    ("sxmml-mucom88-source-output" proc
     "(出力環境) MUCOM88 ソース (.muc) を手動出力"
     "書式: (sxmml-mucom88-source-output 出力環境)\nsxmml.backend.mucom88-source の出力手続き。出力環境から MUCOM88 ソースを生成する。")
    ("sxmml-nsdlib-source-output" proc
     "(出力環境) NSD.Lib ソース (.nsd) を手動出力"
     "書式: (sxmml-nsdlib-source-output 出力環境)\nsxmml.backend.nsdlib-source の出力手続き。出力環境から NSD.Lib ソースを生成する。")

    ;; MML の登録と加工
    ("mml" builtin
     "(トラック MML...) 通常MMLを登録 (複数は (A B))"
     "書式: (mml トラック名 式 ...) / (mml (トラック名 ...) 式 ...)\n文字列または文字列リストを評価・連結し、通常 MML として対象トラックへ登録する。")
    ("rhythm" builtin
     "(トラック リズムMML...) リズムMMLを登録 (複数は (A B))"
     "書式: (rhythm トラック名 式 ...) / (rhythm (トラック名 ...) 式 ...)\n文字列または文字列リストを評価・連結し、リズム MML として対象トラックへ登録する。")
    ("mml-repeat" builtin
     "(トラック 回数 (前半) [(後半)] [(反復後)]) 反復と最終回脱出"
     "書式: (mml-repeat トラック 回数 (本文 ...)) / (... (前半 ...) (後半 ...) [(反復後 ...)])\n反復と最終回脱出位置 (:) を登録する。回数は正の正確な整数式。\n複数トラックの 3 節形式は第 3 節先頭に脱出トラックを指定: (脱出 反復後 ...)。")
    ("mml-echo" builtin
     "(トラック (初回音 音量差 休符差) MML...) エコー加工して登録"
     "書式: (mml-echo トラック名 (最初の音 音量変化量 休符時の追加変化量) 式 ...)\n各音符の後半と続く休符に直前音を再発音する単一トラック向けエコー加工を行う。\n音量変化量は正確な整数（負数で減衰）。")
    ("mml-delay" builtin
     "(トラック (間隔tick 開始差 毎回差) MML...) 休符中のディレイ加工"
     "書式: (mml-delay トラック (間隔tick 開始時音量差 毎回音量差) 式 ...)\n間隔より長い休符中に直前音を指定 tick 間隔で再発音する（複数トラック可）。\n間隔は正の正確な整数、二つの音量差は正確な整数（負数で減衰）。")

    ;; 曲の設定と定義
    ("sxmml-resolution" proc
     "(ticks) 四分音符のtick数を設定 (正の整数、既定24)"
     "書式: (sxmml-resolution 正の整数)\n四分音符あたりの tick 数を変更する（sxmml-resolution-set! の別名、既定値 24）。\n楽曲の MML 登録を始める前に設定する。")
    ("sxmml-resolution-set!" proc
     "(ticks) 四分音符のtick数を設定 (sxmml-resolution 本体)"
     "書式: (sxmml-resolution-set! 正の整数)\n現在の楽曲環境の解像度（四分音符あたり tick 数、既定 24）を設定する。")
    ("sxmml-resolution-get" proc
     "() 現在の四分音符あたりtick数を返す (既定24)"
     "書式: (sxmml-resolution-get)\n現在の楽曲環境に設定されている解像度（四分音符あたり tick 数）を返す。")
    ("define-metadata" macro
     "(キー 値) メタデータを定義 (title, composer, memo 等)"
     "書式: (define-metadata キー 値の式)\n曲のメタデータを定義する。キーは評価せず小文字化する。\n主なキー: title, composer, arranger, creator, author, copyright, date, memo,\npcmfile, ppzfile, ppsfile, driver, detune, envelopespeed, lfospeed, offsetpcm。")
    ("sxmml-metadata-set!" proc
     "(キー 値) 手続きでメタデータを登録 (キーは小文字シンボル)"
     "書式: (sxmml-metadata-set! キー 値)\n現在の楽曲環境へメタデータを登録する。キーはシンボルで指定する。")
    ("sxmml-metadata-get" proc
     "(キー) メタデータの値を取得 (未設定時 #f)"
     "書式: (sxmml-metadata-get キー)\n現在の楽曲環境から指定キーのメタデータ値を返す。未設定時は #f。")
    ("define-lfo" macro
     "(名前 [種類] 値リスト) LFOを定義 (省略時 default)"
     "書式: (define-lfo 名前 [種類] 値の式)\nM・H コマンドから参照する LFO を定義する。種類省略時は default。\n主な種類: default, triangle, evolution (PMD), opna-osc (H), hardware (FM HW LFO)。\n値は list / quote / quasiquote 等のプロパーリスト式。")
    ("sxmml-lfo-set!" proc
     "(名前 種類 値リスト) 手続きでLFOを登録"
     "書式: (sxmml-lfo-set! 名前 種類 値のリスト)\n名前・種類はシンボル、値はプロパーリストで LFO を登録する。")
    ("define-envelope" macro
     "(名前 [種類] 値リスト) エンベロープを定義 (省略時 default)"
     "書式: (define-envelope 名前 [種類] 値の式)\nE コマンドから参照するエンベロープを定義する。種類省略時は default。\nFMP7 では extended（13 値）も指定できる。値はプロパーリスト式。")
    ("sxmml-envelope-set!" proc
     "(名前 種類 値リスト) 手続きでエンベロープを登録"
     "書式: (sxmml-envelope-set! 名前 種類 値のリスト)\n名前・種類はシンボル、値はプロパーリストでエンベロープを登録する。")
    ("define-opn-voice" macro
     "(名 (AL FB) OP1..4) OP:(AR DR SR RR SL TL KS ML DT [AM])"
     "書式: (define-opn-voice 名前 (AL FB) OP1 OP2 OP3 OP4)\nOPN FM 音色を定義する。各括弧内の要素は式として評価される。\nOP1〜4 は 9〜12 値:\n  9値: (AR DR SR RR SL TL KS ML DT)\n 10値: (... AM) / 11値: (... SEG AM) / 12値: (... DT2 SEG AM)。")
    ("sxmml-opn-voice-set!" proc
     "(名 alfb op1..4) 手続きでOPN音色を登録 (各引数リスト)"
     "書式: (sxmml-opn-voice-set! 名前 alfb op1 op2 op3 op4)\n名前はシンボル、alfb (2 値) と op1〜4 (9〜12 値) はリストで OPN 音色を登録する。")
    ("define-opm-voice" macro
     "(名 alfb op1..4) OP:(AR D1R D2R RR D1L TL KS ML DT1 DT2 AM)"
     "書式: (define-opm-voice 名前 alfb op1 op2 op3 op4)\nOPM FM 音色を定義する。define-opn-voice と異なり各引数はリストを返す Scheme 式。\nalfb は (AL FB) の 2 値、op1〜4 は (AR D1R D2R RR D1L TL KS ML DT1 DT2 AM) の 11 値。")
    ("sxmml-opm-voice-set!" proc
     "(名 alfb op1..4) 手続きでOPM音色を登録 (OPは11値リスト)"
     "書式: (sxmml-opm-voice-set! 名前 alfb op1 op2 op3 op4)\n名前はシンボル、alfb (2 値) と op1〜4 (11 値) はリストで OPM 音色を登録する。")
    ("define-pcm-voice" macro
     "(名前 値) PCM / PPZ8 / DPCM 音色を定義"
     "書式: (define-pcm-voice 名前 値の式)\nPCM / PPZ8 / DPCM 音色を定義する。値の意味はバックエンドに従う。\n例: PMD/FMP7 は番号・(バンク 番号)・(ファイル名 番号)、NSD.Lib DPCM は (音名 ファイル レート モード [初期値])。")
    ("sxmml-pcm-voice-set!" proc
     "(名前 値) 手続きで PCM / PPZ8 / DPCM 音色を登録"
     "書式: (sxmml-pcm-voice-set! 名前 値)\n名前はシンボルで PCM / PPZ8 / DPCM 音色を登録する。")
    ("define-waveform" macro
     "(名前 波形リスト) 1周期の波形列を定義 (FDS: 0〜63を64個)"
     "書式: (define-waveform 名前 値の式)\n1 周期の波形列（プロパーリスト）を定義する。\nNSD.Lib FDS では 0〜63 の正確な整数 64 個を指定する。")
    ("sxmml-waveform-set!" proc
     "(名前 波形リスト) 手続きで1周期の波形列を登録"
     "書式: (sxmml-waveform-set! 名前 波形リスト)\n名前はシンボル、波形リストはプロパーリストで 1 周期の波形を登録する。")

    ;; PMD 専用
    ("sxmml-pmd-slot-set!" proc
     "(トラック スロットリスト) FM スロット選択(s0〜s15)を登録"
     "書式: (sxmml-pmd-slot-set! トラック スロットリスト)\nPMD4 の FM トラック（A〜F・fm3ex）へスロット選択命令を登録する。\nスロットリストは 1〜4 の正確な整数のリスト（空リスト '() は s0、'(1 2 3 4) は s15、重複不可）。")

    ;; MUCOM88 専用
    ("sxmml-mucom88-tracks-rename-native!" proc
     "() 既定トラック名をMUCOM88ネイティブ名(A〜K)へ改名"
     "書式: (sxmml-mucom88-tracks-rename-native!)\nMUCOM88 モードの既定トラック（PMD 互換名）をネイティブパート名 (A〜K) へ一括改名する。\n登録済みデータと設定を保持し、2 回呼んでも安全。"))
  "sxmml の手続き・マクロの ElDoc 情報。(名前 種別 ミニバッファ要約 詳細説明) の連想リスト。")

(defun sxmml--symbol-at-point ()
  "カーソル位置の非クォートなシンボル名を返す。"
  (save-excursion
    (let ((start (progn (skip-syntax-backward "w_") (point)))
          (end (progn (skip-syntax-forward "w_") (point))))
      (when (and (< start end)
                 (not (and (> start (point-min))
                           (memq (char-before start) '(?' ?`)))))
        (buffer-substring-no-properties start end)))))

(defun sxmml--unquote-prefix-p (pos)
  "POS の直前がアンクォート (, または ,@) なら非 nil を返す。"
  (and (> pos (point-min))
       (or (eq (char-before pos) ?,)
           (and (eq (char-before pos) ?@)
                (> (1- pos) (point-min))
                (eq (char-before (1- pos)) ?,)))))

(defun sxmml--quote-form-p (open)
  "開き括弧 OPEN が (quote ...) フォームなら非 nil を返す。"
  (save-excursion
    (goto-char (1+ open))
    (forward-comment (point-max))
    (let ((start (point)))
      (skip-syntax-forward "w_")
      (equal (buffer-substring-no-properties start (point)) "quote"))))

(defun sxmml--eval-context (ppss)
  "PPSS から (評価対象の囲み括弧リスト . 現在位置がクォート内か) を返す。
囲み括弧リストは内側から外側の順に並ぶ。"
  (let ((in-quote nil)
        (qq-depth 0)
        eval-opens)
    (dolist (open (nth 9 ppss))
      (let ((prefix (and (> open (point-min)) (char-before open))))
        (cond
         (in-quote nil)
         ((or (eq prefix ?') (eq prefix ?#) (sxmml--quote-form-p open))
          (setq in-quote t))
         ((eq prefix ?`)
          (setq qq-depth (1+ qq-depth)))
         ((and (> qq-depth 0) (sxmml--unquote-prefix-p open))
          (setq qq-depth (1- qq-depth))
          (when (= qq-depth 0)
            (push open eval-opens)))
         ((= qq-depth 0)
          (push open eval-opens)))))
    (cons eval-opens (or in-quote (> qq-depth 0)))))

(defun sxmml--enclosing-form-name (opens)
  "囲み括弧リスト OPENS を内側から辿り、登録済みの sxmml フォーム名を返す。"
  (let (found)
    (save-excursion
      (while (and opens (not found))
        (goto-char (1+ (pop opens)))
        (forward-comment (point-max))
        (let ((start (point)))
          (skip-syntax-forward "w_")
          (when (> (point) start)
            (let ((name (buffer-substring-no-properties start (point))))
              (when (assoc name sxmml-eldoc-alist)
                (setq found name)))))))
    found))

(defun sxmml--eldoc-face (kind)
  "ElDoc エントリ種別 KIND に対応する face を返す。"
  (pcase kind
    ('macro 'font-lock-keyword-face)
    ('builtin 'font-lock-builtin-face)
    (_ 'font-lock-function-name-face)))

(defun sxmml-eldoc-function (&optional callback &rest _ignored)
  "カーソル位置または囲みフォームの sxmml 手続き・マクロの説明を ElDoc へ返す。"
  (let* ((ppss (syntax-ppss))
         (name (unless (nth 4 ppss)
                 (pcase-let ((`(,eval-opens . ,in-quoted) (sxmml--eval-context ppss)))
                   (or (and (not (nth 3 ppss))
                            (not in-quoted)
                            (let ((sym (sxmml--symbol-at-point)))
                              (and sym (assoc sym sxmml-eldoc-alist) sym)))
                       (sxmml--enclosing-form-name eval-opens)))))
         (entry (and name (assoc name sxmml-eldoc-alist))))
    (when entry
      (let ((face (sxmml--eldoc-face (nth 1 entry)))
            (short (nth 2 entry))
            (detail (nth 3 entry)))
        (if callback
            (progn
              (funcall callback detail :thing name :face face :echo short)
              t)
          (format "%s: %s" (propertize name 'face face) short))))))

(define-derived-mode sxmml-mode scheme-mode "sxmml"
  "Scheme で記述する sxmml 楽曲の編集モード。"
  (setq-local font-lock-multiline t)
  (font-lock-add-keywords nil sxmml-font-lock-keywords)
  (if (boundp 'eldoc-documentation-functions)
      (add-hook 'eldoc-documentation-functions #'sxmml-eldoc-function nil t)
    (with-no-warnings
      (setq-local eldoc-documentation-function #'sxmml-eldoc-function))))
(add-to-list 'auto-mode-alist '("\\.sxl\\w*\\'" . sxmml-mode))
(add-to-list 'auto-mode-alist
             (cons "\\.sxv\\'"
                   (if (fboundp 'lisp-data-mode)
                       'lisp-data-mode
                     'emacs-lisp-mode)))

(defconst sxmml--unspecified "none")

(defun sxmml--read-backend ()
  (let ((name (completing-read "Backend: "
                               (cons sxmml--unspecified (mapcar #'car sxmml-mode-settings))
                               nil nil nil nil (or sxmml-default-mode sxmml--unspecified))))
    (unless (equal name sxmml--unspecified) name)))

(defun sxmml--read-optimization ()
  (let ((value (completing-read "Optimization level: " (cons sxmml--unspecified '("0" "1" "2" "3" "4" "9"))
                                nil nil nil nil (if sxmml-default-optimization
                                                    (number-to-string sxmml-default-optimization)
                                                  sxmml--unspecified))))
    (unless (equal value sxmml--unspecified)
      (unless (string-match-p "\\`[0-9]+\\'" value) (user-error "非負の整数を指定してください"))
      (string-to-number value))))

(defun sxmml--read-type ()
  (let ((name (completing-read "Type: "
                               (cons sxmml--unspecified (mapcar #'car sxmml-type-settings))
                               nil nil nil nil (or sxmml-default-type sxmml--unspecified))))
    (unless (or (equal name sxmml--unspecified) (string-empty-p name)) name)))

(defun sxmml-select-backend (mode)
  "このバッファの通常のバックエンドを選ぶ。"
  (interactive (list (sxmml--read-backend)))
  (setq-local sxmml-default-mode mode))

(defun sxmml-select-optimization (level)
  "このバッファの通常の最適化レベルを選ぶ。"
  (interactive (list (sxmml--read-optimization)))
  (setq-local sxmml-default-optimization level))

(defun sxmml-select-type (type)
  "このバッファの通常のタイプ（-D の値）を選ぶ。"
  (interactive (list (sxmml--read-type)))
  (setq-local sxmml-default-type type))

(defconst sxmml--mode-aliases
  '(("pmd" . "pmd-source") ("pmd4-source" . "pmd-source")
    ("pmd3" . "pmd3-source") ("pmd4-binary" . "pmd-binary"))
  "sxlc に同梱されるモードの別名と正式名。")

(defun sxmml--settings (mode)
  (cdr (assoc (or (cdr (assoc mode sxmml--mode-aliases)) mode) sxmml-mode-settings)))

(defun sxmml--type-settings (type)
  (and type (cdr (assoc type sxmml-type-settings))))

(defun sxmml--compile-options (mode level &optional type output)
  (when (and type (or (not (stringp sxmml-type-option-name))
                      (string-empty-p sxmml-type-option-name)))
    (user-error "sxmml-type-option-name に空でない文字列を指定してください"))
  (let* ((settings (sxmml--settings mode))
         (options (append sxmml-compile-program-options (plist-get settings :compile-options)))
         kept end-of-options)
    ;; -D の値や -c のコマンド文字列も単独のオプションに似た綴りを取り得る。
    (while options
      (let* ((option (pop options))
             (key (cond ((string-match "\\`\\(--[^=]+\\)" option) (match-string 1 option))
                        ((string-match "\\`\\(-[a-zA-Z]\\)" option) (match-string 1 option))))
             (arity (cond ((member key '("-D" "--define")) 2)
                          ((member key '("-m" "--mode" "-O" "--optimize" "-c" "--command"
                                         "-j" "--jobs" "-o" "--output")) 1)
                          (t 0)))
             (attached (and key (not (equal option key))))
             (rest-count (if attached (max 0 (1- arity)) arity))
             (args (let (acc)
                     (dotimes (_ rest-count)
                       (when options (push (pop options) acc)))
                     (nreverse acc)))
             (define-name
              (and (member key '("-D" "--define"))
                   (cond ((and attached (equal key "-D")) (substring option 2))
                         ((and attached (equal key "--define")
                               (string-prefix-p "--define=" option))
                          (substring option (length "--define=")))
                         (t (car args)))))
             (replace (or (and mode (member key '("-m" "--mode")))
                          (and level (member key '("-O" "--optimize")))
                          (and output (member key '("-o" "--output")))
                          (and type define-name (equal define-name sxmml-type-option-name)))))
        (cond ((equal option "--") (setq end-of-options t))
              ((not replace)
               (push option kept)
               (dolist (arg args) (push arg kept))))))
    (append (nreverse kept)
            (and mode (list "-m" mode))
            (and level (list "-O" (number-to-string level)))
            (and output (list "-o" output))
            (and type (list "-D" sxmml-type-option-name type))
            (and end-of-options (list "--")))))

(defun sxmml--read-result (buffer source)
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-min))
      (when (re-search-forward
             (concat "^Translate: " (regexp-quote source) " => \\(.+\\)
Processing Mode: \\(.+\\)$")
             nil t)
        (cons (match-string-no-properties 2) (match-string-no-properties 1))))))

(defun sxmml--autoplay-p (settings)
  (if (and (not (local-variable-p 'sxmml-play-after-compile))
           (plist-member settings :play-after-compile))
      (plist-get settings :play-after-compile)
    sxmml-play-after-compile))

(defun sxmml-toggle-play-after-compile (&optional inherit)
  "このバッファの自動再生を切り替える。前置引数 INHERIT で継承に戻す。"
  (interactive "P")
  (if inherit
      (progn
        (kill-local-variable 'sxmml-play-after-compile)
        (message "Auto play: inherit"))
    (let* ((type-mode (plist-get (sxmml--type-settings sxmml-default-type) :mode))
           (settings (sxmml--settings (or type-mode sxmml-default-mode (car sxmml--last-output)))))
      (setq-local sxmml-play-after-compile (not (sxmml--autoplay-p settings)))
      (message "Auto play: %s（this buffer）" (if sxmml-play-after-compile "on" "off")))))

(defun sxmml--target-file (mode output)
  "OUTPUT に MODE の :play-extension と正規化関数を適用した処理済ファイルパスを返す。"
  (let* ((settings (sxmml--settings mode))
         (extension (plist-get settings :play-extension))
         (file (if extension (concat (file-name-sans-extension output) extension) output)))
    (funcall sxmml-normalize-filename-function file)))

(defun sxmml--play-file (mode output &optional target-file)
  "MODE のプレイヤーで OUTPUT（指定があれば変換済みの TARGET-FILE）を再生する。"
  (let* ((settings (sxmml--settings mode))
         (player (plist-get settings :player)))
    (unless player (user-error "%s のプレイヤーが未設定です" mode))
    (apply #'call-process (car player) nil 0 nil
           (append (cdr player) (list (or target-file (sxmml--target-file mode output)))))))

(defun sxmml-play-file ()
  "このバッファで最後に成功したコンパイルの結果を再生する。"
  (interactive)
  (unless sxmml--last-output (user-error "再生できるコンパイル結果がありません"))
  (sxmml--play-file (car sxmml--last-output) (cdr sxmml--last-output)))

(defun sxmml-save-and-compile-buffer (&optional once)
  "曲を保存してコンパイルする。前置引数 ONCE で今回だけ設定を変える。"
  (interactive "P")
  (unless buffer-file-name (user-error "バッファをファイルに保存してください"))
  (let* ((what (and once (completing-read "Changes to apply: "
                                          '("backend" "optimization-level" "type" "both") nil t)))
         (type (if (equal what "type") (sxmml--read-type) sxmml-default-type))
         (type-settings (sxmml--type-settings type))
         (mode (if (member what '("backend" "both"))
                   (sxmml--read-backend)
                 (or (plist-get type-settings :mode) sxmml-default-mode)))
         (level (if (member what '("optimization-level" "both"))
                    (sxmml--read-optimization)
                  (or (plist-get type-settings :optimization) sxmml-default-optimization)))
         (source-file (expand-file-name buffer-file-name))
         (source (funcall sxmml-compile-filename-function source-file))
         (output-fn (plist-get type-settings :output-filename-function))
         (output (when output-fn
                   (unless (functionp output-fn)
                     (user-error ":output-filename-function には関数を指定してください: %S" output-fn))
                   (funcall output-fn source)))
         (options (progn
                    (when (and mode (or (not (stringp mode)) (string-empty-p mode)))
                      (user-error "モードには空でない文字列を指定してください: %S" mode))
                    (when (and level (not (natnump level)))
                      (user-error "最適化レベルには非負の整数を指定してください: %S" level))
                    (when (and output (or (not (stringp output)) (string-empty-p output)))
                      (user-error ":output-filename-function は空でない文字列または nil を返してください: %S" output))
                    (sxmml--compile-options mode level type output)))
         (log (get-buffer-create "*sxmml-compilation*")))
    (save-buffer)
    (with-current-buffer log
      (let ((inhibit-read-only t)) (erase-buffer))
      (special-mode))
    (display-buffer log)
    (let ((status (let ((inhibit-read-only t))
                    (apply #'call-process sxmml-compile-program-name nil log nil
                           (append options (list source))))))
      (if (equal status 0)
          (let* ((compiled (sxmml--read-result log source))
                 (actual-mode (car compiled))
                 (actual-output (cdr compiled))
                 (target-file nil))
            (setq sxmml--last-output compiled)
            (save-current-buffer
              (run-hooks 'sxmml-after-compile-hook))
            (when sxmml-after-compile-functions
              (setq target-file (and actual-output
                                     (sxmml--target-file actual-mode actual-output)))
              (let ((result (list :mode actual-mode
                                  :type type
                                  :source source-file
                                  :output actual-output
                                  :file target-file
                                  :log-buffer log)))
                (save-current-buffer
                  (run-hook-with-args 'sxmml-after-compile-functions result))))
            (when sxmml--last-output
              (let ((settings (sxmml--settings (car sxmml--last-output))))
                (when (and (plist-get settings :player) (sxmml--autoplay-p settings))
                  (sxmml--play-file (car sxmml--last-output)
                                    (cdr sxmml--last-output)
                                    target-file))))
            t)
        (message "sxlc によるコンパイルに失敗しました (%s)" status)
        nil))))

(autoload 'sxmml-voice-browse "sxmml-voice"
  "OPN 音色・LFO カタログの 2 ペインブラウザを開く。" t)
(autoload 'sxmml-voice-insert-lfo "sxmml-voice"
  "カタログから LFO とバックエンドを選び、カーソル位置へ `(define-lfo ...)' を挿入する。" t)
(autoload 'sxmml-voice-export "sxmml-voice"
  "カーソル位置の `(define-opn-voice ...)' を確認バッファ経由で .sxv へ書き戻す。" t)

(defvar sxmml-voice-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "v") #'sxmml-voice-browse)
    (define-key map (kbd "C-v") #'sxmml-voice-browse)
    (define-key map (kbd "l") #'sxmml-voice-insert-lfo)
    (define-key map (kbd "e") #'sxmml-voice-export)
    map)
  "音色・LFO カタログ操作用のプレフィックスキーマップ。")

(define-key sxmml-mode-map (kbd "C-c C-c") #'sxmml-save-and-compile-buffer)
(define-key sxmml-mode-map (kbd "C-c C-m") #'sxmml-select-backend)
(define-key sxmml-mode-map (kbd "C-c C-o") #'sxmml-select-optimization)
(define-key sxmml-mode-map (kbd "C-c C-t") #'sxmml-select-type)
(define-key sxmml-mode-map (kbd "C-c C-p") #'sxmml-play-file)
(define-key sxmml-mode-map (kbd "C-c C-a") #'sxmml-toggle-play-after-compile)
(define-key sxmml-mode-map (kbd "C-c C-v") sxmml-voice-command-map)
(provide 'sxmml-mode)
