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

(define-module sxmml.environment
  (use util.match)
  (use gauche.unicode)
  (use sxmml.classes)
  (use sxmml.form)
  (export sxmml-environment sxmml-source-file sxmml-mode sxmml-mode-fixed
          sxmml-mode-register! sxmml-mode-find sxmml-mode-list
          sxmml-mode-select! sxmml-mode-get sxmml-mode-selected?
          sxmml-option-get sxmml-option-set!
          sxmml-default-output-path-get sxmml-default-output-path-set!
          define-metadata sxmml-metadata-get sxmml-metadata-set!
          sxmml-resolution sxmml-resolution-get sxmml-resolution-set!
          define-lfo sxmml-lfo-get sxmml-lfo-set!
          define-envelope sxmml-envelope-get sxmml-envelope-set!
          define-track sxmml-track-get sxmml-track-set! sxmml-track-delete! sxmml-track-clear!
          rename-track sxmml-track-rename! sxmml-track-list sxmml-track-find sxmml-ir-register!
          ))
(select-module sxmml.environment)

;;;
;;; 環境情報
;;;

;; 現在の楽曲環境を保持するパラメータ。初期値は新規の `<sxmml-environment>` インスタンス。
(define sxmml-environment (make-parameter (make <sxmml-environment>)))
;; 入力ソースファイル名を保持するパラメータ。初期値は `#f`。出力ファイル名の決定時などに参照する。
(define sxmml-source-file (make-parameter #f))
;; モードが CLI などで確定済みかを示すパラメータ。初期値は `#f`。
;; 真の間はソース中の `sxmml-mode` マクロによるモード選択を警告付きで無視する（`sxlc` の `-m` 指定を優先するため）。
(define sxmml-mode-fixed (make-parameter #f))

;; 現在の環境の `resolution` スロット（四分音符あたりの tick 数、既定 24）を返す。
(define (sxmml-resolution-get)
  (slot-ref (sxmml-environment) 'resolution))
;; 現在の環境の `resolution` スロットを正の正確な整数 `resolution` に設定する。
;; 正確な整数でない値、0、負数を渡すと `<sxmml-value-error>` を送出する。
(define (sxmml-resolution-set! resolution)
  (unless (and (exact-integer? resolution) (positive? resolution))
    (errorf <sxmml-value-error> "invalid resolution: ~s (expected a positive integer)" resolution))
  (slot-set! (sxmml-environment) 'resolution resolution))

;; `sxmml-resolution-set!` の別名。同じ値検査と状態変更を行う。
(define sxmml-resolution sxmml-resolution-set!)

;; ソースから設定した既定出力先をそのまま返す。未設定または `#f` 解除後は `#f`。
(define (sxmml-default-output-path-get)
  (slot-ref (sxmml-environment) 'default-output-path))

;; 現在の環境の `default-output-path` スロットを文字列または `#f`（解除）に設定する。
;; 文字列でも `#f` でもない場合は `<sxmml-value-error>` を送出する。
(define (sxmml-default-output-path-set! path)
  (unless (or (string? path) (not path))
    (errorf <sxmml-value-error> "invalid default output path: ~s (expected a string or #f)" path))
  (slot-set! (sxmml-environment) 'default-output-path path))

;; 利用者定義の設定は、現在の楽曲環境の表で保持する。
(define (%option-name-check name)
  (unless (symbol? name)
    (errorf <sxmml-value-error> "invalid option name: ~s (expected a symbol)" name)))

;; 現在の環境の `options` 表からシンボル `name` の設定値を返す（大文字・小文字区別、未登録は `undefined`）。
;; `name` がシンボルでない場合は `<sxmml-value-error>` を送出する。
(define (sxmml-option-get name)
  (%option-name-check name)
  (hash-table-get (slot-ref (sxmml-environment) 'options) name (undefined)))

;; 現在の環境の `options` 表へシンボル `name` と任意の値 `value` を登録・置換する。
;; `name` がシンボルでない場合は `<sxmml-value-error>` を送出する。
(define (sxmml-option-set! name value)
  (%option-name-check name)
  (hash-table-set! (slot-ref (sxmml-environment) 'options) name value))

;; モードの登録情報はGaucheの実行環境で共有する。
;; 登録情報の変更は、それを参照する楽曲環境にも及ぶ。
;; 楽曲環境は選択結果だけを保持し、楽曲ごとの定義群の切替えは現在提供しない。
(define %sxmml-modes (make-hash-table eq-comparator))

(define (%mode-name-check name)
  (unless (symbol? name)
    (errorf <sxmml-value-error> "invalid mode name: ~s (expected a symbol)" name)))

;; `<sxmml-mode>` インスタンス `mode` を共有モード表へ登録する。
;; 型・各スロット・既存モード名や別名との衝突を全件検査してから更新し、違反時は `<sxmml-value-error>` で共有表を変更しない。
(define (sxmml-mode-register! mode)
  (unless (is-a? mode <sxmml-mode>)
    (errorf <sxmml-value-error> "invalid mode: ~s (expected a <sxmml-mode> instance)" mode))
  (%mode-name-check (slot-ref mode 'name))
  (let ([aliases (slot-ref mode 'aliases)]
        [setup (slot-ref mode 'setup)]
        [backend (slot-ref mode 'backend)]
        [extension (slot-ref mode 'output-extension)])
    (unless (and (list? aliases) (every symbol? aliases))
      (errorf <sxmml-value-error> "invalid mode aliases: ~s (expected a list of symbols)" aliases))
    (unless (or (not setup) (procedure? setup))
      (errorf <sxmml-value-error> "invalid mode setup: ~s (expected a procedure or #f)" setup))
    (unless (procedure? backend)
      (errorf <sxmml-value-error> "invalid mode backend: ~s (expected a procedure)" backend))
    (unless (or (not extension) (string? extension))
      (errorf <sxmml-value-error> "invalid mode output extension: ~s (expected a string or #f)" extension))
    (let1 names (cons (slot-ref mode 'name) aliases)
      (for-each (^[name]
                  (and-let1 owner (hash-table-get %sxmml-modes name #f)
                    (errorf <sxmml-value-error> "invalid mode name: ~a (already registered for ~a)"
                            name (slot-ref owner 'name))))
                names)
      (for-each (cut hash-table-set! %sxmml-modes <> mode) names))))

;; 正式名または別名のシンボル `name` で共有モード表を検索し、一致する `<sxmml-mode>`（未登録は `#f`）を返す。
;; `name` がシンボルでない場合は `<sxmml-value-error>` を送出する。
(define (sxmml-mode-find name)
  (%mode-name-check name)
  (hash-table-get %sxmml-modes name #f))

;; 共有モード表に登録されている `<sxmml-mode>` の重複なしリストを返す。順序は規定しない。
(define (sxmml-mode-list)
  (delete-duplicates (hash-table-values %sxmml-modes) eq?))

;; 現在の環境で選択中の `<sxmml-mode>` を返す。未選択なら `#f`。
(define (sxmml-mode-get)
  (slot-ref (sxmml-environment) 'mode))

;; 正式名または別名のシンボル `name` が現在の選択モードと一致するかを返す。
;; `name` がシンボルでない場合は `<sxmml-value-error>` を送出する。
(define (sxmml-mode-selected? name)
  (and-let1 mode (sxmml-mode-find name)
    (eq? mode (sxmml-mode-get))))

;; 正式名または別名のシンボル `name` のモードを選択し、現在の環境の `mode` スロットを更新して `setup` があれば実行する。
;; `name` がシンボルでない場合は `<sxmml-value-error>`、未登録の場合は `<sxmml-reference-error>` を送出する。
(define (sxmml-mode-select! name)
  (let1 mode (or (sxmml-mode-find name)
                (errorf <sxmml-reference-error> "undefined mode: ~a" name))
    (slot-set! (sxmml-environment) 'mode mode)
    (and-let1 setup (slot-ref mode 'setup) (setup))))

;; `(sxmml-mode name)` — モード名 `name` をクオートして選択する公開マクロ。
;; 構文・識別子違反時は `<sxmml-form-syntax-error>`。`(sxmml-mode-fixed)` が真のときは警告を出して無視する。
(define-syntax sxmml-mode
  (er-macro-transformer
    (^[form rename id=?]
      (match form
        [(_ name)
         (unless (identifier? name)
           (sxmml-form-error form "invalid sxmml-mode name: ~s (expected a symbol)" (unwrap-syntax name)))
         (sxmml-form-wrap form rename
           (quasirename rename
             `(%sxmml-mode-select ,(sxmml-form-location form) ',name)))]
        [_ (sxmml-form-error form "invalid sxmml-mode form: expected (sxmml-mode mode)")]))))

(define (%sxmml-mode-select location name)
  (if (sxmml-mode-fixed)
    (sxmml-form-warn-at location "sxmml-mode in source is ignored; mode is already set to ~a"
                        (slot-ref (sxmml-mode-get) 'name))
    (sxmml-mode-select! name)))

;;;
;;; メタデータ
;;;

;; 現在の環境の `metadata` 表から `key` に対応する値を返す。未登録なら `#f`。
(define (sxmml-metadata-get key)
  (hash-table-get (slot-ref (sxmml-environment) 'metadata) key #f))
;; 現在の環境の `metadata` 表へ `key` と `value` を登録・上書きする。
(define (sxmml-metadata-set! key value)
  (hash-table-set! (slot-ref (sxmml-environment) 'metadata) key value))

;; `(define-metadata key value)` — `key` を小文字シンボルへ正規化し、`value` を式として評価して `sxmml-metadata-set!` へ渡す公開マクロ。
;; 括弧の中が全て文字列の旧書式 `(define-metadata key ("a" "b"))` は展開時に非推奨警告を出して文字列リストとして受理する。
;; 形式・キー違反は `<sxmml-form-syntax-error>`。値の型は各バックエンドが検査する。
(define-syntax define-metadata
  (er-macro-transformer
    (^[form rename id=?]
      (define (keysym key)
        (unless (identifier? key)
          (sxmml-form-error form "invalid define-metadata key: ~s (expected a symbol)" (unwrap-syntax key)))
        (string->symbol (string-downcase (symbol->string (identifier->symbol key)))))
      (define (old-form? x) (and (pair? x) (list? x) (every string? x)))
      (match form
        [(_ key (? old-form? strings))
         (sxmml-form-warn form "(define-metadata ~a (\"...\" ...)) is deprecated; use (list \"...\" ...) or '(\"...\" ...)"
                          (keysym key))
         (sxmml-form-wrap form rename
           (quasirename rename `(sxmml-metadata-set! ',(keysym key) (list ,@strings))))]
        [(_ key value)
         (sxmml-form-wrap form rename
           (quasirename rename `(sxmml-metadata-set! ',(keysym key) ,value)))]
        [_ (sxmml-form-error form "invalid define-metadata form: expected (define-metadata key value)")]))))

;;;
;;; LFO
;;;

;; 現在の環境の `lfo` 表から `id` に対応する `<sxmml-lfo>` を返す。未登録の場合は Gauche のハッシュ表検索エラー。
(define (sxmml-lfo-get id)
  (hash-table-get (slot-ref (sxmml-environment) 'lfo) id))
;; `<sxmml-lfo>` を生成して現在の環境の `lfo` 表へ登録・上書きする。
;; `data` がプロパーリストでない場合は `<sxmml-value-error>` を送出し既存値を保持する。
(define (sxmml-lfo-set! id type data)
  (unless (list? data)
    (errorf <sxmml-value-error> "invalid LFO values: ~a is ~s (expected a proper list)" id data))
  (hash-table-set! (slot-ref (sxmml-environment) 'lfo) id
                   (make <sxmml-lfo> :id id :type type :value data)))

;; `(define-lfo id [type] value)` — LFO 定義を登録する公開マクロ（`type` 省略時は `default`）。
;; 新書式は `value` を式として評価し、旧書式 `(value ...)` は展開時に非推奨警告を出して `(list ...)` へ展開する。
;; 形式・名前・種類違反は `<sxmml-form-syntax-error>`。
(define-syntax define-lfo
  (er-macro-transformer
    (^[form rename id=?]
      (%define-lfo/envelope-expand form rename id=? "define-lfo" 'sxmml-lfo-set!))))


;;;
;;; エンベロープ
;;;

;; 現在の環境の `envelope` 表から `id` に対応する `<sxmml-envelope>` を返す。未登録の場合は Gauche のハッシュ表検索エラー。
(define (sxmml-envelope-get id)
  (hash-table-get (slot-ref (sxmml-environment) 'envelope) id))
;; `<sxmml-envelope>` を生成して現在の環境の `envelope` 表へ登録・上書きする。
;; `data` がプロパーリストでない場合は `<sxmml-value-error>` を送出し既存値を保持する。
(define (sxmml-envelope-set! id type data)
  (unless (list? data)
    (errorf <sxmml-value-error> "invalid envelope values: ~a is ~s (expected a proper list)" id data))
  (hash-table-set! (slot-ref (sxmml-environment) 'envelope) id
                   (make <sxmml-envelope> :id id :type type :value data)))

;; `(define-envelope id [type] value)` — エンベロープ定義を登録する公開マクロ（`type` 省略時は `default`）。
;; 新書式・旧書式の扱いと構文検査は `define-lfo` と共通。
(define-syntax define-envelope
  (er-macro-transformer
    (^[form rename id=?]
      (%define-lfo/envelope-expand form rename id=? "define-envelope" 'sxmml-envelope-set!))))

;; 新書式の値は式として評価する。旧書式は要素の評価を維持し、展開時に警告する。
;; 名前・種類と形は展開時に検査し、既知の値エラーには定義の位置を付ける。
(define (%define-lfo/envelope-expand form rename id=? name set-proc)
  (define (invalid-form)
    (sxmml-form-error form "invalid ~a form: expected (~a id [type] value)" name name))
  (define (new-value-form? value)
    (match value
      [(head . _)
       (and (identifier? head)
            (or (id=? head (rename 'list))
                (id=? head (rename 'quote))
                (id=? head (rename 'quasiquote))))]
      [() #f]
      [_ #t]))
  (define (expand id type value)
    (let1 idsym (sxmml-form-name->symbol form name id)
      (unless (identifier? type)
        (sxmml-form-error form "invalid ~a type: ~s (expected a symbol)" name (unwrap-syntax type)))
      (let1 expression
          (cond [(new-value-form? value) value]
                [(list? value)
                 (sxmml-form-warn form "(~a ~s (value ...)) is deprecated; use (list value ...)" name idsym)
                 (quasirename rename `(list ,@value))]
                [else (invalid-form)])
        (sxmml-form-wrap form rename
          (quasirename rename
            `(,(rename set-proc) ',idsym ',type ,expression))))))
  (match form
    [(_ id value) (expand id 'default value)]
    [(_ id (? (^[x] (not (list? x))) type) value) (expand id type value)]
    [_ (invalid-form)]))

;;;
;;; トラック
;;;

;; 現在の環境の `track` 表から `track` に対応する `<sxmml-mml-context>` を返す。未登録なら `#f`。
(define (sxmml-track-get track)
  (hash-table-get (slot-ref (sxmml-environment) 'track) track #f))
;; 初期化引数 `params` から新しい `<sxmml-mml-context>` を生成し、`track` 表へ登録・置換する。
;; `:sound-source` の型違反（シンボルまたは `#f` 以外）および他トラックとの `:part` 重複は `<sxmml-value-error>` とし、`track` 表を変更しない。
(define (sxmml-track-set! track . params)
  (let* ([tracks (slot-ref (sxmml-environment) 'track)]
         [ctx (apply make <sxmml-mml-context> :track track params)]
         [part (slot-ref ctx 'part)]
         [source (slot-ref ctx 'sound-source)]
         [owner (and part (hash-table-find tracks
                  (^[name other]
                    (and (not (eq? name track)) (eq? (slot-ref other 'part) part)
                         (cons name other)))))])
    (unless (or (not source) (symbol? source))
      (errorf <sxmml-value-error> "invalid track ~s sound-source: ~s (expected a symbol or #f)" track source))
    (when owner
      (errorf <sxmml-value-error> "invalid track ~s part: ~s (already assigned to track ~s)"
              track part (car owner)))
    (hash-table-set! tracks track ctx)))
;; 登録済みトラックの名前を `old-name` から `new-name` へ変更する。同じコンテキストを保持するためパート・IR・解析状態は引き継がれる。
;; 型違反・移動先重複は `<sxmml-value-error>`、移動元未登録は `<sxmml-reference-error>` とし、失敗時は状態を変更しない。
(define (sxmml-track-rename! old-name new-name)
  (unless (symbol? old-name)
    (errorf <sxmml-value-error> "invalid rename-track source: ~s (expected a symbol)" old-name))
  (unless (symbol? new-name)
    (errorf <sxmml-value-error> "invalid rename-track destination: ~s (expected a symbol)" new-name))
  (let* ([tracks (slot-ref (sxmml-environment) 'track)]
         [ctx (sxmml-track-get old-name)])
    (unless ctx
      (errorf <sxmml-reference-error> "undefined track: ~a" old-name))
    (when (hash-table-exists? tracks new-name)
      (errorf <sxmml-value-error> "invalid rename-track destination: ~s (already registered)" new-name))
    (slot-set! ctx 'track new-name)
    (hash-table-set! tracks new-name ctx)
    (hash-table-delete! tracks old-name)))
;; 現在の環境の `track` 表から `track` を削除する。
(define (sxmml-track-delete! track)
  (hash-table-delete! (slot-ref (sxmml-environment) 'track) track))
;; 現在の環境の `track` 表からすべてのトラックを削除する。
(define (sxmml-track-clear!)
  (hash-table-clear! (slot-ref (sxmml-environment) 'track)))
;; 現在の環境に登録されているトラック名のリストを返す。順序は保証しない。
(define (sxmml-track-list)
  (hash-table-keys (slot-ref (sxmml-environment) 'track)))
;; 現在の環境の `track` 表から、`part` が真かつ `part` スロットが `eq?` で一致する最初のトラック名を返す。該当なしは `#f`。
(define (sxmml-track-find part)
  (hash-table-find (slot-ref (sxmml-environment) 'track)
                   (^[k v] (and part (eq? (slot-ref v 'part) part) k))))

;; 登録済みトラック `track` の `compiled-data` へ IR 列 `ir` を cons 木で追加する。`track` 未登録時は何もしない。
(define (sxmml-ir-register! ir track)
  (if-let1 ctx (sxmml-track-get track)
    (slot-set! ctx 'compiled-data (if (null? (slot-ref ctx 'compiled-data))
                                    ir
                                    (cons (slot-ref ctx 'compiled-data) ir)))))

;; `(define-track track param ...)` / `(define-track (track ...) param ...)` — 1 つまたは複数のトラックを登録する公開マクロ。
;; 引数不足・空リスト・複数指定での `:part` 指定・識別子以外のトラック名は `<sxmml-form-syntax-error>`。
;; 複数指定では指定順に展開し、パラメータ式はトラックごとに評価する。
(define-syntax define-track
  (er-macro-transformer
    (^[form rename id=?]
      (define (build-track-registration track param)
        (unless (identifier? track)
          (sxmml-form-error form "invalid define-track name: ~s (expected a symbol)" (unwrap-syntax track)))
        (sxmml-form-wrap form rename
          (quasirename rename
            `(sxmml-track-set! ',track ,@param))))
      (match form
        [(_ () param ...)
         (sxmml-form-error form "define-track requires at least one track name")]
        [(_ (track ..1) param ...)
         (when (any (^[kv] (eq? (car kv) :part))
                    (slices param 2))
           (sxmml-form-error
            form
            "invalid define-track form: :part requires a single track"))
         (quasirename rename
           `(begin
              ,@(map (cut build-track-registration <> param) track)))]
        [(_ track param ...)
         (build-track-registration track param)]
        [_ (sxmml-form-error form "invalid define-track form: expected (define-track track [option ...]) or (define-track (track ...) [option ...])")]))))

;; `(rename-track old-name new-name)` — トラックの登録名を変更する公開マクロ。
;; 構文・識別子違反は `<sxmml-form-syntax-error>`。展開先で `sxmml-track-rename!` を呼ぶ。
(define-syntax rename-track
  (er-macro-transformer
    (^[form rename id=?]
      (match form
        [(_ old-name new-name)
         (unless (identifier? old-name)
           (sxmml-form-error form "invalid rename-track source: ~s (expected a symbol)" (unwrap-syntax old-name)))
         (unless (identifier? new-name)
           (sxmml-form-error form "invalid rename-track destination: ~s (expected a symbol)" (unwrap-syntax new-name)))
         (sxmml-form-wrap form rename
           (quasirename rename
             `(sxmml-track-rename! ',old-name ',new-name)))]
        [_ (sxmml-form-error form "invalid rename-track form: expected (rename-track old-name new-name)")]))))
