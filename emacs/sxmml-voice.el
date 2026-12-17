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

;;; OPN 音色・LFO カタログ (.sxv) の閲覧・挿入・書き戻し機能。

(require 'cl-lib)
(require 'subr-x)
(require 'tabulated-list)
(require 'sxmml-mode)

;;;
;;; カスタム変数・定数
;;;

(defcustom sxmml-voice-library-files nil
  "読み込む sxmml 音色・LFO カタログファイル（.sxv）のパス一覧。
複数指定時は先頭から順に読み込み、同名 ID は後勝ちでマージする。
Emacs 自身が直接読み書きするため `sxmml-compile-filename-function' は適用しない。"
  :type '(repeat file)
  :group 'sxmml)

(defcustom sxmml-voice-library-export-file nil
  "新規音色の書き戻し先 .sxv ファイル。
nil の場合は `sxmml-voice-library-files' の末尾ファイルへ保存する。"
  :type '(choice (const :tag "Last file in library list" nil) file)
  :group 'sxmml)

(defcustom sxmml-voice-preset-name-format "!%s"
  "挿入時に生成する MML プリセット変数名の書式および書き戻し時の検出規則。
%s が音色 ID（バリエーション時は ID-variant）に置換される。
nil の場合はプリセット変数定義の自動生成・自動抽出を行わない。"
  :type '(choice (string :tag "Format string")
                 (const :tag "Do not generate define" nil))
  :group 'sxmml)

(defconst sxmml-voice--id-regexp "\\`[a-z][a-z0-9-]*\\'"
  "カタログ内の音色 ID・LFO ID・プリセットキー・プロファイル名に許可する正規表現。")

(defconst sxmml-voice--browser-buffer-name "*sxmml-voices*"
  "音色ブラウザ一覧のバッファ名。")

(defconst sxmml-voice--preview-buffer-name "*sxmml-voice-preview*"
  "音色ブラウザの連動プレビューバッファ名。")

(defconst sxmml-voice--export-buffer-name "*sxmml-voice-export*"
  "音色書き戻しの確認バッファ名。")

(defconst sxmml-voice--alfb-ranges
  '((AL 0 7) (FB 0 7))
  "OPN 音色 AL/FB の許容範囲。")

(defconst sxmml-voice--op-base-ranges
  '((AR 0 31) (DR 0 31) (SR 0 31) (RR 0 15) (SL 0 15)
    (TL 0 127) (KS 0 3) (ML 0 15) (DT -3 7))
  "OPN 音色オペレータの先頭 9 項目の許容範囲。")

;;;
;;; 検証・正規化・文字列整形
;;;

(defun sxmml-voice--valid-id-p (sym)
  "SYM がカタログ ID 規約に適合するシンボルであれば非 nil を返す。"
  (let ((case-fold-search nil))
    (and (symbolp sym)
         (not (memq sym '(nil t)))
         (string-match-p sxmml-voice--id-regexp (symbol-name sym)))))

(defun sxmml-voice--operator-ranges (len)
  "オペレータ要素数 LEN (9〜12) に対応する範囲定義リストを返す。"
  (pcase len
    (9 sxmml-voice--op-base-ranges)
    (10 (append sxmml-voice--op-base-ranges '((AM 0 1))))
    (11 (append sxmml-voice--op-base-ranges '((SEG 0 15) (AM 0 1))))
    (12 (append sxmml-voice--op-base-ranges '((DT2 0 3) (SEG 0 15) (AM 0 1))))
    (_ nil)))

(defun sxmml-voice--normalize-operator (op &optional label)
  "OP (9〜12 個の整数リスト) を検査し、負 DT 正規化・10 値化を行ったリストを返す。
11 値で SEG=0、12 値で DT2=0 かつ SEG=0 の場合は末尾 AM を保ったまま 10 値へ正規化する。
それ以外の 11/12 値は末尾 AM の並びを保ったまま返す。違反時は `user-error'。"
  (unless (proper-list-p op)
    (user-error "%s: オペレータはリストで指定してください: %S" (or label "voice") op))
  (let* ((len (length op))
         (ranges (sxmml-voice--operator-ranges len)))
    (unless ranges
      (user-error "%s: オペレータの要素数は 9〜12 個である必要があります (実際: %d)"
                  (or label "voice") len))
    (let ((checked
           (cl-mapcar
            (lambda (v r)
              (pcase-let ((`(,name ,low ,high) r))
                (unless (and (integerp v) (<= low v) (<= v high))
                  (user-error "%s: %s の値 %S が範囲外です (%d〜%d)"
                              (or label "voice") name v low high))
                (if (and (eq name 'DT) (< v 0))
                    (+ 4 (abs v))
                  v)))
            op ranges)))
      (pcase len
        (9 (append checked '(0)))
        (10 checked)
        (11 (let ((seg (nth 9 checked))
                  (am (nth 10 checked)))
              (if (= seg 0)
                  (append (cl-subseq checked 0 9) (list am))
                checked)))
        (12 (let ((dt2 (nth 9 checked))
                  (seg (nth 10 checked))
                  (am (nth 11 checked)))
              (if (and (= dt2 0) (= seg 0))
                  (append (cl-subseq checked 0 9) (list am))
                checked)))))))

(defun sxmml-voice--align-operators (ops)
  "4 オペレータ OPS の長さが 11/12 値と 10 値で混在するとき、最大長へ列位置を揃えて返す。"
  (let ((max-len (apply #'max (mapcar #'length ops))))
    (if (<= max-len 10)
        ops
      (mapcar
       (lambda (op)
         (let ((len (length op)))
           (cond
            ((= len max-len) op)
            ((and (= max-len 11) (= len 10))
             ;; 10 値 (.. dt am) -> 11 値 (.. dt 0 am)
             (append (cl-subseq op 0 9) (list 0 (nth 9 op))))
            ((and (= max-len 12) (= len 10))
             ;; 10 値 (.. dt am) -> 12 値 (.. dt 0 0 am)
             (append (cl-subseq op 0 9) (list 0 0 (nth 9 op))))
            ((and (= max-len 12) (= len 11))
             ;; 11 値 (.. dt seg am) -> 12 値 (.. dt 0 seg am)
             (append (cl-subseq op 0 9) (list 0 (nth 9 op) (nth 10 op))))
            (t op))))
       ops))))

(defun sxmml-voice--check-alfb (alfb &optional label)
  "ALFB (2 個の整数リスト) を検査して返す。違反時は `user-error'。"
  (unless (and (proper-list-p alfb) (= (length alfb) 2))
    (user-error "%s: (al fb) は 2 要素のリストで指定してください: %S" (or label "voice") alfb))
  (cl-mapcar
   (lambda (v r)
     (pcase-let ((`(,name ,low ,high) r))
       (unless (and (integerp v) (<= low v) (<= v high))
         (user-error "%s: %s の値 %S が範囲外です (%d〜%d)"
                     (or label "voice") name v low high))
       v))
   alfb sxmml-voice--alfb-ranges))

(defun sxmml-voice--check-forbidden-tokens (&optional source-name)
  "現在バッファの文字列・コメント外に禁止リテラル (nil/t/#/[ /]) があれば `user-error'。
Elisp の `read' は `nil' と `()' を区別できないため、字句レベルで検査する。"
  (save-excursion
    (with-syntax-table scheme-mode-syntax-table
      (let ((case-fold-search nil))
        (goto-char (point-min))
        (while (re-search-forward "\\(?:\\_<\\(?:nil\\|t\\)\\_>\\|[]#[]\\)" nil t)
          (let ((pos (match-beginning 0))
                (tok (match-string-no-properties 0)))
            (let ((ppss (save-excursion (syntax-ppss pos))))
              (unless (or (nth 3 ppss) (nth 4 ppss))
                (user-error "%s:%d: .sxv では `%s' を使用できません"
                            (or source-name (buffer-name))
                            (line-number-at-pos pos)
                            tok)))))))))

(defun sxmml-voice--escape-string (str)
  "STR を Gauche (R7RS) と Emacs Lisp 双方の `read' で読める文字列リテラルへ変換する。"
  (let ((out (list "\"")))
    (dotimes (i (length str))
      (let ((ch (aref str i)))
        (push (pcase ch
                (?\\ "\\\\")
                (?\" "\\\"")
                (?\n "\\n")
                (?\r "\\r")
                (?\t "\\t")
                (_ (char-to-string ch)))
              out)))
    (push "\"" out)
    (apply #'concat (nreverse out))))

(defun sxmml-voice--extract-lfo-refs (presets)
  "PRESETS (連想リスト) の MML 文字列群から参照 LFO 名シンボルの重複なしリストを返す。
`M{<id> <ch>}' の第 1 トークンおよび `H{<id>}' を対象とする。"
  (let ((case-fold-search nil)
        refs)
    (dolist (pair presets)
      (let ((mml (cdr pair))
            (pos 0))
        (while (string-match
                "\\(?:M[ \t\n]*{[ \t\n]*\\([^ \t\n{}]+\\)[ \t\n]+[^ \t\n{}]+[ \t\n]*}\\|H[ \t\n]*{[ \t\n]*\\([^ \t\n{}]+\\)[ \t\n]*}\\)"
                mml pos)
          (let* ((name (or (match-string 1 mml) (match-string 2 mml)))
                 (sym (intern name)))
            (unless (memq sym refs)
              (push sym refs)))
          (setq pos (match-end 0)))))
    (nreverse refs)))

;;;
;;; 共通フォーマッタ
;;;

(defun sxmml-voice--op-header-comment (ops)
  "OPS の要素数に応じたヘッダコメント行文字列（先頭スペース含む）を返す。"
  (let ((max-len (apply #'max (mapcar #'length ops))))
    (pcase max-len
      (11 "  ;;  ar  dr  sr  rr  sl  tl  ks  ml  dt seg  am\n")
      (12 "  ;;  ar  dr  sr  rr  sl  tl  ks  ml  dt dt2 seg  am\n")
      (_  "  ;;  ar  dr  sr  rr  sl  tl  ks  ml  dt am\n"))))

(defun sxmml-voice--format-value-cell (v)
  "OPN 音色の 1 パラメータ値 V を 3 桁ゼロ埋めまたは文字列へ整形する。"
  (if (integerp v) (format "%03d" v) (format "%s" v)))

(defun sxmml-voice--format-opn-voice-body (alfb ops &optional indent)
  "ALFB と OPS を標準 6 行レイアウトの文字列へ整形する。"
  (let ((pad (or indent ""))
        (aligned-ops (if (cl-every (lambda (op) (cl-every #'integerp op)) ops)
                         (sxmml-voice--align-operators ops)
                       ops)))
    (concat
     (format "(%s)   ; alg fbl\n"
             (mapconcat #'sxmml-voice--format-value-cell alfb " "))
     pad (sxmml-voice--op-header-comment aligned-ops)
     (mapconcat
      (lambda (op)
        (concat pad "  (  "
                (mapconcat #'sxmml-voice--format-value-cell op " ")
                ")"))
      aligned-ops
      "\n"))))

(defun sxmml-voice--format-define-opn-voice (id alfb ops)
  "曲ソースへ展開する `(define-opn-voice ...)' フォーム文字列を返す。"
  (format "(define-opn-voice %s  %s)"
          id
          (sxmml-voice--format-opn-voice-body alfb ops "")))

(defun sxmml-voice--format-define-lfo (id type values)
  "曲ソースへ展開する `(define-lfo ...)' フォーム文字列を返す。"
  (let ((vals (mapconcat #'number-to-string values " ")))
    (if (and type (not (eq type 'default)))
        (format "(define-lfo %s %s '(%s))" id type vals)
      (format "(define-lfo %s '(%s))" id vals))))

(defun sxmml-voice--format-sxv-entry (entry &optional include-empty)
  "音色 ENTRY (plist) を .sxv 形式の `(opn-voice ...)' 文字列へ整形する。
INCLUDE-EMPTY が非 nil のときは編集テンプレート用に空の category/tags/note も出力する。"
  (let* ((id (plist-get entry :id))
         (cat (plist-get entry :category))
         (tags (plist-get entry :tags))
         (note (plist-get entry :note))
         (presets (plist-get entry :presets))
         (alfb (plist-get entry :alfb))
         (ops (plist-get entry :ops))
         (lines (list (format "(opn-voice %s" id))))
    (cond
     (cat (push (format "  (category %s)" cat) lines))
     (include-empty (push "  (category)" lines)))
    (cond
     (tags (push (format "  (tags %s)" (mapconcat #'symbol-name tags " ")) lines))
     (include-empty (push "  (tags)" lines)))
    (cond
     ((and note (not (string-empty-p note)))
      (push (format "  (note %s)" (sxmml-voice--escape-string note)) lines))
     (include-empty
      (push "  (note \"\")" lines)))
    (cond
     (presets
      (let* ((key-width (apply #'max (mapcar (lambda (p) (length (symbol-name (car p)))) presets)))
             (fmt (format "   (%%-%ds %%s)" key-width))
             (plines (mapcar (lambda (p)
                               (format fmt (symbol-name (car p))
                                       (sxmml-voice--escape-string (cdr p))))
                             presets)))
        (push (concat "  (presets\n" (string-join plines "\n") ")") lines)))
     (include-empty
      (push "  (presets)" lines)))
    (push (format "  (voice %s))" (sxmml-voice--format-opn-voice-body alfb ops "  ")) lines)
    (string-join (nreverse lines) "\n")))

;;;
;;; .sxv カタログ読み込み
;;;

(defun sxmml-voice--parse-lfo-preset (form file line)
  "トップレベル `(lfo-preset ...)' FORM を検証して plist を返す。"
  (let ((loc (format "%s:%d" file line)))
    (unless (and (proper-list-p form) (>= (length form) 2))
      (user-error "%s: 不正な lfo-preset フォームです" loc))
    (let ((id (nth 1 form))
          (fields (nthcdr 2 form))
          (type 'default)
          (note "")
          backends)
      (unless (sxmml-voice--valid-id-p id)
        (user-error "%s: 不正な lfo-preset ID です: %S" loc id))
      (dolist (field fields)
        (unless (and (consp field) (proper-list-p field) (symbolp (car field)))
          (user-error "%s: 不正な lfo-preset フィールドです: %S" loc field))
        (pcase (car field)
          ('type
           (unless (and (= (length field) 2) (symbolp (cadr field))
                        (not (memq (cadr field) '(nil t))))
             (user-error "%s: 不正な type 指定です: %S" loc field))
           (setq type (cadr field)))
          ('note
           (unless (and (= (length field) 2) (stringp (cadr field)))
             (user-error "%s: note は文字列で指定してください: %S" loc field))
           (setq note (cadr field)))
          ('backends
           (dolist (b (cdr field))
             (unless (and (consp b) (proper-list-p b) (>= (length b) 2)
                          (sxmml-voice--valid-id-p (car b))
                          (cl-every #'integerp (cdr b)))
               (user-error "%s: 不正な backends エントリです: %S" loc b))
             (when (assoc (car b) backends)
               (user-error "%s: lfo-preset %s の backend `%s' が重複しています" loc id (car b)))
             (push (cons (car b) (cdr b)) backends)))
          (_ nil)))
      (unless backends
        (user-error "%s: lfo-preset %s に backends がありません" loc id))
      (list :id id :type type :note note :backends (nreverse backends) :file file))))

(defun sxmml-voice--parse-opn-voice (form file line &optional strict)
  "トップレベル `(opn-voice ...)' FORM を検証して plist を返す。
STRICT が非 nil のときは未知フィールドやフィールド重複もエラーにする。"
  (let ((loc (format "%s:%d" file line)))
    (unless (and (proper-list-p form) (>= (length form) 2))
      (user-error "%s: 不正な opn-voice フォームです" loc))
    (let ((id (nth 1 form))
          (fields (nthcdr 2 form))
          seen-fields cat tags (note "") presets alfb ops)
      (unless (sxmml-voice--valid-id-p id)
        (user-error "%s: 不正な opn-voice ID です: %S" loc id))
      (dolist (field fields)
        (unless (and (consp field) (proper-list-p field) (symbolp (car field)))
          (user-error "%s: 不正な opn-voice フィールドです: %S" loc field))
        (let ((key (car field)))
          (when (and strict (memq key seen-fields))
            (user-error "%s: フィールド `%s' が重複しています" loc key))
          (push key seen-fields)
          (pcase key
            ('category
             (when (cdr field)
               (unless (and (= (length field) 2) (sxmml-voice--valid-id-p (cadr field)))
                 (user-error "%s: 不正な category です: %S" loc field))
               (setq cat (cadr field))))
            ('tags
             (dolist (tg (cdr field))
               (unless (sxmml-voice--valid-id-p tg)
                 (user-error "%s: 不正な tag です: %S" loc tg)))
             (setq tags (cdr field)))
            ('note
             (when (cdr field)
               (unless (and (= (length field) 2) (stringp (cadr field)))
                 (user-error "%s: note は文字列で指定してください: %S" loc field))
               (setq note (cadr field))))
            ('presets
             (dolist (pr (cdr field))
               (unless (and (consp pr) (proper-list-p pr) (= (length pr) 2)
                            (sxmml-voice--valid-id-p (car pr))
                            (stringp (cadr pr)))
                 (user-error "%s: 不正な preset エントリです: %S" loc pr))
               (when (assoc (car pr) presets)
                 (user-error "%s: opn-voice %s の preset `%s' が重複しています" loc id (car pr)))
               (push (cons (car pr) (cadr pr)) presets)))
            ('voice
             (unless (= (length (cdr field)) 5)
               (user-error "%s: voice には (al fb) と 4 オペレータが必要です" loc))
             (setq alfb (sxmml-voice--check-alfb (nth 1 field) (format "%s (%s)" loc id)))
             (setq ops (cl-loop for op in (nthcdr 2 field)
                                for idx from 1
                                collect (sxmml-voice--normalize-operator
                                         op (format "%s (%s op%d)" loc id idx)))))
            (_
             (when strict
               (user-error "%s: 未知の opn-voice フィールドです: `%s'" loc key))))))
      (unless (and alfb ops)
        (user-error "%s: opn-voice %s に voice 定義がありません" loc id))
      (list :id id
            :category cat
            :tags tags
            :note note
            :presets (nreverse presets)
            :alfb alfb
            :ops (sxmml-voice--align-operators ops)
            :file file))))

(defun sxmml-voice--load-file (path)
  "単一の .sxv ファイル PATH を読み込み `(:voices ... :lfos ...)' を返す。"
  (let* ((file (expand-file-name path))
         (coding-system-for-read 'utf-8)
         voices lfos)
    (unless (file-readable-p file)
      (user-error "カタログファイルを読み込めません: %s" file))
    (with-temp-buffer
      (insert-file-contents file)
      (sxmml-voice--check-forbidden-tokens file)
      (goto-char (point-min))
      (let ((done nil))
        (while (not done)
          (skip-chars-forward " \t\n\r\f")
          (while (looking-at ";")
            (forward-line 1)
            (skip-chars-forward " \t\n\r\f"))
          (if (eobp)
              (setq done t)
            (let ((line (line-number-at-pos (point))))
              (condition-case err
                  (let ((form (read (current-buffer))))
                    (when (listp form)
                      (pcase (car form)
                        ('lfo-preset
                         (let ((entry (sxmml-voice--parse-lfo-preset form file line)))
                           (push (cons (plist-get entry :id) entry) lfos)))
                        ('opn-voice
                         (let ((entry (sxmml-voice--parse-opn-voice form file line)))
                           (push (cons (plist-get entry :id) entry) voices)))
                        (_ nil))))
                (user-error (signal (car err) (cdr err)))
                (error
                 (user-error "%s:%d: .sxv の構文エラー: %s"
                             file line (error-message-string err)))))))))
    (list :voices (nreverse voices) :lfos (nreverse lfos))))

(defun sxmml-voice--merge-alist (base additions)
  "連想リスト BASE に ADDITIONS を後勝ちでマージして返す（既存キーの位置は維持、入力非破壊）。"
  (let ((result (copy-alist base)))
    (dolist (pair additions)
      (let ((existing (assoc (car pair) result)))
        (if existing
            (setcdr existing (cdr pair))
          (setq result (append result (list (cons (car pair) (cdr pair))))))))
    result))

(defun sxmml-voice--load-catalog (&optional files)
  "カタログファイル群 FILES（省略時 `sxmml-voice-library-files'）を後勝ちで読み込む。"
  (let ((paths (or files sxmml-voice-library-files))
        voices lfos)
    (unless paths
      (user-error "`sxmml-voice-library-files' にカタログファイル (.sxv) を設定してください"))
    (dolist (path paths)
      (let ((loaded (sxmml-voice--load-file path)))
        (setq voices (sxmml-voice--merge-alist voices (plist-get loaded :voices)))
        (setq lfos (sxmml-voice--merge-alist lfos (plist-get loaded :lfos)))))
    (list :voices voices :lfos lfos)))

;;;
;;; 音色・LFO 挿入処理
;;;

(defun sxmml-voice--local-variables-start ()
  "現在バッファ末尾 3,000 文字以内にある `Local Variables:' ブロックの開始位置を返す。
該当がなければ nil を返す。"
  (save-excursion
    (let* ((case-fold-search t)
           (limit (max (point-min) (- (point-max) 3000)))
           (page-start (progn
                         (goto-char (point-max))
                         (if (search-backward "\f" limit t) (point) limit))))
      (goto-char (point-max))
      (when (re-search-backward "^[ \t;]*Local Variables:[ \t]*$" page-start t)
        (line-beginning-position)))))

(defun sxmml-voice--preset-variable-name (id preset-key)
  "音色 ID と PRESET-KEY から `sxmml-voice-preset-name-format' に従う変数名文字列を返す。"
  (when sxmml-voice-preset-name-format
    (let ((base (if (eq preset-key 'default)
                    (symbol-name id)
                  (format "%s-%s" id preset-key))))
      (format sxmml-voice-preset-name-format base))))

(defun sxmml-voice--format-preset-mml (id mml)
  "音色 ID とプリセット MML 文字列を合成した文字列を返す。"
  (let ((trimmed (string-trim mml)))
    (if (string-empty-p trimmed)
        (format "@{%s}" id)
      (format "@{%s} %s" id trimmed))))

(defun sxmml-voice--insert-opn-voice-at-end (voice-text)
  "現在バッファの `Local Variables:' 直前またはバッファ末尾へ VOICE-TEXT を挿入し、開始行番号を返す。"
  (save-excursion
    (let* ((lv-pos (sxmml-voice--local-variables-start))
           (tail-end (or lv-pos (point-max))))
      (goto-char tail-end)
      (skip-chars-backward " \t\n")
      (delete-region (point) tail-end)
      (unless (bobp)
        (insert "\n\n"))
      (let ((start-line (line-number-at-pos (point))))
        (insert voice-text)
        (if lv-pos
            (insert "\n\n")
          (insert "\n"))
        start-line))))

(defun sxmml-voice--insert-into-buffer (buf id preset-keys voice-only &optional catalog)
  "バッファ BUF へカタログの音色 ID を挿入する。
VOICE-ONLY が非 nil ならカーソル位置へ `(define-opn-voice ...)' のみ挿入する。
それ以外は PRESET-KEYS に対応するプリセット変数をカーソル位置へ、
音色定義本体を `Local Variables:' 直前またはバッファ末尾へ挿入する。"
  (let* ((cat (or catalog (sxmml-voice--load-catalog)))
         (entry (cdr (assoc id (plist-get cat :voices)))))
    (unless entry
      (user-error "カタログに音色 `%s' が見つかりません" id))
    (let ((voice-text (sxmml-voice--format-define-opn-voice
                       id (plist-get entry :alfb) (plist-get entry :ops)))
          (presets (plist-get entry :presets)))
      (with-current-buffer buf
        (atomic-change-group
          (if voice-only
              (let ((start (point)))
                (insert voice-text "\n")
                (indent-region start (point))
                (message "音色 '%s' をカーソル位置へ挿入しました" id))
            (let ((inserted-vars nil))
              ;; 末尾の削除処理でカーソル行を巻き込まないよう、プリセットを先に挿入する
              (when (and sxmml-voice-preset-name-format preset-keys)
                (let ((pstart (point))
                      (lines nil))
                  (dolist (pkey preset-keys)
                    (let ((pair (assoc pkey presets)))
                      (when pair
                        (let ((var (sxmml-voice--preset-variable-name id pkey))
                              (mml (sxmml-voice--format-preset-mml id (cdr pair))))
                          (push var inserted-vars)
                          (push (format "(define %s %s)"
                                        var (sxmml-voice--escape-string mml))
                                lines)))))
                  (when lines
                    (insert (string-join (nreverse lines) "\n") "\n")
                    (indent-region pstart (point)))))
              (let ((voice-line (sxmml-voice--insert-opn-voice-at-end voice-text)))
                (if inserted-vars
                    (message "音色 '%s' を挿入しました（定義: L%d、プリセット: %s）"
                             id voice-line (string-join (nreverse inserted-vars) ", "))
                  (message "音色 '%s' を挿入しました（定義: L%d）" id voice-line))))))))))

(defun sxmml-voice--guess-default-backend (backends)
  "バッファの `sxmml-default-mode' から BACKENDS 中の既定候補名を推測する。"
  (let ((mode (and (boundp 'sxmml-default-mode) sxmml-default-mode)))
    (when (stringp mode)
      (let ((base (cond
                   ((string-prefix-p "pmd" mode) "pmd")
                   ((string-prefix-p "mucom88" mode) "mucom88")
                   ((string-prefix-p "fmp7" mode) "fmp7")
                   (t mode))))
        (when (assoc (intern base) backends)
          base)))))

(defun sxmml-voice--select-lfo-spec (candidate-ids catalog target-buffer)
  "CATALOG から挿入対象の `(LFO名 バックエンド名 定義文字列)' を選択して返す。"
  (let* ((all-lfos (plist-get catalog :lfos))
         (pool (if candidate-ids
                   (cl-loop for cid in candidate-ids
                            for pair = (assoc cid all-lfos)
                            when pair collect pair)
                 all-lfos)))
    (unless pool
      (user-error "挿入できる LFO がカタログに見つかりません"))
    (let* ((lfo-names (mapcar (lambda (p) (symbol-name (car p))) pool))
           (chosen-name (if (= (length lfo-names) 1)
                            (car lfo-names)
                          (completing-read "LFO: " lfo-names nil t)))
           (entry (cdr (assoc (intern chosen-name) pool)))
           (backends (plist-get entry :backends))
           (backend-names (mapcar (lambda (b) (symbol-name (car b))) backends))
           (default-be (with-current-buffer (or target-buffer (current-buffer))
                         (sxmml-voice--guess-default-backend backends)))
           (chosen-be (if (= (length backend-names) 1)
                          (car backend-names)
                        (completing-read
                         (if default-be
                             (format "Backend for %s (default %s): " chosen-name default-be)
                           (format "Backend for %s: " chosen-name))
                         backend-names nil t nil nil default-be)))
           (values (cdr (assoc (intern chosen-be) backends)))
           (form-str (sxmml-voice--format-define-lfo
                      (plist-get entry :id) (plist-get entry :type) values)))
      (list chosen-name chosen-be form-str))))

;;;###autoload
(defun sxmml-voice-insert-lfo (&optional candidate-ids catalog target-buffer)
  "カタログから LFO とバックエンドを選び、カーソル位置へ `(define-lfo ...)' を挿入する。
CANDIDATE-IDS が指定された場合はその中から選択する（1 件のみなら自動選択）。"
  (interactive)
  (let* ((cat (or catalog (sxmml-voice--load-catalog)))
         (buf (or target-buffer (current-buffer)))
         (spec (sxmml-voice--select-lfo-spec candidate-ids cat buf)))
    (pcase-let ((`(,chosen-name ,chosen-be ,form-str) spec))
      (with-current-buffer buf
        (let ((start (point)))
          (insert form-str "\n")
          (save-excursion
            (goto-char start)
            (indent-according-to-mode)))
        (message "LFO '%s' (%s) を挿入しました" chosen-name chosen-be)))))

;;;
;;; 音色ブラウザ UI (tabulated-list-mode 2 ペイン)
;;;

(defvar-local sxmml-voice--source-buffer nil
  "ブラウザ起動元の曲バッファ。")
(defvar-local sxmml-voice--saved-window-config nil
  "ブラウザ起動前のウィンドウ構成。")
(defvar-local sxmml-voice--catalog nil
  "ブラウザで読み込み済みのカタログデータ。")
(defvar-local sxmml-voice--filter-query ""
  "現在の絞り込みキーワード文字列。")
(defvar-local sxmml-voice--last-preview-id nil
  "直前にプレビュー表示した音色 ID。")

(defvar sxmml-voice-browser-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'sxmml-voice-browser-insert-default)
    (define-key map (kbd "P") #'sxmml-voice-browser-insert-presets)
    (define-key map (kbd "v") #'sxmml-voice-browser-insert-voice-only)
    (define-key map (kbd "l") #'sxmml-voice-browser-insert-lfo)
    (define-key map (kbd "/") #'sxmml-voice-browser-filter)
    (define-key map (kbd "g") #'sxmml-voice-browser-refresh)
    (define-key map (kbd "q") #'sxmml-voice-browser-quit)
    map)
  "音色ブラウザ用のキーマップ。")

(define-derived-mode sxmml-voice-browser-mode tabulated-list-mode "sxmml-voices"
  "sxmml OPN 音色・LFO カタログの閲覧・挿入モード。"
  (setq tabulated-list-format
        [("ID" 22 t)
         ("Cat" 10 t)
         ("LFO" 18 t)
         ("Tags" 18 nil)
         ("Note" 0 nil)])
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key nil)
  (tabulated-list-init-header)
  (add-hook 'post-command-hook #'sxmml-voice--post-command-preview nil t))

(defun sxmml-voice--matches-filter-p (entry terms)
  "音色 ENTRY が空白区切り検索語リスト TERMS をすべて満たすか判定する。"
  (if (null terms)
      t
    (let* ((id (symbol-name (plist-get entry :id)))
           (cat (if (plist-get entry :category) (symbol-name (plist-get entry :category)) ""))
           (tags (mapconcat #'symbol-name (plist-get entry :tags) " "))
           (note (or (plist-get entry :note) ""))
           (lfos (mapconcat #'symbol-name
                            (sxmml-voice--extract-lfo-refs (plist-get entry :presets))
                            " "))
           (haystack (downcase (string-join (list id cat tags note lfos) " "))))
      (cl-every (lambda (term) (string-match-p (regexp-quote (downcase term)) haystack))
                terms))))

(defun sxmml-voice--populate-browser ()
  "現在のカタログと絞り込み条件からブラウザ一覧を再構築する。"
  (let* ((terms (split-string (or sxmml-voice--filter-query "") "[ \t]+" t))
         (voices (plist-get sxmml-voice--catalog :voices))
         entries)
    (dolist (pair voices)
      (let ((entry (cdr pair)))
        (when (sxmml-voice--matches-filter-p entry terms)
          (let* ((id (plist-get entry :id))
                 (cat (if (plist-get entry :category) (symbol-name (plist-get entry :category)) ""))
                 (lfo-str (mapconcat #'symbol-name
                                     (sxmml-voice--extract-lfo-refs (plist-get entry :presets))
                                     ", "))
                 (tag-str (mapconcat #'symbol-name (plist-get entry :tags) ", "))
                 (note (or (plist-get entry :note) "")))
            (push (list id (vector (symbol-name id) cat lfo-str tag-str note))
                  entries)))))
    (setq tabulated-list-entries (nreverse entries))
    (tabulated-list-print t)
    (setq sxmml-voice--last-preview-id nil)
    (sxmml-voice--update-preview)))

(defun sxmml-voice--render-preview-text (entry lfos)
  "音色 ENTRY とカタログ LFO 表 LFOS から値特化プレビュー文字列を生成する。"
  (let* ((id (plist-get entry :id))
         (cat (plist-get entry :category))
         (tags (plist-get entry :tags))
         (note (plist-get entry :note))
         (presets (plist-get entry :presets))
         (refs (sxmml-voice--extract-lfo-refs presets))
         (lines nil))
    (push (concat (symbol-name id)
                  (if cat (format "  [%s]" cat) "")
                  (if tags (format "  tags: %s" (mapconcat #'symbol-name tags ", ")) ""))
          lines)
    (when (and note (not (string-empty-p note)))
      (push (format "note: %s" note) lines))
    (push "" lines)
    (push (sxmml-voice--format-define-opn-voice
           id (plist-get entry :alfb) (plist-get entry :ops))
          lines)
    (when refs
      (push "" lines)
      (push "LFO:" lines)
      (dolist (ref refs)
        (let ((lfo (cdr (assoc ref lfos))))
          (if (not lfo)
              (push (format "  %s  [not in catalog]" ref) lines)
            (let ((ltype (plist-get lfo :type))
                  (lnote (plist-get lfo :note)))
              (push (format "  %s%s%s"
                            ref
                            (if (and ltype (not (eq ltype 'default)))
                                (format " (%s)" ltype) "")
                            (if (and lnote (not (string-empty-p lnote)))
                                (format "  -- %s" lnote) ""))
                    lines)
              (dolist (be (plist-get lfo :backends))
                (push (format "    %-10s: (%s)"
                              (car be)
                              (mapconcat #'number-to-string (cdr be) " "))
                      lines)))))))
    (when presets
      (push "" lines)
      (push "Presets:" lines)
      (let* ((kw (apply #'max (mapcar (lambda (p) (length (symbol-name (car p)))) presets)))
             (fmt (format "  %%-%ds : %%s" kw)))
        (dolist (pr presets)
          (push (format fmt (symbol-name (car pr))
                        (sxmml-voice--escape-string
                         (sxmml-voice--format-preset-mml id (cdr pr))))
                lines))))
    (concat (string-join (nreverse lines) "\n") "\n")))

(defun sxmml-voice--update-preview ()
  "ブラウザの現在行に合わせて連動プレビューバッファを更新する。"
  (when (eq major-mode 'sxmml-voice-browser-mode)
    (let* ((id (tabulated-list-get-id))
           (pbuf (get-buffer-create sxmml-voice--preview-buffer-name))
           (entry (and id (cdr (assoc id (plist-get sxmml-voice--catalog :voices)))))
           (lfos (plist-get sxmml-voice--catalog :lfos)))
      (setq sxmml-voice--last-preview-id id)
      (with-current-buffer pbuf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (if entry
              (insert (sxmml-voice--render-preview-text entry lfos))
            (insert "(該当する音色がありません)\n"))
          (goto-char (point-min))
          (unless (derived-mode-p 'special-mode)
            (special-mode))))
      (display-buffer
       pbuf
       '((display-buffer-in-side-window)
         (side . bottom)
         (window-height . 18))))))

(defun sxmml-voice--post-command-preview ()
  "ブラウザ内の移動コマンド後にプレビューを更新する。"
  (when (and (eq major-mode 'sxmml-voice-browser-mode)
             (not (eq (tabulated-list-get-id) sxmml-voice--last-preview-id)))
    (sxmml-voice--update-preview)))

(defun sxmml-voice--close-browser-and-restore ()
  "ブラウザとプレビューを閉じ、起動前のウィンドウ構成へ復帰する。"
  (let ((wconf sxmml-voice--saved-window-config)
        (src sxmml-voice--source-buffer)
        (pbuf (get-buffer sxmml-voice--preview-buffer-name))
        (bbuf (current-buffer)))
    (when (buffer-live-p pbuf)
      (kill-buffer pbuf))
    (when (buffer-live-p bbuf)
      (kill-buffer bbuf))
    (when (window-configuration-p wconf)
      (set-window-configuration wconf))
    (when (buffer-live-p src)
      (set-buffer src))))

(defun sxmml-voice-browser-quit ()
  "音色ブラウザを閉じて元のウィンドウ構成へ戻る。"
  (interactive)
  (sxmml-voice--close-browser-and-restore))

(defun sxmml-voice-browser-filter (query)
  "スペース区切り AND 条件 QUERY で音色一覧を絞り込む。"
  (interactive
   (list (read-string "Filter (space-separated, empty to clear): "
                      sxmml-voice--filter-query)))
  (setq sxmml-voice--filter-query query)
  (sxmml-voice--populate-browser))

(defun sxmml-voice-browser-refresh ()
  "絞り込みを解除し、カタログファイル (.sxv) を再読み込みする。"
  (interactive)
  (setq sxmml-voice--filter-query "")
  (setq sxmml-voice--catalog (sxmml-voice--load-catalog))
  (sxmml-voice--populate-browser)
  (message "カタログを再読み込みしました (%d voices)"
           (length (plist-get sxmml-voice--catalog :voices))))

(defun sxmml-voice-browser-insert-default ()
  "選択中の音色を default プリセット（なければ先頭、なしなら音色のみ）で挿入する。"
  (interactive)
  (let* ((id (or (tabulated-list-get-id) (user-error "音色が選択されていません")))
         (src sxmml-voice--source-buffer)
         (cat sxmml-voice--catalog)
         (entry (cdr (assoc id (plist-get cat :voices))))
         (presets (plist-get entry :presets))
         (keys (cond
                ((assoc 'default presets) '(default))
                (presets (list (caar presets)))
                (t nil))))
    (unless (buffer-live-p src)
      (user-error "挿入先のバッファが閉じられています"))
    (sxmml-voice--close-browser-and-restore)
    (sxmml-voice--insert-into-buffer src id keys nil cat)))

(defun sxmml-voice-browser-insert-presets ()
  "選択中の音色から挿入するプリセットを複数選択して挿入する。"
  (interactive)
  (let* ((id (or (tabulated-list-get-id) (user-error "音色が選択されていません")))
         (src sxmml-voice--source-buffer)
         (cat sxmml-voice--catalog)
         (entry (cdr (assoc id (plist-get cat :voices))))
         (presets (plist-get entry :presets)))
    (unless (buffer-live-p src)
      (user-error "挿入先のバッファが閉じられています"))
    (unless presets
      (user-error "音色 `%s' にはプリセット定義がありません" id))
    (let* ((names (mapcar (lambda (p) (symbol-name (car p))) presets))
           (chosen (completing-read-multiple
                    (format "Presets for %s (comma-separated): " id)
                    names nil t)))
      (unless chosen
        (user-error "プリセットが選択されていません"))
      (let ((keys (mapcar #'intern chosen)))
        (sxmml-voice--close-browser-and-restore)
        (sxmml-voice--insert-into-buffer src id keys nil cat)))))

(defun sxmml-voice-browser-insert-voice-only ()
  "選択中の音色定義 `(define-opn-voice ...)' のみを元バッファのカーソル位置へ挿入する。"
  (interactive)
  (let ((id (or (tabulated-list-get-id) (user-error "音色が選択されていません")))
        (src sxmml-voice--source-buffer)
        (cat sxmml-voice--catalog))
    (unless (buffer-live-p src)
      (user-error "挿入先のバッファが閉じられています"))
    (sxmml-voice--close-browser-and-restore)
    (sxmml-voice--insert-into-buffer src id nil t cat)))

(defun sxmml-voice-browser-insert-lfo ()
  "選択中の音色が参照する LFO（＋バックエンド）を元バッファのカーソル位置へ挿入する。"
  (interactive)
  (let* ((id (or (tabulated-list-get-id) (user-error "音色が選択されていません")))
         (src sxmml-voice--source-buffer)
         (cat sxmml-voice--catalog)
         (entry (cdr (assoc id (plist-get cat :voices))))
         (refs (sxmml-voice--extract-lfo-refs (plist-get entry :presets))))
    (unless (buffer-live-p src)
      (user-error "挿入先のバッファが閉じられています"))
    (unless refs
      (user-error "音色 `%s' のプリセットに参照 LFO がありません" id))
    ;; キャンセルや未登録エラー時にブラウザを閉じないよう、選択を先に確定する
    (let ((spec (sxmml-voice--select-lfo-spec refs cat src)))
      (sxmml-voice--close-browser-and-restore)
      (pcase-let ((`(,chosen-name ,chosen-be ,form-str) spec))
        (with-current-buffer src
          (let ((start (point)))
            (insert form-str "\n")
            (save-excursion
              (goto-char start)
              (indent-according-to-mode)))
          (message "LFO '%s' (%s) を挿入しました" chosen-name chosen-be))))))

;;;###autoload
(defun sxmml-voice-browse ()
  "OPN 音色・LFO カタログの 2 ペインブラウザを開く。"
  (interactive)
  (let* ((cat (sxmml-voice--load-catalog))
         (in-browser (eq major-mode 'sxmml-voice-browser-mode))
         (src (if in-browser sxmml-voice--source-buffer (current-buffer)))
         (wconf (if in-browser sxmml-voice--saved-window-config (current-window-configuration)))
         (buf (get-buffer-create sxmml-voice--browser-buffer-name)))
    (pop-to-buffer-same-window buf)
    (sxmml-voice-browser-mode)
    (setq sxmml-voice--source-buffer src
          sxmml-voice--saved-window-config wconf
          sxmml-voice--catalog cat
          sxmml-voice--filter-query "")
    (sxmml-voice--populate-browser)))

;;;
;;; シンプルな書き戻し (sxmml-voice-export)
;;;

(defun sxmml-voice--skip-ws-and-comments ()
  "現在位置から空白と Scheme の行コメントをスキップする。"
  (forward-comment (point-max)))

(defun sxmml-voice--read-atom-at-point ()
  "現在位置のトークンを安全に読む。数値・シンボル・文字列のみをそのまま返し、
複雑なフォーム（リストやベクタ、Gauche 固有リテラル）は `(:raw . 文字列)' で返す。"
  (sxmml-voice--skip-ws-and-comments)
  (let ((start (point)))
    (cond
     ((looking-at "\"")
      (forward-sexp 1)
      (let ((raw (buffer-substring-no-properties start (point))))
        (condition-case nil
            (read raw)
          (error (cons :raw raw)))))
     ((looking-at "[([]\\|#")
      (forward-sexp 1)
      (cons :raw (buffer-substring-no-properties start (point))))
     (t
      (let ((end (progn (skip-syntax-forward "w_") (point))))
        (when (= start end)
          (forward-sexp 1)
          (setq end (point)))
        (let ((raw (buffer-substring-no-properties start end)))
          (cond
           ((string-match-p "\\`[-+]?[0-9]+\\'" raw) (string-to-number raw))
           ((string-match-p "\\`[^] \t\n\r()[\";'#]+\\'" raw) (intern raw))
           (t (cons :raw raw)))))))))

(defun sxmml-voice--read-flat-list-elements ()
  "現在位置の `(...)' 内の各要素を段階走査で読み取ったリストを返す。"
  (sxmml-voice--skip-ws-and-comments)
  (unless (eq (char-after) ?\()
    (user-error "リストの開始 `(' が必要です"))
  (let ((end (save-excursion (forward-sexp 1) (point)))
        elems)
    (down-list 1)
    (sxmml-voice--skip-ws-and-comments)
    (while (< (point) (1- end))
      (push (sxmml-voice--read-atom-at-point) elems)
      (sxmml-voice--skip-ws-and-comments))
    (goto-char end)
    (nreverse elems)))

(defun sxmml-voice--find-enclosing-define-opn-voice ()
  "カーソルを含む（または直後の）`(define-opn-voice ...)' フォームの開始位置を返す。"
  (save-excursion
    (let* ((case-fold-search nil)
           (ppss (syntax-ppss))
           (opens (reverse (nth 9 ppss)))
           found)
      ;; 内側から外側へ辿って define-opn-voice を探す
      (while (and opens (not found))
        (let ((pos (pop opens)))
          (goto-char pos)
          (when (looking-at "([ \t\n]*define-opn-voice\\_>")
            (setq found pos))))
      ;; カーソルが開き括弧直上にある場合も許可
      (unless found
        (goto-char (point))
        (sxmml-voice--skip-ws-and-comments)
        (when (looking-at "([ \t\n]*define-opn-voice\\_>")
          (setq found (point))))
      found)))

(defun sxmml-voice--parse-buffer-define-opn-voice (pos)
  "現在バッファの POS にある `(define-opn-voice ...)' を段階走査して解析する。
戻り値は `(:raw-id ... :alfb ... :ops ... :warnings ...)'。"
  (save-excursion
    (goto-char pos)
    (let ((form-end (save-excursion (forward-sexp 1) (point)))
          warnings)
      (down-list 1)
      ;; head: define-opn-voice
      (sxmml-voice--read-atom-at-point)
      ;; id
      (let ((raw-id (sxmml-voice--read-atom-at-point))
            (alfb-raw nil)
            (ops-raw nil))
        (when (and (consp raw-id) (eq (car raw-id) :raw))
          (user-error "define-opn-voice の ID を読み取れません: %s" (cdr raw-id)))
        (sxmml-voice--skip-ws-and-comments)
        (setq alfb-raw (sxmml-voice--read-flat-list-elements))
        (unless (= (length alfb-raw) 2)
          (user-error "define-opn-voice の (al fb) は 2 要素である必要があります (実際: %d)"
                      (length alfb-raw)))
        (dotimes (idx 4)
          (sxmml-voice--skip-ws-and-comments)
          (when (>= (point) (1- form-end))
            (user-error "define-opn-voice に 4 つのオペレータが必要です"))
          (let ((op (sxmml-voice--read-flat-list-elements)))
            (unless (<= 9 (length op) 12)
              (user-error "define-opn-voice の op%d は 9〜12 要素である必要があります (実際: %d)"
                          (1+ idx) (length op)))
            (push op ops-raw)))
        (setq ops-raw (nreverse ops-raw))
        (let* ((has-expr (or (cl-some (lambda (x) (not (integerp x))) alfb-raw)
                             (cl-some (lambda (op)
                                        (cl-some (lambda (x) (not (integerp x))) op))
                                      ops-raw)))
               (alfb (if has-expr
                         (mapcar (lambda (x)
                                   (if (and (consp x) (eq (car x) :raw)) (cdr x) x))
                                 alfb-raw)
                       (sxmml-voice--check-alfb alfb-raw "define-opn-voice")))
               (ops (if has-expr
                        (mapcar (lambda (op)
                                  (mapcar (lambda (x)
                                            (if (and (consp x) (eq (car x) :raw)) (cdr x) x))
                                          op))
                                ops-raw)
                      (sxmml-voice--align-operators
                       (cl-loop for op in ops-raw
                                for idx from 1
                                collect (sxmml-voice--normalize-operator
                                         op (format "op%d" idx)))))))
          (when has-expr
            (push "Scheme 式を含むため自動正規化をスキップしました。整数値へ編集してください。" warnings))
          (list :raw-id raw-id
                :alfb alfb
                :ops ops
                :warnings (nreverse warnings)))))))

(defun sxmml-voice--preset-format-affixes ()
  "`sxmml-voice-preset-name-format' から `(接頭辞 . 接尾辞)' を返す。未設定時は nil。"
  (when (and (stringp sxmml-voice-preset-name-format)
             (string-match "%s" sxmml-voice-preset-name-format))
    (cons (substring sxmml-voice-preset-name-format 0 (match-beginning 0))
          (substring sxmml-voice-preset-name-format (match-end 0)))))

(defun sxmml-voice--match-and-strip-voice-token (mml raw-id)
  "MML 文字列から RAW-ID に対応する音色指定トークンを探し、除去した文字列を返す。
見つからなければ nil を返す。数値 ID の場合 `@8' が `@86' に誤一致しないよう境界を検査する。"
  (let* ((case-fold-search nil)
         (id-str (if (integerp raw-id) (number-to-string raw-id) (symbol-name raw-id)))
         (numeric-p (string-match-p "\\`[0-9]+\\'" id-str))
         (braced-re (concat "@[ \t\n]*{[ \t\n]*" (regexp-quote id-str) "[ \t\n]*}"))
         (bare-re (and numeric-p
                       (concat "@[ \t\n]*0*" (regexp-quote (number-to-string (string-to-number id-str)))
                               "\\(?:\\([^0-9]\\)\\|\\'\\)"))))
    (cond
     ((string-match braced-re mml)
      (string-trim
       (replace-regexp-in-string
        "[ \t]+" " "
        (concat (substring mml 0 (match-beginning 0))
                " "
                (substring mml (match-end 0))))))
     ((and bare-re (string-match bare-re mml))
      (let ((mstart (match-beginning 0))
            (cut-end (or (match-beginning 1) (match-end 0))))
        (string-trim
         (replace-regexp-in-string
          "[ \t]+" " "
          (concat (substring mml 0 mstart)
                  " "
                  (substring mml cut-end))))))
     (t nil))))

(defun sxmml-voice--derive-preset-key (var-name id-str affixes)
  "変数名 VAR-NAME から接頭辞・接尾辞 AFFIXES と ID-STR を基にプリセットキーシンボルを推定する。"
  (let* ((prefix (car affixes))
         (suffix (cdr affixes))
         (stem (substring var-name (length prefix) (- (length var-name) (length suffix))))
         (raw-key (cond
                   ((string= stem id-str) "default")
                   ((string-prefix-p (concat id-str "-") stem)
                    (substring stem (1+ (length id-str))))
                   ((string-prefix-p (concat id-str "_") stem)
                    (substring stem (1+ (length id-str))))
                   (t stem)))
         (norm (string-trim
                (downcase (replace-regexp-in-string "[^a-zA-Z0-9-]+" "-" raw-key))
                "-" "-"))
         (sym (and (not (string-empty-p norm)) (intern norm))))
    (if (and sym (sxmml-voice--valid-id-p sym))
        sym
      'default)))

(defun sxmml-voice--collect-preset-candidates (raw-id)
  "現在バッファから `sxmml-voice-preset-name-format' 規則と RAW-ID に一致するプリセット候補を収集する。
Gauche 固有構文での失敗を避けるため、フォーム丸ごとの `read' は行わず段階走査する。"
  (let ((affixes (sxmml-voice--preset-format-affixes)))
    (when affixes
      (let* ((case-fold-search nil)
             (prefix (car affixes))
             (suffix (cdr affixes))
             (id-str (if (integerp raw-id) (number-to-string raw-id) (symbol-name raw-id)))
             candidates)
        (save-excursion
          (goto-char (point-min))
          (while (re-search-forward "([ \t\n]*define\\_>" nil t)
            (let ((form-start (match-beginning 0)))
              (unless (let ((ppss (save-excursion (syntax-ppss form-start))))
                        (or (nth 3 ppss) (nth 4 ppss)))
                (save-excursion
                  (condition-case nil
                      (let ((form-end (progn (goto-char form-start) (forward-sexp 1) (point))))
                        (goto-char form-start)
                        (down-list 1)
                        ;; define
                        (sxmml-voice--read-atom-at-point)
                        ;; 変数名（関数定義の (define (f x) ...) は除外）
                        (sxmml-voice--skip-ws-and-comments)
                        (unless (looking-at "[([]")
                          (let ((var-sym (sxmml-voice--read-atom-at-point)))
                            (when (symbolp var-sym)
                              (let ((var-name (symbol-name var-sym)))
                                (when (and (string-prefix-p prefix var-name)
                                           (string-suffix-p suffix var-name)
                                           (> (length var-name) (+ (length prefix) (length suffix))))
                                  (sxmml-voice--skip-ws-and-comments)
                                  ;; 第 3 要素が文字列リテラルであり、後続要素がないときのみ取得
                                  (when (eq (char-after) ?\")
                                    (let ((val-str (sxmml-voice--read-atom-at-point)))
                                      (sxmml-voice--skip-ws-and-comments)
                                      (when (and (stringp val-str) (= (point) (1- form-end)))
                                        (let ((stripped (sxmml-voice--match-and-strip-voice-token
                                                         val-str raw-id)))
                                          (when stripped
                                            (let ((key (sxmml-voice--derive-preset-key
                                                        var-name id-str affixes)))
                                              (unless (assoc key candidates)
                                                (push (cons key (replace-regexp-in-string "[ \t]+" " " stripped))
                                                      candidates))))))))))))))
                    (error nil)))))))
        (nreverse candidates)))))

(defun sxmml-voice--resolve-export-file (&optional choose)
  "書き戻し先の .sxv ファイルパスを返す。CHOOSE が非 nil ならユーザーに選択させる。"
  (let ((default-target (or sxmml-voice-library-export-file
                            (car (last sxmml-voice-library-files)))))
    (cond
     ((and choose sxmml-voice-library-files)
      (expand-file-name
       (completing-read "Export to .sxv file: "
                        (mapcar #'expand-file-name sxmml-voice-library-files)
                        nil nil nil nil
                        (and default-target (expand-file-name default-target)))))
     (choose
      (expand-file-name (read-file-name "Export to .sxv file: ")))
     (default-target
      (expand-file-name default-target))
     (t
      (user-error "`sxmml-voice-library-export-file' または `sxmml-voice-library-files' を設定してください")))))

(defvar-local sxmml-voice--export-target-file nil
  "確認バッファの保存先 .sxv ファイルパス。")
(defvar-local sxmml-voice--export-saved-wconf nil
  "書き戻し確認バッファ起動前のウィンドウ構成。")

(defvar sxmml-voice-export-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'sxmml-voice-export-commit)
    (define-key map (kbd "C-c C-k") #'sxmml-voice-export-cancel)
    map)
  "書き戻し確認バッファ用マイナーモードのキーマップ。")

(define-minor-mode sxmml-voice-export-mode
  "音色カタログ書き戻しの確認・保存を行うマイナーモード。"
  :lighter " sxmml-export"
  :keymap sxmml-voice-export-mode-map)

(defun sxmml-voice--find-top-level-opn-voice-region (id)
  "現在バッファからトップレベル `(opn-voice ID ...)' の `(開始 . 終了)' 位置を返す。"
  (save-excursion
    (with-syntax-table scheme-mode-syntax-table
      (let ((case-fold-search nil)
            found)
        (goto-char (point-min))
        (while (and (not found) (not (eobp)))
          (skip-chars-forward " \t\n\r\f")
          (while (looking-at ";")
            (forward-line 1)
            (skip-chars-forward " \t\n\r\f"))
          (unless (eobp)
            (let* ((start (point))
                   (line (line-number-at-pos start))
                   (end (condition-case err
                            (save-excursion (forward-sexp 1) (point))
                          (scan-error
                           (user-error "%s:%d: 保存先 .sxv の括弧が対応していません: %s"
                                       (or buffer-file-name (buffer-name))
                                       line (error-message-string err))))))
              (when (looking-at
                     (concat "([ \t\n]*opn-voice[ \t\n]+"
                             (regexp-quote (symbol-name id))
                             "\\_>"))
                (setq found (cons start end)))
              (goto-char end))))
        found))))

(defun sxmml-voice--check-shadowing-files (target-file id)
  "TARGET-FILE より後ろに読まれるライブラリファイル群に同名 ID があれば、そのファイル名リストを返す。"
  (let* ((norm-target (expand-file-name target-file))
         (paths (mapcar #'expand-file-name sxmml-voice-library-files))
         (after (cdr (member norm-target paths)))
         shadowing)
    (dolist (f after)
      (when (file-readable-p f)
        (condition-case nil
            (let ((loaded (sxmml-voice--load-file f)))
              (when (assoc id (plist-get loaded :voices))
                (push f shadowing)))
          (error nil))))
    (nreverse shadowing)))

(defun sxmml-voice-export-cancel ()
  "音色の書き戻しをキャンセルし、確認バッファを閉じて元の画面へ戻る。"
  (interactive)
  (let ((wconf sxmml-voice--export-saved-wconf)
        (buf (current-buffer)))
    (when (buffer-live-p buf)
      (kill-buffer buf))
    (when (window-configuration-p wconf)
      (set-window-configuration wconf))
    (message "音色の書き戻しをキャンセルしました")))

(defun sxmml-voice-export-commit ()
  "確認バッファの `(opn-voice ...)' を検証し、保存先 .sxv へ整形して書き込む。"
  (interactive)
  (unless sxmml-voice--export-target-file
    (user-error "保存先 .sxv ファイルが設定されていません"))
  (sxmml-voice--check-forbidden-tokens (buffer-name))
  (let (forms)
    (save-excursion
      (goto-char (point-min))
      (let ((done nil))
        (while (not done)
          (skip-chars-forward " \t\n\r\f")
          (while (looking-at ";")
            (forward-line 1)
            (skip-chars-forward " \t\n\r\f"))
          (if (eobp)
              (setq done t)
            (let ((line (line-number-at-pos (point))))
              (condition-case err
                  (push (cons line (read (current-buffer))) forms)
                (error
                 (user-error "確認バッファ %d 行目の構文エラー: %s"
                             line (error-message-string err)))))))))
    (setq forms (nreverse forms))
    (unless (= (length forms) 1)
      (user-error "確認バッファには (opn-voice ...) フォームを 1 つだけ記述してください (現在: %d 件)"
                  (length forms)))
    (let* ((line (caar forms))
           (form (cdar forms)))
      (unless (and (consp form) (proper-list-p form) (eq (car form) 'opn-voice))
        (user-error "トップレベルフォームは (opn-voice ...) である必要があります"))
      (let* ((entry (sxmml-voice--parse-opn-voice form (buffer-name) line t))
             (id (plist-get entry :id))
             (target sxmml-voice--export-target-file)
             (formatted (sxmml-voice--format-sxv-entry entry))
             (shadowing (sxmml-voice--check-shadowing-files target id))
             (already-open (find-buffer-visiting target)))
        (when (and (or (not shadowing)
                       (y-or-n-p
                        (format "'%s' は後続ファイル (%s) で上書きされます。このまま保存しますか? "
                                id (string-join (mapcar #'file-name-nondirectory shadowing) ", "))))
                   (or (not (and already-open (buffer-modified-p already-open)))
                       (y-or-n-p
                        (format "%s は未保存の変更があります。そのまま書き戻して保存しますか? "
                                (file-name-nondirectory target)))))
          (let ((tbuf (or already-open
                          (let ((coding-system-for-read 'utf-8))
                            (find-file-noselect target))))
                (saved nil))
            (unwind-protect
                (with-current-buffer tbuf
                  (save-restriction
                    (widen)
                    (let ((region (sxmml-voice--find-top-level-opn-voice-region id)))
                      (unless (and region
                                   (not (y-or-n-p
                                         (format "%s の既存音色 '%s' を上書きしますか? "
                                                 (file-name-nondirectory target) id))))
                        (atomic-change-group
                          (if region
                              (progn
                                (delete-region (car region) (cdr region))
                                (goto-char (car region))
                                (insert formatted))
                            (goto-char (point-max))
                            (skip-chars-backward " \t\n")
                            (delete-region (point) (point-max))
                            (unless (bobp)
                              (insert "\n\n"))
                            (insert formatted "\n"))
                          (let ((coding-system-for-write 'utf-8-unix))
                            (set-buffer-file-coding-system 'utf-8-unix t t)
                            (save-buffer))
                          (setq saved t))))))
              (when (and (not already-open) (buffer-live-p tbuf))
                (with-current-buffer tbuf
                  (set-buffer-modified-p nil))
                (kill-buffer tbuf)))
            (when saved
              (let ((wconf sxmml-voice--export-saved-wconf)
                    (cbuf (current-buffer)))
                (when (buffer-live-p cbuf)
                  (kill-buffer cbuf))
                (when (window-configuration-p wconf)
                  (set-window-configuration wconf)))
              (message "音色 '%s' を %s へ保存しました" id target)
              t)))))))

;;;###autoload
(defun sxmml-voice-export (&optional choose-file)
  "カーソル位置の `(define-opn-voice ...)' を確認バッファ経由で .sxv へ書き戻す。
前置引数 CHOOSE-FILE を付けると保存先ファイルを選択する。"
  (interactive "P")
  (let ((pos (sxmml-voice--find-enclosing-define-opn-voice)))
    (unless pos
      (user-error "カーソル位置に (define-opn-voice ...) が見つかりません"))
    (let* ((target (sxmml-voice--resolve-export-file choose-file))
           (parsed (sxmml-voice--parse-buffer-define-opn-voice pos))
           (raw-id (plist-get parsed :raw-id))
           (presets (sxmml-voice--collect-preset-candidates raw-id))
           (warnings (copy-sequence (plist-get parsed :warnings)))
           (suggested-id (if (sxmml-voice--valid-id-p raw-id)
                             raw-id
                           (progn
                             (setq warnings
                                   (append
                                    warnings
                                    (list (format "元の ID (%s) を仮名にしました。英小文字始まりの ID (^[a-z][a-z0-9-]*$) へ変更してください。"
                                                  raw-id))))
                             (intern (format "voice-%s"
                                             (downcase
                                              (replace-regexp-in-string
                                               "[^a-zA-Z0-9-]+" "-"
                                               (format "%s" raw-id))))))))
           (entry (list :id suggested-id
                        :category nil
                        :tags nil
                        :note ""
                        :presets presets
                        :alfb (plist-get parsed :alfb)
                        :ops (plist-get parsed :ops)))
           (wconf (current-window-configuration))
           (cbuf (get-buffer-create sxmml-voice--export-buffer-name)))
      (pop-to-buffer cbuf)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (sxmml-mode)
        (sxmml-voice-export-mode 1)
        (setq sxmml-voice--export-target-file target
              sxmml-voice--export-saved-wconf wconf)
        (insert (format ";; Export target: %s\n" target))
        (insert ";; Press C-c C-c to save, C-c C-k to cancel.\n")
        (dolist (w warnings)
          (insert (format ";; Note: %s\n" w)))
        (insert "\n")
        (insert (sxmml-voice--format-sxv-entry entry t))
        (insert "\n")
        (goto-char (point-min))
        (search-forward "(opn-voice " nil t)))))

(provide 'sxmml-voice)
