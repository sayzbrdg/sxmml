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

(require 'scheme)
(require 'subr-x)

(defconst sxmml-font-lock-keywords
  (eval-when-compile
    (list
     (list "(\\(sxmml-\\(resolution\\|mode\\)\\)" 1 font-lock-keyword-face)
     (list (concat "(\\(define-\\(lfo\\|envelope\\|metadata\\|opn-voice\\)\\)"
                   "[ \t\n]*"
                   "\\(\\sw+\\)")
           '(1 font-lock-keyword-face)
           '(3 font-lock-variable-name-face))
     (list (concat "(\\(mml\\(-delay\\|-echo\\|-repeat\\)?\\)"
                   "[ \t\n]*"
                   "\\((\\(\\(\\sw+[ \t]*\\)+\\)\\))")
           '(1 font-lock-builtin-face)
           '(4 font-lock-type-face))
     (list (concat "(\\(mml\\(-delay\\|-echo\\|-repeat\\)?\\)"
                   "[ \t\n]*"
                   "\\(\\sw+\\)")
           '(1 font-lock-builtin-face)
           '(3 font-lock-type-face))
     (list (concat "(\\(rhythm\\)"
                   "[ \t\n]*"
                   "\\(\\sw+\\)")
           '(1 font-lock-builtin-face)
           '(2 font-lock-type-face))))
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
(defcustom sxmml-normalize-filename-function #'convert-standard-filename
  "プレイヤーに渡すファイル名の変換関数。" :type 'function)

(defvar-local sxmml--last-output nil
  "最後に成功したコンパイルの (モード名 . 出力パス)。")

(define-derived-mode sxmml-mode scheme-mode "sxmml"
  "Scheme で記述する sxmml 楽曲の編集モード。"
  (font-lock-add-keywords nil sxmml-font-lock-keywords))
(add-to-list 'auto-mode-alist '("\\.sxl\\w*\\'" . sxmml-mode))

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

(defun sxmml-play-file ()
  "このバッファで最後に成功したコンパイルの結果を再生する。"
  (interactive)
  (unless sxmml--last-output (user-error "再生できるコンパイル結果がありません"))
  (let* ((settings (sxmml--settings (car sxmml--last-output)))
         (player (plist-get settings :player))
         (output (cdr sxmml--last-output))
         (extension (plist-get settings :play-extension))
         (file (if extension (concat (file-name-sans-extension output) extension) output)))
    (unless player (user-error "%s のプレイヤーが未設定です" (car sxmml--last-output)))
    (apply #'call-process (car player) nil 0 nil
           (append (cdr player) (list (funcall sxmml-normalize-filename-function file))))))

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
         (source (funcall sxmml-compile-filename-function (expand-file-name buffer-file-name)))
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
          (progn
            (setq sxmml--last-output (sxmml--read-result log source))
            (run-hooks 'sxmml-after-compile-hook)
            (when sxmml--last-output
              (let ((settings (sxmml--settings (car sxmml--last-output))))
                (when (and (plist-get settings :player) (sxmml--autoplay-p settings))
                  (sxmml-play-file))))
            t)
        (message "sxlc によるコンパイルに失敗しました (%s)" status)
        nil))))

(define-key sxmml-mode-map (kbd "C-c C-c") #'sxmml-save-and-compile-buffer)
(define-key sxmml-mode-map (kbd "C-c C-m") #'sxmml-select-backend)
(define-key sxmml-mode-map (kbd "C-c C-o") #'sxmml-select-optimization)
(define-key sxmml-mode-map (kbd "C-c C-t") #'sxmml-select-type)
(define-key sxmml-mode-map (kbd "C-c C-p") #'sxmml-play-file)
(define-key sxmml-mode-map (kbd "C-c C-a") #'sxmml-toggle-play-after-compile)
(provide 'sxmml-mode)
