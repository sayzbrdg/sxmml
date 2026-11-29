;;; -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'sxmml-mode)

;; 外部コマンドとの境界で引数を記録し、sxlc と同じ形式の結果を返す。
(defvar sxmml-test-calls)
(defvar sxmml-test-answers)
(defvar sxmml-test-status)
(defvar sxmml-test-mode)
(defvar sxmml-test-output)

(defun sxmml-test-process (program _input destination _display &rest arguments)
  (push (cons program arguments) sxmml-test-calls)
  (when (bufferp destination)
    (with-current-buffer destination
      (insert (format "Translate: %s => %s\nProcessing Mode: %s\nOptimize level: 1\n\nProcessing Mode: 外部処理\n"
                      (car (last arguments)) sxmml-test-output sxmml-test-mode))))
  sxmml-test-status)

(defmacro sxmml-test-with-song (&rest body)
  (declare (indent 0))
  `(with-temp-buffer
     (sxmml-mode)
     (setq buffer-file-name "/tmp/曲.sxl")
     (let ((sxmml-test-calls nil) (sxmml-test-status 0)
           (sxmml-test-mode "fmp7") (sxmml-test-output "/tmp/out/曲 alt.mwi")
           (sxmml-play-after-compile nil)
           (completing-read-function
            (lambda (_prompt collection &optional predicate require-match &rest _)
              (unless sxmml-test-answers
                (error "モックの応答が不足しています"))
              (let ((answer (pop sxmml-test-answers)))
                (when (and require-match
                           (not (test-completion answer collection predicate)))
                  (error "選択肢にない応答です: %S (候補: %S)" answer collection))
                answer)))
           (sxmml-compile-program-options nil)
           (sxmml-mode-settings '(("fmp7" :player ("play-f" "-q") :play-extension ".bin")
                                  ("pmd-binary" :player ("play-p")))))
       (cl-letf (((symbol-function 'call-process) #'sxmml-test-process)
                 ((symbol-function 'display-buffer) #'ignore))
         ,@body))))

(defun sxmml-test-args ()
  (butlast (cdr (car sxmml-test-calls))))

(ert-deftest sxmml-mode-buffer-selections ()
  (sxmml-test-with-song
    (sxmml-select-backend "fmp7")
    (sxmml-select-optimization 2)
    (sxmml-select-backend "pmd-binary")
    (sxmml-save-and-compile-buffer)
    (should (equal (sxmml-test-args) '("-m" "pmd-binary" "-O" "2")))
    (with-temp-buffer
      (sxmml-mode)
      (setq buffer-file-name "/tmp/別の曲.sxl")
      (sxmml-save-and-compile-buffer)
      (should-not (sxmml-test-args)))))

(ert-deftest sxmml-mode-unspecified-and-zero ()
  (sxmml-test-with-song
    (setq sxmml-compile-program-options '("-D" "variant" "-O" "-O" "1" "--mode=pmd" "--"))
    (sxmml-save-and-compile-buffer)
    (should (equal (sxmml-test-args) sxmml-compile-program-options))
    (setq sxmml-mode-settings '(("pmd-source" :compile-options ("-c" "pmd-compile"))))
    (sxmml-select-backend "pmd")
    (sxmml-select-optimization 0)
    (sxmml-save-and-compile-buffer)
    (should (equal (sxmml-test-args) '("-D" "variant" "-O" "-c" "pmd-compile" "-m" "pmd" "-O" "0" "--")))))

(ert-deftest sxmml-mode-once ()
  (sxmml-test-with-song
    (sxmml-select-backend "fmp7")
    (sxmml-select-optimization 1)
    (dolist (item '((("backend" "pmd-binary") "pmd-binary" "1")
                    (("optimization-level" "9") "fmp7" "9")
                    (("both" "pmd-binary" "0") "pmd-binary" "0")))
      (let ((sxmml-test-answers (copy-sequence (car item)))
            (current-prefix-arg '(4)))
        (call-interactively #'sxmml-save-and-compile-buffer)
        (should-not sxmml-test-answers))
      (should (equal (sxmml-test-args) (list "-m" (nth 1 item) "-O" (nth 2 item))))
      (sxmml-save-and-compile-buffer)
      (should (equal (sxmml-test-args) '("-m" "fmp7" "-O" "1"))))))

(ert-deftest sxmml-mode-play-actual-output ()
  (sxmml-test-with-song
    (setq sxmml-play-after-compile t)
    (sxmml-save-and-compile-buffer)
    (should (equal (car sxmml-test-calls) '("play-f" "-q" "/tmp/out/曲 alt.bin")))
    (sxmml-select-backend "pmd-binary")
    (sxmml-play-file)
    (should (equal (car sxmml-test-calls) '("play-f" "-q" "/tmp/out/曲 alt.bin")))
    (setq sxmml-test-mode "pmd-binary" sxmml-test-output "/tmp/別名.M")
    (sxmml-save-and-compile-buffer)
    (should (equal (car sxmml-test-calls) '("play-p" "/tmp/別名.M")))))

(ert-deftest sxmml-mode-postprocess-failure ()
  (sxmml-test-with-song
    (sxmml-save-and-compile-buffer)
    (setq sxmml-play-after-compile t sxmml-test-status 3
          sxmml-test-output "/tmp/失敗.mwi" sxmml-test-calls nil)
    (sxmml-save-and-compile-buffer)
    (should (equal (mapcar #'car sxmml-test-calls) '("sxlc")))
    (sxmml-play-file)
    (should (equal (car sxmml-test-calls) '("play-f" "-q" "/tmp/out/曲 alt.bin")))))

(ert-deftest sxmml-mode-autoplay-without-player ()
  (sxmml-test-with-song
    (let* ((completed nil)
           (sxmml-after-compile-hook (list (lambda () (setq completed t)))))
      (setq sxmml-play-after-compile t sxmml-mode-settings nil)
      (should (sxmml-save-and-compile-buffer))
      (should completed)
      (should (equal (mapcar #'car sxmml-test-calls) '("sxlc")))
      (should-error (sxmml-play-file) :type 'user-error))))

(ert-deftest sxmml-mode-autoplay-actual-mode-policy ()
  (sxmml-test-with-song
    (setq sxmml-mode-settings '(("fmp7" :player ("play-f") :play-after-compile nil)
                                ("pmd-binary" :player ("play-p") :play-after-compile t)))
    (setq sxmml-play-after-compile t)
    (sxmml-save-and-compile-buffer)
    (should (equal (mapcar #'car sxmml-test-calls) '("sxlc")))
    (sxmml-play-file)
    (should (equal (caar sxmml-test-calls) "play-f"))
    (sxmml-select-backend "fmp7")
    (setq sxmml-play-after-compile nil sxmml-test-mode "pmd-binary")
    (let ((sxmml-test-answers '("backend" "pmd-binary")))
      (sxmml-save-and-compile-buffer t)
      (should-not sxmml-test-answers))
    (should (equal (caar sxmml-test-calls) "play-p"))
    (should (equal (butlast (cadr sxmml-test-calls)) '("sxlc" "-m" "pmd-binary")))))

(ert-deftest sxmml-mode-autoplay-toggle-and-inherit ()
  (sxmml-test-with-song
    (setq sxmml-test-mode "pmd-source"
          sxmml-mode-settings '(("pmd-source" :player ("play-p") :play-after-compile t)))
    (sxmml-select-backend "pmd")
    (let ((cmd (key-binding (kbd "C-c C-a"))))
      (call-interactively cmd)
      (should (local-variable-p 'sxmml-play-after-compile))
      (sxmml-save-and-compile-buffer)
      (should (equal (caar sxmml-test-calls) "sxlc"))
      (with-temp-buffer (should-not (local-variable-p 'sxmml-play-after-compile)))
      (let ((current-prefix-arg '(4))) (call-interactively cmd))
      (should-not (local-variable-p 'sxmml-play-after-compile))
      (sxmml-save-and-compile-buffer)
      (should (equal (caar sxmml-test-calls) "play-p")))))

(ert-deftest sxmml-mode-paths-for-compiler-and-player ()
  (sxmml-test-with-song
    (sxmml-save-and-compile-buffer)
    (should (equal (car (last (car sxmml-test-calls))) buffer-file-name))
    (let ((sxmml-compile-filename-function
           (lambda (path) (should (equal path buffer-file-name)) "/mnt/c/music/曲.sxl"))
          (sxmml-normalize-filename-function
           (lambda (path) (should (equal path "/mnt/c/out/別名.bin")) "c:/out/別名.bin")))
      (setq sxmml-test-output "/mnt/c/out/別名.mwi" sxmml-play-after-compile t)
      (sxmml-save-and-compile-buffer)
      (should (equal (car (last (cadr sxmml-test-calls))) "/mnt/c/music/曲.sxl"))
      (should (equal (car sxmml-test-calls) '("play-f" "-q" "c:/out/別名.bin"))))))

(ert-deftest sxmml-mode-type-selection ()
  (let ((sxmml-type-option-name "type")
        (sxmml-type-settings '(("dev" :mode "pmd-binary"))))
    (sxmml-test-with-song
      (should (eq (key-binding (kbd "C-c C-t")) #'sxmml-select-type))
      (let ((sxmml-test-answers '("dev")))
        (call-interactively #'sxmml-select-type))
      (sxmml-save-and-compile-buffer)
      (should (equal (sxmml-test-args) '("-m" "pmd-binary" "-D" "type" "dev")))
      ;; 別バッファには波及しない
      (with-temp-buffer
        (sxmml-mode)
        (setq buffer-file-name "/tmp/別の曲.sxl")
        (sxmml-save-and-compile-buffer)
        (should-not (sxmml-test-args)))
      ;; 設定表にない値の自由入力では -D のみ渡す
      (let ((sxmml-test-answers '("custom")))
        (call-interactively #'sxmml-select-type))
      (sxmml-save-and-compile-buffer)
      (should (equal (sxmml-test-args) '("-D" "type" "custom")))
      ;; none で解除すると -D を付けない
      (let ((sxmml-test-answers '("none")))
        (call-interactively #'sxmml-select-type))
      (sxmml-save-and-compile-buffer)
      (should-not (sxmml-test-args)))))

(ert-deftest sxmml-mode-type-settings-and-precedence ()
  (let ((sxmml-type-option-name "type")
        (sxmml-type-settings
         `(("prod" :mode "pmd" :optimization 0
                   :output-filename-function
                   ,(lambda (path) (concat (file-name-sans-extension path) "b.mml")))
           ("partial" :mode "pmd-binary"
                      :output-filename-function ,(lambda (_path) nil)))))
    (sxmml-test-with-song
      (setq sxmml-mode-settings
            '(("fmp7" :compile-options ("-O" "3"))
              ("pmd-source" :compile-options ("-O" "3" "-c" "pmd-compile"))
              ("pmd-binary" :compile-options ("-O" "4"))))
      ;; バッファ選択があってもタイプ設定が優先し、最終モードの :compile-options も使う
      (sxmml-select-backend "fmp7")
      (sxmml-select-optimization 1)
      (sxmml-select-type "prod")
      (sxmml-save-and-compile-buffer)
      (should (equal (sxmml-test-args)
                     '("-c" "pmd-compile" "-m" "pmd" "-O" "0" "-o" "/tmp/曲b.mml" "-D" "type" "prod")))
      ;; タイプ設定で省略した最適化はバッファ選択へフォールバックし、nil 返却時は -o を付けない
      (sxmml-select-type "partial")
      (sxmml-save-and-compile-buffer)
      (should (equal (sxmml-test-args) '("-m" "pmd-binary" "-O" "1" "-D" "type" "partial")))
      ;; C-u C-c C-c の一時変更はタイプ設定より優先し、1 回限りで戻る
      (sxmml-select-type "prod")
      (let ((sxmml-test-answers '("optimization-level" "9"))
            (current-prefix-arg '(4)))
        (call-interactively #'sxmml-save-and-compile-buffer))
      (should (equal (sxmml-test-args)
                     '("-c" "pmd-compile" "-m" "pmd" "-O" "9" "-o" "/tmp/曲b.mml" "-D" "type" "prod")))
      (let ((sxmml-test-answers '("backend" "fmp7"))
            (current-prefix-arg '(4)))
        (call-interactively #'sxmml-save-and-compile-buffer))
      (should (equal (sxmml-test-args)
                     '("-m" "fmp7" "-O" "0" "-o" "/tmp/曲b.mml" "-D" "type" "prod")))
      (let ((sxmml-test-answers '("both" "pmd-binary" "2"))
            (current-prefix-arg '(4)))
        (call-interactively #'sxmml-save-and-compile-buffer))
      (should (equal (sxmml-test-args)
                     '("-m" "pmd-binary" "-O" "2" "-o" "/tmp/曲b.mml" "-D" "type" "prod")))
      (sxmml-save-and-compile-buffer)
      (should (equal (sxmml-test-args)
                     '("-c" "pmd-compile" "-m" "pmd" "-O" "0" "-o" "/tmp/曲b.mml" "-D" "type" "prod"))))))

(ert-deftest sxmml-mode-type-once ()
  (let ((sxmml-type-option-name "type")
        (sxmml-type-settings
         `(("dev" :mode "pmd-binary" :optimization 1)
           ("prod" :mode "pmd-source" :optimization 4
                   :output-filename-function
                   ,(lambda (path) (concat (file-name-sans-extension path) "-prod.mml"))))))
    (sxmml-test-with-song
      (sxmml-select-type "dev")
      (let ((sxmml-test-answers '("type" "prod"))
            (current-prefix-arg '(4)))
        (call-interactively #'sxmml-save-and-compile-buffer))
      (should (equal (sxmml-test-args)
                     '("-m" "pmd-source" "-O" "4" "-o" "/tmp/曲-prod.mml" "-D" "type" "prod")))
      ;; none を一時選択するとタイプなしとして通常設定を使う
      (sxmml-select-backend "fmp7")
      (let ((sxmml-test-answers '("type" "none"))
            (current-prefix-arg '(4)))
        (call-interactively #'sxmml-save-and-compile-buffer))
      (should (equal (sxmml-test-args) '("-m" "fmp7")))
      ;; 元のバッファ選択へ戻る
      (sxmml-save-and-compile-buffer)
      (should (equal (sxmml-test-args) '("-m" "pmd-binary" "-O" "1" "-D" "type" "dev"))))))

(ert-deftest sxmml-mode-type-define-and-output-replace ()
  (let ((sxmml-type-option-name "type")
        (sxmml-type-settings
         `(("new" :output-filename-function ,(lambda (_path) "/tmp/new.m"))
           ("keep-o" :output-filename-function ,(lambda (_path) nil)))))
    (sxmml-test-with-song
      (setq sxmml-compile-program-options
            '("-D" "variant" "-O" "-D" "type" "old1" "-Dtype" "old2"
              "--define" "type" "old3" "--define=type" "old4"
              "-o" "/tmp/old1.m" "--output=/tmp/old2.m" "--"))
      (sxmml-select-type "new")
      (sxmml-save-and-compile-buffer)
      (should (equal (sxmml-test-args)
                     '("-D" "variant" "-O" "-o" "/tmp/new.m" "-D" "type" "new" "--")))
      ;; nil を返すときは既存 -o を残す
      (sxmml-select-type "keep-o")
      (sxmml-save-and-compile-buffer)
      (should (equal (sxmml-test-args)
                     '("-D" "variant" "-O" "-o" "/tmp/old1.m" "--output=/tmp/old2.m"
                       "-D" "type" "keep-o" "--")))
      ;; 変数名を変えたときはその変数名だけを置換する
      (setq sxmml-type-option-name "target"
            sxmml-compile-program-options '("-D" "type" "keep" "-D" "target" "old"))
      (sxmml-select-type "new")
      (sxmml-save-and-compile-buffer)
      (should (equal (sxmml-test-args)
                     '("-D" "type" "keep" "-o" "/tmp/new.m" "-D" "target" "new"))))))

(ert-deftest sxmml-mode-type-autoplay-and-wsl-paths ()
  (let ((sxmml-type-option-name "type")
        (sxmml-type-settings
         `(("prod" :mode "pmd"
                   :output-filename-function
                   ,(lambda (path)
                      (should (equal path "/mnt/c/music/曲.sxl"))
                      (concat (file-name-sans-extension path) "b.mml")))))
        (sxmml-compile-filename-function (lambda (_path) "/mnt/c/music/曲.sxl")))
    (sxmml-test-with-song
      (setq sxmml-mode-settings
            '(("pmd-source" :player ("play-p") :play-after-compile t)
              ("fmp7" :player ("play-f") :play-after-compile nil)))
      (sxmml-select-backend "fmp7")
      (sxmml-select-type "prod")
      ;; C-c C-a はタイプ設定の :mode (pmd -> pmd-source, :play-after-compile t) を反転して nil にする
      (call-interactively (key-binding (kbd "C-c C-a")))
      (should (local-variable-p 'sxmml-play-after-compile))
      (should-not sxmml-play-after-compile)
      (setq sxmml-test-mode "pmd-source" sxmml-test-output "/mnt/c/music/曲b.mml")
      (sxmml-save-and-compile-buffer)
      (should (equal (mapcar #'car sxmml-test-calls) '("sxlc")))
      (should (equal (sxmml-test-args)
                     '("-m" "pmd" "-o" "/mnt/c/music/曲b.mml" "-D" "type" "prod"))))))

(ert-deftest sxmml-mode-type-errors ()
  (sxmml-test-with-song
    (let ((sxmml-type-option-name "")
          (sxmml-type-settings nil))
      (sxmml-select-type "dev")
      (should-error (sxmml-save-and-compile-buffer) :type 'user-error))
    (let ((sxmml-type-option-name "type")
          (sxmml-type-settings '(("bad-mode-sym" :mode pmd-binary)
                                 ("bad-mode-empty" :mode "")
                                 ("bad-opt" :optimization -1)
                                 ("bad-fn" :output-filename-function "not-a-function")
                                 ("bad-out" :output-filename-function (lambda (_path) 123))
                                 ("bad-out-empty" :output-filename-function (lambda (_path) "")))))
      (dolist (name '("bad-mode-sym" "bad-mode-empty" "bad-opt" "bad-fn" "bad-out" "bad-out-empty"))
        (sxmml-select-type name)
        (should-error (sxmml-save-and-compile-buffer) :type 'user-error)))))

(ert-deftest sxmml-mode-safe-local-variables ()
  (let ((sxmml-type-settings '(("dev" :mode "pmd-binary"))))
    (should (safe-local-variable-p 'sxmml-default-type nil))
    (should (safe-local-variable-p 'sxmml-default-type "dev"))
    (should-not (safe-local-variable-p 'sxmml-default-type "unknown"))
    (should-not (safe-local-variable-p 'sxmml-default-type 1))
    (should (safe-local-variable-p 'sxmml-default-mode nil))
    (should (safe-local-variable-p 'sxmml-default-mode "pmd-binary"))
    (should-not (safe-local-variable-p 'sxmml-default-mode ""))
    (should-not (safe-local-variable-p 'sxmml-default-mode 1))
    (should (safe-local-variable-p 'sxmml-default-optimization nil))
    (should (safe-local-variable-p 'sxmml-default-optimization 0))
    (should (safe-local-variable-p 'sxmml-default-optimization 4))
    (should-not (safe-local-variable-p 'sxmml-default-optimization -1))
    (should-not (safe-local-variable-p 'sxmml-default-optimization "1"))))
