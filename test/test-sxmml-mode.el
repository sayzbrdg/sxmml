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

(ert-deftest sxmml-mode-after-compile-functions ()
  (let ((sxmml-type-option-name "type")
        (sxmml-type-settings '(("dev" :mode "fmp7")
                               ("prod" :mode "pmd-binary"))))
    (sxmml-test-with-song
      (let* ((song-buf (current-buffer))
             (other-buf (generate-new-buffer " *sxmml-test-other*"))
             (events nil)
             (captured nil)
             (sxmml-after-compile-hook
              (list (lambda ()
                      (should (eq (current-buffer) song-buf))
                      (should (equal (caar sxmml-test-calls) "sxlc"))
                      (push 'hook events)
                      ;; フック内でカレントバッファを変更しても後続処理は曲バッファで動く
                      (set-buffer other-buf))))
             (sxmml-after-compile-functions
              (list (lambda (result)
                      (should (eq (current-buffer) song-buf))
                      (should (equal (caar sxmml-test-calls) "sxlc"))
                      (push 'fn1 events)
                      (setq captured result)
                      (set-buffer other-buf))
                    (lambda (result)
                      (should (equal (plist-get result :file) (plist-get captured :file)))
                      (push 'fn2 events)))))
        (unwind-protect
            (progn
              (setq sxmml-play-after-compile t)
              (sxmml-select-type "dev")
              (should (sxmml-save-and-compile-buffer))
              (should (eq (current-buffer) song-buf))
              (should (equal (nreverse events) '(hook fn1 fn2)))
              (should (equal (caar sxmml-test-calls) "play-f"))
              (should (equal (plist-get captured :mode) "fmp7"))
              (should (equal (plist-get captured :type) "dev"))
              (should (equal (plist-get captured :source) (expand-file-name buffer-file-name)))
              (should (equal (plist-get captured :output) "/tmp/out/曲 alt.mwi"))
              (should (equal (plist-get captured :file) "/tmp/out/曲 alt.bin"))
              (should (eq (plist-get captured :log-buffer) (get-buffer "*sxmml-compilation*")))
              ;; モード別名（pmd -> pmd-source）でも :play-extension が解決される
              (setq sxmml-mode-settings
                    '(("pmd-source" :player ("play-p") :play-extension ".M")
                      ("pmd-binary" :player ("play-p")))
                    sxmml-play-after-compile nil
                    sxmml-test-mode "pmd"
                    sxmml-test-output "/tmp/別名.mml"
                    captured nil)
              (should (sxmml-save-and-compile-buffer))
              (should (equal (plist-get captured :mode) "pmd"))
              (should (equal (plist-get captured :file) "/tmp/別名.M"))
              ;; :play-extension なし＋C-u C-c C-c で type を一時変更
              (setq sxmml-test-mode "pmd-binary"
                    sxmml-test-output "/tmp/別名.M"
                    captured nil)
              (let ((sxmml-test-answers '("type" "prod"))
                    (current-prefix-arg '(4)))
                (call-interactively #'sxmml-save-and-compile-buffer)
                (should-not sxmml-test-answers))
              (should (equal (plist-get captured :mode) "pmd-binary"))
              (should (equal (plist-get captured :type) "prod"))
              (should (equal (plist-get captured :output) "/tmp/別名.M"))
              (should (equal (plist-get captured :file) "/tmp/別名.M"))
              ;; C-u C-c C-c で type に none を一時選択すると :type は nil
              (setq captured nil)
              (let ((sxmml-test-answers '("type" "none"))
                    (current-prefix-arg '(4)))
                (call-interactively #'sxmml-save-and-compile-buffer)
                (should-not sxmml-test-answers))
              (should (null (plist-get captured :type))))
          (when (buffer-live-p other-buf)
            (kill-buffer other-buf)))))))

(ert-deftest sxmml-mode-after-compile-functions-paths-and-skip ()
  (sxmml-test-with-song
    (let* ((normalize-count 0)
           (captured nil)
           (sxmml-compile-filename-function (lambda (_path) "/mnt/c/music/曲.sxl"))
           (sxmml-normalize-filename-function
            (lambda (path)
              (setq normalize-count (1+ normalize-count))
              (should (equal path "/mnt/c/out/別名.bin"))
              "c:/out/別名.bin"))
           (sxmml-after-compile-functions nil))
      (setq sxmml-test-output "/mnt/c/out/別名.mwi"
            sxmml-play-after-compile nil)
      ;; フック未設定かつ自動再生オフなら normalize 関数を呼ばない
      (should (sxmml-save-and-compile-buffer))
      (should (= normalize-count 0))
      ;; フック設定＋自動再生オンでも normalize 関数は 1 回だけ呼ばれる
      (setq sxmml-play-after-compile t
            sxmml-after-compile-functions (list (lambda (res) (setq captured res))))
      (should (sxmml-save-and-compile-buffer))
      (should (= normalize-count 1))
      (should (equal (car sxmml-test-calls) '("play-f" "-q" "c:/out/別名.bin")))
      (should (equal (plist-get captured :source) (expand-file-name buffer-file-name)))
      (should (equal (plist-get captured :output) "/mnt/c/out/別名.mwi"))
      (should (equal (plist-get captured :file) "c:/out/別名.bin")))))

(ert-deftest sxmml-mode-after-compile-functions-buffer-local ()
  (let ((saved-global (default-value 'sxmml-after-compile-functions)))
    (unwind-protect
        (progn
          (setq-default sxmml-after-compile-functions nil)
          (sxmml-test-with-song
            (let* ((normalize-count 0)
                   (local-called nil)
                   (global-called nil)
                   (local-fn (lambda (res) (push (plist-get res :file) local-called)))
                   (global-fn (lambda (res) (push (plist-get res :file) global-called)))
                   (sxmml-normalize-filename-function
                    (lambda (path)
                      (setq normalize-count (1+ normalize-count))
                      path)))
              (add-hook 'sxmml-after-compile-functions local-fn nil t)
              (should (sxmml-save-and-compile-buffer))
              (should (equal local-called '("/tmp/out/曲 alt.bin")))
              (should (= normalize-count 1))
              ;; 別バッファではローカルフックが走らず normalize も呼ばれない
              (with-temp-buffer
                (sxmml-mode)
                (setq buffer-file-name "/tmp/別の曲.sxl")
                (should (sxmml-save-and-compile-buffer))
                (should (= normalize-count 1)))
              ;; グローバルフックとの併用
              (add-hook 'sxmml-after-compile-functions global-fn)
              (should (sxmml-save-and-compile-buffer))
              (should (= (length local-called) 2))
              (should (= (length global-called) 1))
              ;; グローバル・ローカルともに解除すれば normalize が再びスキップされる
              (remove-hook 'sxmml-after-compile-functions global-fn)
              (remove-hook 'sxmml-after-compile-functions local-fn t)
              (setq normalize-count 0)
              (should (sxmml-save-and-compile-buffer))
              (should (= normalize-count 0)))))
      (setq-default sxmml-after-compile-functions saved-global))))

(ert-deftest sxmml-mode-after-compile-functions-failure-and-no-output ()
  (sxmml-test-with-song
    (let* ((called nil)
           (sxmml-after-compile-hook (list (lambda () (push 'hook called))))
           (sxmml-after-compile-functions (list (lambda (res) (push res called)))))
      ;; 先に成功させて前回結果を保持させる
      (should (sxmml-save-and-compile-buffer))
      (setq called nil sxmml-test-calls nil)
      ;; 失敗時はどちらも呼ばれず、前回結果を保持したまま再生できる
      (setq sxmml-test-status 3 sxmml-test-output "/tmp/失敗.mwi")
      (should-not (sxmml-save-and-compile-buffer))
      (should-not called)
      (sxmml-play-file)
      (should (equal (car sxmml-test-calls) '("play-f" "-q" "/tmp/out/曲 alt.bin")))
      ;; Translate 行がない成功時は正規化関数を呼ばず :mode/:output/:file が nil の plist を渡す
      (let ((sxmml-normalize-filename-function
             (lambda (_) (ert-fail "出力なし時に sxmml-normalize-filename-function が呼ばれました"))))
        (cl-letf (((symbol-function 'call-process)
                   (lambda (_prog _in dest _disp &rest _args)
                     (when (bufferp dest)
                       (with-current-buffer dest
                         (insert "Processing Mode: dry-run\n")))
                     0)))
          (should (sxmml-save-and-compile-buffer))
          (should (= (length called) 2))
          (let ((result (car called)))
            (should (eq (cadr called) 'hook))
            (should (null (plist-get result :mode)))
            (should (null (plist-get result :type)))
            (should (equal (plist-get result :source) (expand-file-name buffer-file-name)))
            (should (null (plist-get result :output)))
            (should (null (plist-get result :file)))
            (should (eq (plist-get result :log-buffer) (get-buffer "*sxmml-compilation*")))))))))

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

(defun sxmml-test-face-at (pattern &optional subexp)
  "バッファ内で PATTERN に最初に一致した箇所の face を返す。"
  (save-excursion
    (goto-char (point-min))
    (should (re-search-forward pattern nil t))
    (get-text-property (match-beginning (or subexp 0)) 'face)))

(defun sxmml-test-indent (source)
  "SOURCE を sxmml-mode でインデントした結果を返す。"
  (with-temp-buffer
    (sxmml-mode)
    (setq-local indent-tabs-mode nil)
    (insert source)
    (indent-region (point-min) (point-max))
    (buffer-string)))

(defun sxmml-test-eldoc-at (source position)
  "SOURCE の POSITION で sxmml-eldoc-function を callback 付きで呼んだ結果を返す。"
  (with-temp-buffer
    (sxmml-mode)
    (insert source)
    (goto-char position)
    (let (captured ret)
      (setq ret (sxmml-eldoc-function
                 (lambda (doc &rest plist)
                   (setq captured (cons doc plist)))))
      (list ret captured))))

(ert-deftest sxmml-mode-font-lock ()
  (with-temp-buffer
    (sxmml-mode)
    (should font-lock-multiline)
    (insert "(sxmml-mode pmd)\n"
            "(sxmml-resolution 48)\n"
            "(define-track lead :part 'A :sound-source 'opn :volume-delta 4)\n"
            "(define-track (A B) :sound-source 'ssg)\n"
            "(rename-track A melody)\n"
            "(define-opn-voice tone0 (4 7) (0 0 0 0 0 0 0 0 0))\n"
            "(define-opm-voice tone1 '(4 7) '(0 0 0 0 0 0 0 0 0 0 0))\n"
            "(define-pcm-voice kick '(0 0))\n"
            "(define-waveform sq '(0 63))\n"
            "(mml (A B) \"c8\")\n"
            "(rhythm L \"@b8\")\n"
            "(mml-repeat A 2 ((mml A \"c8\")))\n"
            "(mml-echo A (\"g\" -2 -1) \"c8\")\n"
            "(mml-delay A (6 -2 -1) \"c8r8\")\n"
            "(sxmml-opm-voice-set! 'v '(4 7) '() '() '() '())\n"
            "(sxmml-pcm-voice-set! 'p 0)\n"
            "(sxmml-waveform-set! 'w '(0 63))\n"
            "(sxmml-metadata-set! 'title \"x\")\n"
            "(sxmml-metadata-get 'title)\n"
            "(sxmml-resolution-set! 48)\n"
            "(sxmml-resolution-get)\n"
            "(sxmml-pmd-source-output env)\n"
            "(sxmml-pmd3-source-output env)\n"
            "(sxmml-pmd-binary-output env)\n"
            "(sxmml-pmd3-binary-output env)\n"
            "(sxmml-fmp7-source-output env)\n"
            "(sxmml-mucom88-source-output env)\n"
            "(sxmml-nsdlib-source-output env)\n"
            "(list : a:b :custom-key)\n")
    (font-lock-ensure)
    (should (eq (sxmml-test-face-at "(\\(sxmml-mode\\)\\_>" 1) 'font-lock-keyword-face))
    (should (eq (sxmml-test-face-at "(\\(sxmml-resolution\\)\\_>" 1) 'font-lock-keyword-face))
    (should (eq (sxmml-test-face-at "(\\(define-track\\) \\(lead\\)" 1) 'font-lock-keyword-face))
    (should (eq (sxmml-test-face-at "(\\(define-track\\) \\(lead\\)" 2) 'font-lock-type-face))
    (should (eq (sxmml-test-face-at "(\\(define-track\\) (\\(A B\\))" 1) 'font-lock-keyword-face))
    (should (eq (sxmml-test-face-at "(\\(define-track\\) (\\(A B\\))" 2) 'font-lock-type-face))
    (should (eq (sxmml-test-face-at "(\\(rename-track\\) \\(A\\) \\(melody\\)" 3) 'font-lock-type-face))
    (should (eq (sxmml-test-face-at "(\\(define-opn-voice\\) \\(tone0\\)" 2) 'font-lock-variable-name-face))
    (should (eq (sxmml-test-face-at "(\\(define-opm-voice\\) \\(tone1\\)" 2) 'font-lock-variable-name-face))
    (should (eq (sxmml-test-face-at "(\\(define-pcm-voice\\) \\(kick\\)" 2) 'font-lock-variable-name-face))
    (should (eq (sxmml-test-face-at "(\\(define-waveform\\) \\(sq\\)" 2) 'font-lock-variable-name-face))
    (should (eq (sxmml-test-face-at "(\\(mml\\) (\\(A\\) B)" 1) 'font-lock-builtin-face))
    (should (eq (sxmml-test-face-at "(\\(mml\\) (\\(A\\) B)" 2) 'font-lock-type-face))
    (should (eq (sxmml-test-face-at "(\\(rhythm\\) \\(L\\)" 1) 'font-lock-builtin-face))
    (should (eq (sxmml-test-face-at "(\\(mml-repeat\\) \\(A\\)" 1) 'font-lock-builtin-face))
    (should (eq (sxmml-test-face-at "(\\(mml-echo\\) \\(A\\)" 1) 'font-lock-builtin-face))
    (should (eq (sxmml-test-face-at "(\\(mml-delay\\) \\(A\\)" 1) 'font-lock-builtin-face))
    (dolist (proc '("sxmml-opm-voice-set!" "sxmml-pcm-voice-set!" "sxmml-waveform-set!"
                    "sxmml-metadata-set!" "sxmml-metadata-get"
                    "sxmml-resolution-set!" "sxmml-resolution-get"
                    "sxmml-pmd-source-output" "sxmml-pmd3-source-output"
                    "sxmml-pmd-binary-output" "sxmml-pmd3-binary-output"
                    "sxmml-fmp7-source-output" "sxmml-mucom88-source-output"
                    "sxmml-nsdlib-source-output"))
      (should (eq (sxmml-test-face-at (concat "\\_<\\(" (regexp-quote proc) "\\)\\_>") 1)
                  'font-lock-function-name-face)))
    (should (eq (sxmml-test-face-at ":part") 'font-lock-constant-face))
    (should (eq (sxmml-test-face-at ":custom-key") 'font-lock-constant-face))
    (should-not (sxmml-test-face-at " \\(:\\) " 1))
    (should-not (sxmml-test-face-at "a\\(:b\\)" 1)))
  ;; 複数行にまたがるフォームの強調を検証する
  (with-temp-buffer
    (sxmml-mode)
    (insert "(define-track\n  (A\n   B))\n"
            "(mml\n  (A\n   B)\n  \"c8\")\n")
    (font-lock-ensure)
    (should (eq (sxmml-test-face-at "(\\(define-track\\)" 1) 'font-lock-keyword-face))
    (should (eq (sxmml-test-face-at "(\\([A]\\)\n" 1) 'font-lock-type-face))
    (should (eq (sxmml-test-face-at "(\\(mml\\)" 1) 'font-lock-builtin-face))))

(ert-deftest sxmml-mode-indent ()
  (should (equal (sxmml-test-indent "(mml G\n\"c8\"\n\"d8\")")
                 "(mml G\n  \"c8\"\n  \"d8\")"))
  (should (equal (sxmml-test-indent "(rhythm L\n\"@b8\"\n\"r8\")")
                 "(rhythm L\n  \"@b8\"\n  \"r8\")"))
  (should (equal (sxmml-test-indent "(mml-repeat (A B) 4\n((mml (A B) \"c8\"))\n((mml (A B) \"d8\"))\n((B)))")
                 "(mml-repeat (A B) 4\n  ((mml (A B) \"c8\"))\n  ((mml (A B) \"d8\"))\n  ((B)))"))
  (should (equal (sxmml-test-indent "(mml-echo G (\"g\" -2 -1)\n\"c8d8\")")
                 "(mml-echo G (\"g\" -2 -1)\n  \"c8d8\")"))
  (should (equal (sxmml-test-indent "(mml-delay G (6 -2 -1)\n\"c8r8\")")
                 "(mml-delay G (6 -2 -1)\n  \"c8r8\")"))
  (should (equal (sxmml-test-indent "(define-track lead\n:part 'A\n:sound-source 'opn)")
                 "(define-track lead\n  :part 'A\n  :sound-source 'opn)"))
  ;; define-lfo / define-envelope は 2 引数・3 引数（type 付き）ともに値式を +2 インデントする
  (should (equal (sxmml-test-indent "(define-lfo L1\n'(1 2 3 4))")
                 "(define-lfo L1\n  '(1 2 3 4))"))
  (should (equal (sxmml-test-indent "(define-lfo L1 triangle\n'(1 2 3 4))")
                 "(define-lfo L1 triangle\n  '(1 2 3 4))"))
  (should (equal (sxmml-test-indent "(define-envelope E1\n'(1 2 3 4))")
                 "(define-envelope E1\n  '(1 2 3 4))"))
  (should (equal (sxmml-test-indent "(define-envelope E1 extended\n'(1 2 3 4))")
                 "(define-envelope E1 extended\n  '(1 2 3 4))"))
  (should (equal (sxmml-test-indent "(define-opn-voice 0 (4 7)\n(31 0 0 15 0 20 0 1 3)\n(31 0 0 15 0 20 0 1 3))")
                 "(define-opn-voice 0 (4 7)\n  (31 0 0 15 0 20 0 1 3)\n  (31 0 0 15 0 20 0 1 3))"))
  ;; 新 6 行書式の define-opn-voice は indent-region で変化しない
  (let ((voice6 (concat "(define-opn-voice lead-synthe  (004 007)   ; alg fbl\n"
                        "  ;;  ar  dr  sr  rr  sl  tl  ks  ml  dt am\n"
                        "  (  028 000 000 000 000 025 000 001 003 000)\n"
                        "  (  022 009 001 007 001 004 000 005 007 000)\n"
                        "  (  025 000 000 000 000 042 000 001 000 000)\n"
                        "  (  025 009 001 007 001 000 001 001 000 000))\n")))
    (should (equal (sxmml-test-indent voice6) voice6)))
  (should (equal (sxmml-test-indent "(sxmml-opm-voice-set! 'v '(4 7)\n'(31 0 0 15 0 20 0 1 3 0 0))")
                 "(sxmml-opm-voice-set! 'v '(4 7)\n  '(31 0 0 15 0 20 0 1 3 0 0))"))
  (should (equal (sxmml-test-indent "(sxmml-pcm-voice-set! 'kick\n'(1 0))")
                 "(sxmml-pcm-voice-set! 'kick\n  '(1 0))"))
  (should (equal (sxmml-test-indent "(sxmml-waveform-set! 'sq\n'(0 63))")
                 "(sxmml-waveform-set! 'sq\n  '(0 63))"))
  (should (equal (sxmml-test-indent "(sxmml-metadata-set! 'memo\n'(\"a\" \"b\"))")
                 "(sxmml-metadata-set! 'memo\n  '(\"a\" \"b\"))"))
  (should (equal (sxmml-test-indent "(make-sxmml-output-environment (sxmml-environment)\n:output \"/tmp/a.mml\"\n:optimize 1)")
                 "(make-sxmml-output-environment (sxmml-environment)\n  :output \"/tmp/a.mml\"\n  :optimize 1)")))

(ert-deftest sxmml-mode-eldoc-callback-and-entries ()
  (with-temp-buffer
    (sxmml-mode)
    (when (boundp 'eldoc-documentation-functions)
      (should (memq #'sxmml-eldoc-function eldoc-documentation-functions))))
  ;; 登録件数と各エントリのミニバッファ幅・詳細文面を検証する
  (should (= (length sxmml-eldoc-alist) 50))
  (dolist (entry sxmml-eldoc-alist)
    (let* ((name (nth 0 entry))
           (kind (nth 1 entry))
           (short (nth 2 entry))
           (detail (nth 3 entry)))
      (should (stringp name))
      (should (memq kind '(macro builtin proc)))
      (should (and (stringp short) (not (string-empty-p short))))
      (should (and (stringp detail) (not (string-empty-p detail))))
      ;; ミニバッファ要約は単体で 70 桁以内、全体でも 80 桁超えは :thing 省略時に収まる幅
      (should (<= (string-width short) 70))
      (let ((full-width (+ (string-width name) 2 (string-width short))))
        (when (> full-width 80)
          (should (<= (string-width short) 65))))))
  ;; callback へ :thing / :face / :echo が渡され、種別ごとの face が一致する
  (pcase-let ((`(,ret (,doc . ,plist)) (sxmml-test-eldoc-at "(define-track lead)" 5)))
    (should (eq ret t))
    (should (equal (plist-get plist :thing) "define-track"))
    (should (eq (plist-get plist :face) 'font-lock-keyword-face))
    (should (stringp (plist-get plist :echo)))
    (should (string-match-p ":part" (plist-get plist :echo)))
    (should (string-match-p "複数トラック" doc)))
  (pcase-let ((`(,ret (,_doc . ,plist)) (sxmml-test-eldoc-at "(mml A \"c8\")" 3)))
    (should (eq ret t))
    (should (equal (plist-get plist :thing) "mml"))
    (should (eq (plist-get plist :face) 'font-lock-builtin-face)))
  ;; sxmml-resolution は実態どおり手続き扱い
  (pcase-let ((`(,ret (,_doc . ,plist)) (sxmml-test-eldoc-at "(sxmml-resolution 48)" 5)))
    (should (eq ret t))
    (should (equal (plist-get plist :thing) "sxmml-resolution"))
    (should (eq (plist-get plist :face) 'font-lock-function-name-face)))
  ;; 追加した手続きも ElDoc を返す
  (dolist (sym '("sxmml-opm-voice-set!" "sxmml-pcm-voice-set!" "sxmml-waveform-set!"
                 "sxmml-metadata-set!" "sxmml-metadata-get"
                 "sxmml-resolution-set!" "sxmml-resolution-get"
                 "sxmml-pmd-source-output" "sxmml-pmd3-source-output"
                 "sxmml-pmd-binary-output" "sxmml-pmd3-binary-output"
                 "sxmml-pmd-slot-set!"
                 "sxmml-mucom88-source-output" "sxmml-nsdlib-source-output"))
    (pcase-let ((`(,ret (,_doc . ,plist)) (sxmml-test-eldoc-at (format "(%s)" sym) 3)))
      (should (eq ret t))
      (should (equal (plist-get plist :thing) sym))))
  ;; callback 省略時（Emacs 27 以前フォールバック）は短い 1 行文字列を返す
  (with-temp-buffer
    (sxmml-mode)
    (insert "(define-track lead)")
    (goto-char 5)
    (let ((fallback (sxmml-eldoc-function)))
      (should (stringp fallback))
      (should (string-prefix-p "define-track: " fallback))
      (should (<= (string-width fallback) 80)))))

(ert-deftest sxmml-mode-eldoc-context ()
  ;; 引数位置・文字列内・入れ子の標準 Scheme 式内・クォートリスト引数内では外側の sxmml フォームを表示する
  (dolist (case '(("(define-track lead :part 'A)" 20 "define-track")
                  ("(define-track drums :sound-source 'rhythm)" 38 "define-track")
                  ("(mml A \"c8 d8\")" 10 "mml")
                  ("(mml A (string-append \"c\" \"8\"))" 24 "mml")
                  ("(define-opm-voice lead '(4 7) '(31 0 0 15 0 20 0 1 3 0 0))" 38 "define-opm-voice")
                  ("(define-lfo L1 '(1 2 3 4))" 20 "define-lfo")
                  ("(define-lfo L1 `(1 2 ,(+ 1 2)))" 20 "define-lfo")
                  ("(define-lfo L1 `(1 2 ,(+ 1 2)))" 27 "define-lfo")
                  ("(define-envelope E1 '(1 2 3 4))" 25 "define-envelope")
                  ("(define-pcm-voice kick '(1 0))" 27 "define-pcm-voice")
                  ("(define-waveform sq '(0 63))" 24 "define-waveform")
                  ("(define-metadata memo '(\"a\" \"b\"))" 28 "define-metadata")
                  ("(sxmml-opn-voice-set! 'v '(4 7) '(0 0 0 0 0 0 0 0 0))" 38 "sxmml-opn-voice-set!")
                  ("`(a ,(mml A \"c8\"))" 12 "mml")))
    (pcase-let ((`(,ret (,_doc . ,plist)) (sxmml-test-eldoc-at (nth 0 case) (nth 1 case))))
      (should (eq ret t))
      (should (equal (plist-get plist :thing) (nth 2 case)))))
  ;; コメント内・フォーム外・トップレベルのクォート／準クォート／quote／ベクタ内では表示しない
  (dolist (case '((";; (mml A \"c8\")" 6)
                  ("(mml A \"c8\") " 14)
                  ("'(mml A \"c8\")" 8)
                  ("'(mml A \"c8\")" 4)
                  ("`(mml A \"c8\")" 8)
                  ("`(a `(b ,(mml A \"c8\")))" 16)
                  ("(quote (mml A \"c8\"))" 14)
                  ("#(mml A \"c8\")" 8)))
    (pcase-let ((`(,ret ,captured) (sxmml-test-eldoc-at (nth 0 case) (nth 1 case))))
      (should-not ret)
      (should-not captured))))

(ert-deftest sxmml-mode-voice-keybindings ()
  (with-temp-buffer
    (sxmml-mode)
    (should (eq (key-binding (kbd "C-c C-v v")) #'sxmml-voice-browse))
    (should (eq (key-binding (kbd "C-c C-v C-v")) #'sxmml-voice-browse))
    (should (eq (key-binding (kbd "C-c C-v l")) #'sxmml-voice-insert-lfo))
    (should (eq (key-binding (kbd "C-c C-v e")) #'sxmml-voice-export))))

(ert-deftest sxmml-mode-auto-mode-alist ()
  (let ((expected-sxv (if (fboundp 'lisp-data-mode)
                          'lisp-data-mode
                        'emacs-lisp-mode)))
    (should (eq (assoc-default "song.sxl" auto-mode-alist #'string-match) 'sxmml-mode))
    (should (eq (assoc-default "song.sxlpmd" auto-mode-alist #'string-match) 'sxmml-mode))
    (should (eq (assoc-default "opn-voices.sxv" auto-mode-alist #'string-match) expected-sxv))
    (should-not (assoc-default "opn-voices.sxvx" auto-mode-alist #'string-match))))
