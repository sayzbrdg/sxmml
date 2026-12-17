;;; -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'sxmml-mode)
(require 'sxmml-voice)

(defmacro sxmml-voice-test-with-temp-dir (dir-var &rest body)
  "一時ディレクトリを作成し、終了時に破棄して BODY を実行する。"
  (declare (indent 1))
  `(let ((,dir-var (make-temp-file "sxmml-voice-test-" t)))
     (unwind-protect
         (progn ,@body)
       (delete-directory ,dir-var t))))

(defun sxmml-voice-test-write-file (path content)
  "PATH へ UTF-8 (LF) で CONTENT を書き出す。"
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file path
      (insert content))))

(defun sxmml-voice-test-read-file (path)
  "PATH の内容を UTF-8 で文字列として返す。"
  (let ((coding-system-for-read 'utf-8))
    (with-temp-buffer
      (insert-file-contents path)
      (buffer-string))))

(defconst sxmml-voice-test-sample-sxv
  ";; -*- coding: utf-8-unix -*-

(lfo-preset vib-std
  (note \"標準ビブラート\")
  (backends
   (pmd     12 1 7 3)
   (mucom88 12 2 9 3)))

(lfo-preset hw-vib
  (type hardware)
  (note \"ハードウェアLFO\")
  (backends
   (pmd     1 2 3)))

(opn-voice lead-synthe
  (category lead)
  (tags synthe vibrato)
  (note \"標準リード音色\")
  (presets
   (default \"v112 q3 o6 M{vib-std A} Mt\")
   (deep    \"v112 q3 o6 M{hw-vib hardware} Mt\")
   (dry     \"v112 q3 o6 Mf\"))
  (voice (004 007)   ; alg fbl
    ;;  ar  dr  sr  rr  sl  tl  ks  ml  dt am
    (  028 000 000 000 000 025 000 001 003 000)
    (  022 009 001 007 001 004 000 005 007 000)
    (  025 000 000 000 000 042 000 001 000 000)
    (  025 009 001 007 001 000 001 001 000 000)))

(opn-voice plain-bass
  (category bass)
  (tags)
  (voice (000 007)
    (031 021 000 006 002 026 000 010 000 000)
    (031 014 004 006 002 034 000 000 007 000)
    (031 012 004 006 002 025 002 000 003 000)
    (031 012 004 006 002 000 000 001 001 000)))

;; 未知のトップレベル要素は読み飛ばす
(opm-voice future-tone
  (note \"将来の拡張\"))
")

(ert-deftest sxmml-voice-load-and-merge-catalog ()
  (sxmml-voice-test-with-temp-dir dir
    (let* ((f1 (expand-file-name "base.sxv" dir))
           (f2 (expand-file-name "user.sxv" dir))
           (sxmml-compile-filename-function (lambda (_p) (error "compile-filename-function must not be called")))
           (sxmml-voice-library-files (list f1 f2)))
      (sxmml-voice-test-write-file f1 sxmml-voice-test-sample-sxv)
      (sxmml-voice-test-write-file
       f2
       "(lfo-preset vib-std
          (note \"上書きビブラート\")
          (backends (pmd 18 1 7 3)))
        (opn-voice lead-synthe
          (category lead)
          (tags custom)
          (note \"上書きリード\")
          (presets (default \"v120 M{vib-std A} Mt\"))
          (voice (005 006)
            (031 000 000 000 000 025 000 001 003 000)
            (022 009 001 007 001 004 000 005 007 000)
            (025 000 000 000 000 042 000 001 000 000)
            (025 009 001 007 001 000 001 001 000 000)))")
      (let* ((catalog (sxmml-voice--load-catalog))
             (voices (plist-get catalog :voices))
             (lfos (plist-get catalog :lfos))
             (lead (assoc 'lead-synthe voices))
             (bass (assoc 'plain-bass voices))
             (vib (assoc 'vib-std lfos))
             (hw (assoc 'hw-vib lfos)))
        (should (= (length voices) 2))
        (should (= (length lfos) 2))
        ;; 後勝ち上書きを確認
        (should (equal (plist-get (cdr lead) :note) "上書きリード"))
        (should (equal (plist-get (cdr lead) :alfb) '(5 6)))
        (should (equal (plist-get (cdr vib) :note) "上書きビブラート"))
        (should (equal (plist-get (cdr vib) :backends) '((pmd 18 1 7 3))))
        ;; f1 のみの項目も残る
        (should bass)
        (should (null (plist-get (cdr bass) :tags)))
        (should (null (plist-get (cdr bass) :presets)))
        (should (eq (plist-get (cdr hw) :type) 'hardware)))
      ;; キャッシュなし: ファイルを更新すると即座に反映される
      (sxmml-voice-test-write-file
       f2
       "(opn-voice lead-synthe
          (note \"再更新リード\")
          (voice (004 007)
            (028 000 000 000 000 025 000 001 003 000)
            (022 009 001 007 001 004 000 005 007 000)
            (025 000 000 000 000 042 000 001 000 000)
            (025 009 001 007 001 000 001 001 000 000)))")
      (let* ((catalog2 (sxmml-voice--load-catalog))
             (lead2 (assoc 'lead-synthe (plist-get catalog2 :voices))))
        (should (equal (plist-get (cdr lead2) :note) "再更新リード"))))))

(ert-deftest sxmml-voice-load-errors-with-location ()
  (sxmml-voice-test-with-temp-dir dir
    (let* ((broken (expand-file-name "broken.sxv" dir))
           (sxmml-voice-library-files (list broken)))
      (sxmml-voice-test-write-file broken "(opn-voice bad\n  (voice (000 007)\n")
      (let ((err (should-error (sxmml-voice--load-catalog) :type 'user-error)))
        (should (string-match-p "broken\\.sxv" (error-message-string err)))
        (should (string-match-p "\\.sxv の構文エラー" (error-message-string err)))))))

(ert-deftest sxmml-voice-format-and-roundtrip ()
  (let* ((entry (list :id 'test-tone
                      :category 'lead
                      :tags '(synthe bright)
                      :note "quote \"a\" and \\ slash"
                      :presets '((default . "v112 M{vib-std A} Mt")
                                 (dry . "v112 Mf"))
                      :alfb '(4 7)
                      :ops '((28 0 0 0 0 25 0 1 3 0)
                             (22 9 1 7 1 4 0 5 7 0)
                             (25 0 0 0 0 42 0 1 0 0)
                             (25 9 1 7 1 0 1 1 0 0))))
         (sxv-text (sxmml-voice--format-sxv-entry entry))
         (define-text (sxmml-voice--format-define-opn-voice
                       'test-tone '(4 7) (plist-get entry :ops))))
    ;; nil や t が出力されないこと、R7RS エスケープされること
    (should-not (string-match-p "\\_<nil\\_>" sxv-text))
    (should (string-match-p "quote \\\\\"a\\\\\" and \\\\\\\\ slash" sxv-text))
    (should (string-prefix-p "(define-opn-voice test-tone  (004 007)   ; alg fbl\n" define-text))
    ;; .sxv を再読込してラウンドトリップ確認
    (sxmml-voice-test-with-temp-dir dir
      (let* ((f (expand-file-name "rt.sxv" dir))
             (sxmml-voice-library-files (list f)))
        (sxmml-voice-test-write-file f sxv-text)
        (let* ((catalog (sxmml-voice--load-catalog))
               (loaded (cdr (assoc 'test-tone (plist-get catalog :voices)))))
          (should (equal (plist-get loaded :category) 'lead))
          (should (equal (plist-get loaded :tags) '(synthe bright)))
          (should (equal (plist-get loaded :note) "quote \"a\" and \\ slash"))
          (should (equal (plist-get loaded :presets) (plist-get entry :presets)))
          (should (equal (plist-get loaded :alfb) '(4 7)))
          (should (equal (plist-get loaded :ops) (plist-get entry :ops))))))))

(ert-deftest sxmml-voice-browse-preview-filter-and-quit ()
  (sxmml-voice-test-with-temp-dir dir
    (let* ((f (expand-file-name "lib.sxv" dir))
           (sxmml-voice-library-files (list f)))
      (sxmml-voice-test-write-file f sxmml-voice-test-sample-sxv)
      (with-temp-buffer
        (sxmml-mode)
        (let ((orig-buf (current-buffer)))
          (sxmml-voice-browse)
          (should (eq major-mode 'sxmml-voice-browser-mode))
          (should (= (length tabulated-list-entries) 2))
          ;; プレビューに 6 行テーブル・Presets・LFO の全バックエンド値が出る
          (goto-char (point-min))
          (while (and (not (eobp)) (not (eq (tabulated-list-get-id) 'lead-synthe)))
            (forward-line 1))
          (sxmml-voice--update-preview)
          (let ((preview (with-current-buffer (get-buffer sxmml-voice--preview-buffer-name)
                           (buffer-string))))
            (should (string-match-p "(define-opn-voice lead-synthe" preview))
            (should (string-match-p "@{lead-synthe} v112 q3 o6 M{vib-std A} Mt" preview))
            (should (string-match-p "vib-std" preview))
            (should (string-match-p "pmd" preview))
            (should (string-match-p "mucom88" preview))
            (should (string-match-p "12 2 9 3" preview))
            (should (string-match-p "hw-vib" preview)))
          ;; スペース区切り AND 絞り込み
          (sxmml-voice-browser-filter "lead vib-std")
          (should (= (length tabulated-list-entries) 1))
          (should (eq (caar tabulated-list-entries) 'lead-synthe))
          ;; g でフィルタ解除＆再読込
          (sxmml-voice-browser-refresh)
          (should (= (length tabulated-list-entries) 2))
          ;; q で元バッファへ戻る
          (sxmml-voice-browser-quit)
          (should (eq (current-buffer) orig-buf)))))))

(ert-deftest sxmml-voice-insert-default-local-variables-and-undo ()
  (sxmml-voice-test-with-temp-dir dir
    (let* ((f (expand-file-name "lib.sxv" dir))
           (sxmml-voice-library-files (list f))
           (sxmml-voice-preset-name-format "!%s"))
      (sxmml-voice-test-write-file f sxmml-voice-test-sample-sxv)
      (with-temp-buffer
        (sxmml-mode)
        (setq buffer-undo-list nil)
        (insert "(cond [(sxmml-mode-selected? 'pmd)\n"
                "       \n"
                "       ])\n\n"
                "(mml A \"c8\")\n\n"
                (concat ";; Local " "Variables:\n")
                ";; coding: utf-8\n"
                ";; End:\n")
        (let ((before (buffer-string)))
          ;; cond 内の空行へカーソルを置く（トップレベル補正されずその位置に入る）
          (goto-char (point-min))
          (forward-line 1)
          (end-of-line)
          (undo-boundary)
          (sxmml-voice--insert-into-buffer (current-buffer) 'lead-synthe '(default) nil)
          (let ((after (buffer-string)))
            ;; プリセットは cond 内のカーソル位置にそのまま挿入
            (should (string-match-p
                     "(cond \\[(sxmml-mode-selected\\? 'pmd)\n       (define !lead-synthe \"@{lead-synthe} v112 q3 o6 M{vib-std A} Mt\")"
                     after))
            ;; 音色定義は Local Variables: の直前に挿入
            (should (string-match-p
                     "(define-opn-voice lead-synthe  (004 007)[\0-\377]*\n;; Local Variables:"
                     after))
            ;; LFO は自動挿入されない（疎結合）
            (should-not (string-match-p "(define-lfo " after)))
          ;; atomic-change-group により 1 回の undo で両方が元に戻る
          (undo-boundary)
          (undo)
          (should (equal (buffer-string) before)))))))

(ert-deftest sxmml-voice-insert-multi-preset-voice-only-and-lfo ()
  (sxmml-voice-test-with-temp-dir dir
    (let* ((f (expand-file-name "lib.sxv" dir))
           (sxmml-voice-library-files (list f))
           (sxmml-voice-preset-name-format "voice-%s"))
      (sxmml-voice-test-write-file f sxmml-voice-test-sample-sxv)
      ;; 複数プリセット挿入とカスタム書式
      (with-temp-buffer
        (sxmml-mode)
        (insert "(mml A \"c8\")\n")
        (goto-char (point-min))
        (sxmml-voice--insert-into-buffer (current-buffer) 'lead-synthe '(default deep) nil)
        (let ((text (buffer-string)))
          (should (string-match-p "(define voice-lead-synthe \"@{lead-synthe} v112 q3 o6 M{vib-std A} Mt\")" text))
          (should (string-match-p "(define voice-lead-synthe-deep \"@{lead-synthe} v112 q3 o6 M{hw-vib hardware} Mt\")" text))
          ;; define-opn-voice は末尾に 1 回だけ
          (should (= 1 (how-many "(define-opn-voice lead-synthe" (point-min) (point-max))))))
      ;; 音色のみ挿入 (v) はカーソル位置へそのまま
      (with-temp-buffer
        (sxmml-mode)
        (insert ";; top\n\n;; bottom\n")
        (goto-char (point-min))
        (forward-line 1)
        (sxmml-voice--insert-into-buffer (current-buffer) 'plain-bass nil t)
        (should (string-match-p ";; top\n(define-opn-voice plain-bass[\0-\377]*;; bottom\n" (buffer-string))))
      ;; LFO 手動挿入: cond 内でもカーソル位置へそのまま挿入＋インデント
      (with-temp-buffer
        (sxmml-mode)
        (insert "(cond [(sxmml-mode-selected? 'mucom88)\n"
                "       ])\n")
        (goto-char (point-min))
        (forward-line 1)
        (search-forward "]")
        (backward-char 1)
        (let ((answers '("vib-std" "mucom88")))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) (pop answers))))
            (sxmml-voice-insert-lfo)))
        (should (string-match-p "(define-lfo vib-std '(12 2 9 3))" (buffer-string))))
      ;; type が default 以外の LFO (バックエンド 1 件のみならバックエンド選択省略)
      (with-temp-buffer
        (sxmml-mode)
        (let ((answers '("hw-vib")))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) (pop answers))))
            (sxmml-voice-insert-lfo))
          (should-not answers))
        (should (equal (string-trim (buffer-string)) "(define-lfo hw-vib hardware '(1 2 3))"))))))

(ert-deftest sxmml-voice-export-extract-normalize-and-save ()
  (sxmml-voice-test-with-temp-dir dir
    (let* ((f1 (expand-file-name "base.sxv" dir))
           (f2 (expand-file-name "user.sxv" dir))
           (sxmml-voice-library-files (list f1 f2))
           (sxmml-voice-library-export-file nil)
           (sxmml-voice-preset-name-format "!%s"))
      (sxmml-voice-test-write-file f1 sxmml-voice-test-sample-sxv)
      (sxmml-voice-test-write-file f2 ";; -*- coding: utf-8-unix -*-\n")
      ;; 角括弧 [...]・#t・#/.../ を含む曲バッファから安全に段階走査して書き戻し
      (with-temp-buffer
        (sxmml-mode)
        (insert "(define flag #t)\n"
                "(define rx #/abc/)\n"
                "(define-lfo 0 [18 1 6 3])\n"
                "(define !new-lead \"@{new-lead} v110 q4 M{vib-std A} Mt\")\n"
                "(define !new-lead-dry \"@{new-lead} v110 q4 Mf\")\n"
                "(define !other \"@{new-lead-extra} v100\")\n"
                "(define not-preset \"@{new-lead} c8d8\")\n\n"
                "(define-opn-voice new-lead (4 7)\n"
                "  (28 0 0 0 0 25 0 1 -3)\n"
                "  (22 9 1 7 1 4 0 5 -1 1)\n"
                "  (25 0 0 0 0 42 0 1 0 0 1)\n"
                "  (25 9 1 7 1 0 1 1 0 0 0 1))\n")
        (goto-char (point-max))
        (search-backward "(define-opn-voice")
        (sxmml-voice-export)
        (should (equal (buffer-name) sxmml-voice--export-buffer-name))
        (let ((draft (buffer-string)))
          ;; プリセット: ! 規則に合う 2 件のみ拾われ、!other や not-preset は拾われない
          (should (string-match-p "(default \"v110 q4 M{vib-std A} Mt\")" draft))
          (should (string-match-p "(dry +\"v110 q4 Mf\")" draft))
          (should-not (string-match-p "other" draft))
          (should-not (string-match-p "not-preset" draft))
          ;; OP1: 9 値 + 負 DT (-3 -> 7) + AM=0 補完
          (should (string-match-p "(  028 000 000 000 000 025 000 001 007 000)" draft))
          ;; OP2: 10 値 + 負 DT (-1 -> 5) + AM=1
          (should (string-match-p "(  022 009 001 007 001 004 000 005 005 001)" draft))
          ;; OP3: 11 値 (seg=0, am=1) -> 10 値 (am=1 を保持)
          (should (string-match-p "(  025 000 000 000 000 042 000 001 000 001)" draft))
          ;; OP4: 12 値 (dt2=0, seg=0, am=1) -> 10 値 (am=1 を保持)
          (should (string-match-p "(  025 009 001 007 001 000 001 001 000 001)" draft)))
        ;; C-c C-c で末尾ファイル f2 へ保存
        (sxmml-voice-export-commit))
      ;; 保存された f2 を再読込できること
      (let* ((catalog (sxmml-voice--load-catalog))
             (saved (cdr (assoc 'new-lead (plist-get catalog :voices)))))
        (should saved)
        (should (equal (plist-get saved :presets)
                       '((default . "v110 q4 M{vib-std A} Mt")
                         (dry . "v110 q4 Mf")))))
      ;; 同名 ID の上書き確認 → インプレース置換（重複しない）
      (with-temp-buffer
        (sxmml-mode)
        (insert "(define-opn-voice new-lead (5 6)\n"
                "  (31 0 0 0 0 25 0 1 0 0)\n"
                "  (31 0 0 0 0 25 0 1 0 0)\n"
                "  (31 0 0 0 0 25 0 1 0 0)\n"
                "  (31 0 0 0 0 25 0 1 0 0))\n")
        (goto-char (point-min))
        (sxmml-voice-export)
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
          (sxmml-voice-export-commit)))
      (let ((f2-text (sxmml-voice-test-read-file f2)))
        (should (= 1 (with-temp-buffer
                       (insert f2-text)
                       (how-many "(opn-voice new-lead\\_>" (point-min) (point-max)))))
        (should (string-match-p "(voice (005 006)" f2-text))))))

(ert-deftest sxmml-voice-export-numeric-id-boundary-and-validation ()
  (sxmml-voice-test-with-temp-dir dir
    (let* ((f1 (expand-file-name "first.sxv" dir))
           (f2 (expand-file-name "second.sxv" dir))
           (sxmml-voice-library-files (list f1 f2))
           (sxmml-voice-library-export-file f1))
      (sxmml-voice-test-write-file f1 ";; -*- coding: utf-8-unix -*-\n")
      (sxmml-voice-test-write-file f2 sxmml-voice-test-sample-sxv)
      ;; 数値 ID 8 は @86 には誤一致せず @8 にのみ一致する
      (with-temp-buffer
        (sxmml-mode)
        (insert "(define !eight \"@8v110q3 Mf\")\n"
                "(define !eighty-six \"@86v115q4 Mf\")\n"
                "(define-opn-voice 8 (0 7)\n"
                "  (31 0 0 0 0 25 0 1 0 0)\n"
                "  (31 0 0 0 0 25 0 1 0 0)\n"
                "  (31 0 0 0 0 25 0 1 0 0)\n"
                "  (31 0 0 0 0 25 0 1 0 0))\n")
        (goto-char (point-max))
        (search-backward "(define-opn-voice")
        (sxmml-voice-export)
        (let ((draft (buffer-string)))
          (should (string-match-p "(opn-voice voice-8" draft))
          (should (string-match-p "(eight \"v110q3 Mf\")" draft))
          (should-not (string-match-p "eighty-six" draft)))
        ;; nil 混入は字句レベルで拒否される
        (save-excursion
          (goto-char (point-min))
          (search-forward "(tags)")
          (replace-match "(tags nil)"))
        (should-error (sxmml-voice-export-commit) :type 'user-error)
        ;; nil を直し、代わりに文字列内の "nil" は許可されること、ただし範囲外 AL=9 は拒否
        (save-excursion
          (goto-char (point-min))
          (search-forward "(tags nil)")
          (replace-match "(tags)")
          (search-forward "(note \"\")")
          (replace-match "(note \"contains nil and t\")")
          (search-forward "(000 007)")
          (replace-match "(009 007)"))
        (should-error (sxmml-voice-export-commit) :type 'user-error)
        ;; 範囲を戻し、後続ファイル f2 に存在する lead-synthe と同名にすると隠蔽警告が出る
        (save-excursion
          (goto-char (point-min))
          (search-forward "(009 007)")
          (replace-match "(000 007)")
          (goto-char (point-min))
          (search-forward "voice-8")
          (replace-match "lead-synthe"))
        (let ((prompted nil))
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (msg) (push msg prompted) nil)))
            (should-not (sxmml-voice-export-commit)))
          (should (cl-some (lambda (m) (string-match-p "second\\.sxv" m)) prompted)))
        ;; [ ] や # や t の混入も字句レベルで拒否される
        (dolist (bad '("(tags t)" "(tags [a])" "(tags #t)"))
          (save-excursion
            (goto-char (point-min))
            (re-search-forward "(tags[^)\n]*)")
            (replace-match bad))
          (should-error (sxmml-voice-export-commit) :type 'user-error))
        (sxmml-voice-export-cancel)))))

(ert-deftest sxmml-voice-export-scheme-expr-11val-and-modified-target ()
  (sxmml-voice-test-with-temp-dir dir
    (let* ((f1 (expand-file-name "lib.sxv" dir))
           (sxmml-voice-library-files (list f1))
           (sxmml-voice-library-export-file f1))
      (sxmml-voice-test-write-file f1 ";; -*- coding: utf-8-unix -*-\n")
      ;; 11 値 (seg=8, am=1) は 11 値のまま保持され、AM 位置が崩れない
      (with-temp-buffer
        (sxmml-mode)
        (insert "(define-opn-voice seg-tone (4 7)\n"
                "  (28 0 0 0 0 25 0 1 3 8 1)\n"
                "  (22 9 1 7 1 4 0 5 7 0 0)\n"
                "  (25 0 0 0 0 42 0 1 0 0 0)\n"
                "  (25 9 1 7 1 0 1 1 0 0 0))\n")
        (goto-char (point-min))
        (sxmml-voice-export)
        (let ((draft (buffer-string)))
          (should (string-match-p "seg  am" draft))
          (should (string-match-p "(  028 000 000 000 000 025 000 001 003 008 001)" draft)))
        ;; 保存先が別バッファで未保存編集中の場合は確認プロンプトで中止できる
        (let ((tbuf (find-file-noselect f1)))
          (unwind-protect
              (progn
                (with-current-buffer tbuf
                  (goto-char (point-max))
                  (insert ";; unsaved edit\n"))
                (let ((asked nil))
                  (cl-letf (((symbol-function 'y-or-n-p)
                             (lambda (msg) (push msg asked) nil)))
                    (should-not (sxmml-voice-export-commit)))
                  (should (cl-some (lambda (m) (string-match-p "未保存の変更" m)) asked))))
            (with-current-buffer tbuf
              (set-buffer-modified-p nil)
              (kill-buffer tbuf))))
        (sxmml-voice-export-cancel))
      ;; Scheme 式を含む音色は異常終了せず警告付きで確認バッファへ渡る
      (with-temp-buffer
        (sxmml-mode)
        (insert "(define-opn-voice expr-tone (4 7)\n"
                "  (28 0 0 0 0 (+ 20 5) 0 1 3 0)\n"
                "  (22 9 1 7 1 4 0 5 7 0)\n"
                "  (25 0 0 0 0 42 0 1 0 0)\n"
                "  (25 9 1 7 1 0 1 1 0 0))\n")
        (goto-char (point-min))
        (sxmml-voice-export)
        (let ((draft (buffer-string)))
          (should (string-match-p "Scheme 式" draft))
          (should (string-match-p (regexp-quote "(+ 20 5)") draft)))
        (sxmml-voice-export-cancel)))))

(ert-deftest sxmml-voice-insert-nil-format-and-far-local-variables ()
  (sxmml-voice-test-with-temp-dir dir
    (let* ((f (expand-file-name "lib.sxv" dir))
           (sxmml-voice-library-files (list f))
           (sxmml-voice-preset-name-format nil))
      (sxmml-voice-test-write-file f sxmml-voice-test-sample-sxv)
      (with-temp-buffer
        (sxmml-mode)
        ;; 末尾 3,000 文字より前にあるファイルローカル変数ブロックは無視して末尾へ挿入
        (insert (concat ";; Local " "Variables:\n")
                ";; End:\n"
                (make-string 3200 ?\n)
                "(mml A \"c8\")\n")
        (goto-char (point-min))
        (sxmml-voice--insert-into-buffer (current-buffer) 'lead-synthe '(default) nil)
        (let ((text (buffer-string)))
          (should-not (string-match-p "(define !" text))
          (should (string-match-p "(mml A \"c8\")\n\n(define-opn-voice lead-synthe" text)))))))

(ert-deftest sxmml-voice-case-sensitivity-and-boundaries ()
  ;; 大文字 ID は拒否される (case-fold-search が t でも)
  (let ((case-fold-search t))
    (should-not (sxmml-voice--valid-id-p 'Lead-1))
    (should-not (sxmml-voice--valid-id-p 'A))
    (should (sxmml-voice--valid-id-p 'lead-1))
    ;; M{...} / H{...} は大文字のみ抽出（小文字 m/h は無視）
    (should (equal (sxmml-voice--extract-lfo-refs '((default . "m{bad A} h{bad2} M{vib A} H{osc1}")))
                   '(vib osc1)))
    ;; 数値トークン末尾 1 文字が消えないこと・大文字小文字を区別すること
    (should (equal (sxmml-voice--match-and-strip-voice-token "@8c" 8) "c"))
    (should (equal (sxmml-voice--match-and-strip-voice-token "v110 @8x" 8) "v110 x"))
    (should (equal (sxmml-voice--match-and-strip-voice-token "@8" 8) ""))
    (should-not (sxmml-voice--match-and-strip-voice-token "@{LEAD} v100" 'lead))
    ;; !nil / !t から禁止キーを生成しない
    (should (eq (sxmml-voice--derive-preset-key "!nil" "foo" '("!" . "")) 'default))
    (should (eq (sxmml-voice--derive-preset-key "!t" "foo" '("!" . "")) 'default)))
  ;; 未知トップレベル要素内の大文字 T / NIL は禁止リテラルと誤認されない
  (sxmml-voice-test-with-temp-dir dir
    (let* ((f (expand-file-name "upper.sxv" dir))
           (sxmml-voice-library-files (list f)))
      (sxmml-voice-test-write-file
       f
       "(other-form T NIL)\n(opn-voice valid-tone (voice (0 7) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0)))\n")
      (should (= 1 (length (plist-get (sxmml-voice--load-catalog) :voices))))
      ;; 一方で大文字 ID の opn-voice は拒否される
      (sxmml-voice-test-write-file
       f
       "(opn-voice Bad-ID (voice (0 7) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0)))\n")
      (should-error (sxmml-voice--load-catalog) :type 'user-error))))

(ert-deftest sxmml-voice-insert-spacing-line-number-and-edge-positions ()
  (sxmml-voice-test-with-temp-dir dir
    (let* ((f (expand-file-name "lib.sxv" dir))
           (sxmml-voice-library-files (list f))
           (sxmml-voice-preset-name-format "!%s"))
      (sxmml-voice-test-write-file f sxmml-voice-test-sample-sxv)
      ;; 小文字 Local variables: でも case-fold-search nil 環境下で検出でき、空行が増殖しない
      (with-temp-buffer
        (sxmml-mode)
        (setq-local case-fold-search nil)
        (insert "(mml A \"c8\")\n\n"
                (concat ";; Local " "variables:\n")
                ";; coding: utf-8\n"
                ";; End:\n")
        (goto-char (point-min))
        (sxmml-voice--insert-into-buffer (current-buffer) 'lead-synthe '(default) nil)
        (let ((text (buffer-string)))
          (should-not (string-match-p "\n\n\n" text))
          (should (string-match-p
                   (concat "))\n\n;; Local " "variables:\n")
                   text))))
      ;; バッファ末尾 (point-max) にカーソルがある状態で挿入しても前行に連結せず、報告行番号も正確
      (with-temp-buffer
        (sxmml-mode)
        (insert "(mml A \"c8\")\n")
        (goto-char (point-max))
        (let (last-msg)
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args) (setq last-msg (apply #'format fmt args)))))
            (sxmml-voice--insert-into-buffer (current-buffer) 'lead-synthe '(default) nil))
          (should (string-prefix-p "(mml A \"c8\")\n(define !lead-synthe " (buffer-string)))
          (should (string-match-p "定義: L4" last-msg))))
      ;; 空バッファでもプリセットと音色定義の間に空行が入る
      (with-temp-buffer
        (sxmml-mode)
        (sxmml-voice--insert-into-buffer (current-buffer) 'lead-synthe '(default) nil)
        (should (string-match-p "(define !lead-synthe [^\n]+\n\n(define-opn-voice lead-synthe" (buffer-string)))))))

(ert-deftest sxmml-voice-export-validation-and-resource-safety ()
  (sxmml-voice-test-with-temp-dir dir
    (let* ((f1 (expand-file-name "first.sxv" dir))
           (f2 (expand-file-name "second.sxv" dir))
           (sxmml-voice-library-files (list f1 f2))
           (sxmml-voice-library-export-file f1))
      (sxmml-voice-test-write-file f1 sxmml-voice-test-sample-sxv)
      (sxmml-voice-test-write-file f2 ";; -*- coding: utf-8-unix -*-\n")
      ;; AL/FB に Scheme 式を含んでもクラッシュせず警告付きで確認バッファへ渡る
      (with-temp-buffer
        (sxmml-mode)
        (insert "(define-opn-voice expr-alfb ((+ 2 2) 7)\n"
                "  (28 0 0 0 0 25 0 1 3 0)\n"
                "  (22 9 1 7 1 4 0 5 7 0)\n"
                "  (25 0 0 0 0 42 0 1 0 0)\n"
                "  (25 9 1 7 1 0 1 1 0 0))\n")
        (goto-char (point-min))
        (sxmml-voice-export)
        (should (string-match-p (regexp-quote "((+ 2 2) 007)") (buffer-string)))
        (should (string-match-p "Scheme 式" (buffer-string)))
        (sxmml-voice-export-cancel))
      ;; 12 値 (dt2=2, seg=0, am=1) と 10 値が混在したとき全 4 OP が 12 値列へ揃う
      (with-temp-buffer
        (sxmml-mode)
        (insert "(define-opn-voice dt2-tone (4 7)\n"
                "  (28 0 0 0 0 25 0 1 3 2 0 1)\n"
                "  (22 9 1 7 1 4 0 5 7 0)\n"
                "  (25 0 0 0 0 42 0 1 0 0)\n"
                "  (25 9 1 7 1 0 1 1 0 1))\n")
        (goto-char (point-min))
        (sxmml-voice-export)
        (let ((draft (buffer-string)))
          (should (string-match-p "dt2 seg  am" draft))
          (should (string-match-p "(  028 000 000 000 000 025 000 001 003 002 000 001)" draft))
          (should (string-match-p "(  025 009 001 007 001 000 001 001 000 000 000 001)" draft)))
        (sxmml-voice-export-cancel))
      ;; ドット対・空リスト ()・未知フィールド・重複プリセットキーを user-error で拒否
      (with-temp-buffer
        (sxmml-mode)
        (insert "(define-opn-voice lead-synthe (4 7)\n"
                "  (28 0 0 0 0 25 0 1 3 0)\n"
                "  (22 9 1 7 1 4 0 5 7 0)\n"
                "  (25 0 0 0 0 42 0 1 0 0)\n"
                "  (25 9 1 7 1 0 1 1 0 0))\n")
        (goto-char (point-min))
        (sxmml-voice-export)
        (let ((orig (buffer-string)))
          (dolist (bad-edit '(("(tags)" . "(tags a . b)")
                              ("(tags)" . "()")
                              ("(category)" . "(categry lead)")
                              ("(presets)" . "(presets (default \"v100\") (default \"v110\"))")))
            (erase-buffer)
            (insert orig)
            (goto-char (point-min))
            (search-forward (car bad-edit))
            (replace-match (cdr bad-edit) t t)
            (should-error (sxmml-voice-export-commit) :type 'user-error))
          ;; 正しい内容に戻し、上書き確認で n を押したとき tbuf がリークしないこと
          (erase-buffer)
          (insert orig)
          (should-not (find-buffer-visiting f1))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
            (should-not (sxmml-voice-export-commit)))
          (should-not (find-buffer-visiting f1))
          ;; narrow-to-region 中の既存バッファに対しても重複させずインプレース置換できること
          (let ((tbuf (find-file-noselect f1)))
            (unwind-protect
                (progn
                  (with-current-buffer tbuf
                    (goto-char (point-min))
                    (narrow-to-region (point-min) (+ (point-min) 40)))
                  (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
                    (should (sxmml-voice-export-commit))))
              (when (buffer-live-p tbuf)
                (kill-buffer tbuf))))
          (let ((f1-text (sxmml-voice-test-read-file f1)))
            (should (= 1 (with-temp-buffer
                           (insert f1-text)
                           (how-many "(opn-voice lead-synthe\\_>" (point-min) (point-max))))))))
      ;; C-u 付き sxmml-voice-export で保存先ファイルを選択できる
      (with-temp-buffer
        (sxmml-mode)
        (insert "(define-opn-voice custom-dest (4 7)\n"
                "  (28 0 0 0 0 25 0 1 3 0)\n"
                "  (22 9 1 7 1 4 0 5 7 0)\n"
                "  (25 0 0 0 0 42 0 1 0 0)\n"
                "  (25 9 1 7 1 0 1 1 0 0))\n")
        (goto-char (point-min))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) f2)))
          (sxmml-voice-export t))
        (should (equal sxmml-voice--export-target-file f2))
        (sxmml-voice-export-cancel)))))

(ert-deftest sxmml-voice-browser-edge-cases ()
  (sxmml-voice-test-with-temp-dir dir
    (let* ((f (expand-file-name "edge.sxv" dir))
           (sxmml-voice-library-files (list f)))
      (sxmml-voice-test-write-file
       f
       "(lfo-preset vib-std (backends (pmd 12 1 7 3) (mucom88 12 2 9 3)))
        (opn-voice alt-only
          (presets (bright \"v110 M{missing-lfo A} Mt\"))
          (voice (0 7) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0)))
        (opn-voice no-preset
          (voice (0 7) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0)))
        (opn-voice with-vib
          (presets (default \"v110 M{vib-std A} Mt\"))
          (voice (0 7) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0 0)))")
      (with-temp-buffer
        (sxmml-mode)
        (setq-local sxmml-default-mode "mucom88")
        (let ((orig-buf (current-buffer)))
          (sxmml-voice-browse)
          ;; ブラウザ上で再起動しても source-buffer が壊れない
          (sxmml-voice-browse)
          (should (eq sxmml-voice--source-buffer orig-buf))
          ;; alt-only で未登録 LFO 挿入 -> user-error かつブラウザは閉じない
          (goto-char (point-min))
          (while (and (not (eobp)) (not (eq (tabulated-list-get-id) 'alt-only)))
            (forward-line 1))
          (should-error (sxmml-voice-browser-insert-lfo) :type 'user-error)
          (should (eq major-mode 'sxmml-voice-browser-mode))
          ;; P で空選択 -> user-error かつブラウザは閉じない
          (cl-letf (((symbol-function 'completing-read-multiple) (lambda (&rest _) nil)))
            (should-error (sxmml-voice-browser-insert-presets) :type 'user-error))
          (should (eq major-mode 'sxmml-voice-browser-mode))
          ;; with-vib で l -> target-buffer の sxmml-default-mode ("mucom88") が既定候補になる
          (goto-char (point-min))
          (while (and (not (eobp)) (not (eq (tabulated-list-get-id) 'with-vib)))
            (forward-line 1))
          (let (captured-default)
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_p _c &optional _pr _rm _ii _h def)
                         (setq captured-default def)
                         (or def "pmd"))))
              (sxmml-voice-browser-insert-lfo))
            (should (equal captured-default "mucom88")))
          (should (eq (current-buffer) orig-buf))
          (should (string-match-p "(define-lfo vib-std '(12 2 9 3))" (buffer-string)))
          ;; default なし音色 alt-only の RET -> 先頭プリセット bright が選ばれる
          (sxmml-voice-browse)
          (goto-char (point-min))
          (while (and (not (eobp)) (not (eq (tabulated-list-get-id) 'alt-only)))
            (forward-line 1))
          (sxmml-voice-browser-insert-default)
          (should (string-match-p "(define !alt-only-bright \"@{alt-only} v110 M{missing-lfo A} Mt\")" (buffer-string)))
          ;; プリセットなし音色 no-preset の RET -> 音色のみ末尾挿入
          (sxmml-voice-browse)
          (goto-char (point-min))
          (while (and (not (eobp)) (not (eq (tabulated-list-get-id) 'no-preset)))
            (forward-line 1))
          (sxmml-voice-browser-insert-default)
          (should (string-match-p "(define-opn-voice no-preset" (buffer-string))))))))
