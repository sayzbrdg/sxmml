;;;
;;; sxmml全体の結合試験の検査
;;;

(use gauche.test)

(test-start "sxmml全体の結合試験")
(use sxmml)
(use sxmml.form)
(use sxmml.backend.pmd)
(use sxmml.backend.pmd-binary)
(use gauche.uvector)
(use gauche.process)
(use file.util)
(use test.helpers)

(let* ([sxlc-command (make-test-sxlc-command)]
       [workdir (sys-mkdtemp (build-path (temporary-directory) "sxmml-test"))])
  (define (work-file name) (build-path workdir name))
  ;; 作業ディレクトリ name に既存の生成物 out.mml と空のディレクトリ adir を置き、
  ;; text を書いた入力を -o output で変換して、終了値が 0 以外か、
  ;; ディレクトリの内容（名前と中身）が変換前と同じかを返す
  (define (run-failure-check name text output :optional (mode "pmd"))
    (let* ([dir (work-file name)]
           [source (build-path dir "in.sxl")]
           [snapshot (^[] (map (^f (let1 path (build-path dir f)
                                     (cons f (if (file-is-directory? path)
                                               (directory-list path :children? #t)
                                               (file->string path)))))
                               (directory-list dir :children? #t)))])
      (make-directory* (build-path dir "adir"))
      (with-output-to-file source (^[] (display text)))
      (with-output-to-file (build-path dir "out.mml") (^[] (display "existing output\n")))
      (let* ([before (snapshot)]
             [p (run-process `(,@sxlc-command
                               "-m" ,mode "-o" ,output ,source)
                             :directory dir :output :null :error :null :wait #t)])
        (list (not (zero? (process-exit-status p)))
              (equal? before (snapshot))))))
  ;; name.sxl に text を書いて返す
  (define (source-output name text)
    (rlet1 source (work-file #"~|name|.sxl")
      (with-output-to-file source (^[] (display text)))))
  ;; args を付けて sxlc を実行し、終了値と標準エラー出力の行のリストを返す
  (define (sxlc-status . args)
    (let* ([err (work-file "status.err")]
           [p (run-process `(,@sxlc-command ,@args)
                           :output :null :error err :wait #t)])
      (list (sys-wait-exit-status (process-exit-status p)) (file->string-list err))))
  ;; sxlc-status の結果から、終了値と、pattern に一致する標準エラー出力の行の有無を返す
  (define (status-and-message result pattern)
    (list (car result) (boolean (any pattern (cadr result)))))
  (unwind-protect
      (begin
        (test* "FMP7の改行を含む曲名は既存ファイルを保持して失敗する" '(#t #t)
               (run-failure-check "fmp-title" "(define-metadata title \"a\\nb\")" "out.mml" "fmp7"))
        (test* "MUCOM88の未定義音色は既存ファイルを保持して失敗する" '(#t #t)
               (run-failure-check "mucom-voice" "(mml A \"@{nosuch}c8\")" "out.mml" "mucom88"))
        ;; NSD.Lib の失敗時の生成物保護（Q-02）
        (dolist [c '(("nsdlib-fail-read" "(define-track lead :sound-source 'pulse)(mml lead \"c8\"" "out.mml" "NSD.Libの読み込み失敗")
                     ("nsdlib-fail-generate" "(define-track lead)(mml lead \"c8\")" "out.mml" "NSD.Libの生成失敗")
                     ("nsdlib-fail-no-dir" "(define-track lead :sound-source 'pulse)(mml lead \"c8\")" "nodir/out.nsd" "NSD.Libの出力先ディレクトリ不存在")
                     ("nsdlib-fail-dir" "(define-track lead :sound-source 'pulse)(mml lead \"c8\")" "adir" "NSD.Libの出力先がディレクトリ"))]
          (test* #"~(cadddr c)は既存ファイルとディレクトリの内容を変えない"
                 '(#t #t)
                 (run-failure-check (car c) (cadr c) (caddr c) "nsdlib")))
        ;; 失敗時の生成物 (#16)
        ;; 読み込み・生成・出力のいずれで失敗しても、0 以外の終了値で終了し、
        ;; 既存の生成物を変更せず、途中までの生成物や一時ファイルを残さないこと
        (dolist [c '(("fail-read" "(mml G \"c8\"" "out.mml" "a read error")
                     ("fail-generate" "(mml A \"@0c8\")" "out.mml" "an undefined voice")
                     ("fail-no-dir" "(mml G \"c8\")" "nodir/out.mml" "a missing output directory")
                     ("fail-dir" "(mml G \"c8\")" "adir" "an output path that is a directory"))]
          (test* #"~(cadddr c) fails without changing existing files"
                 '(#t #t)
                 (run-failure-check (car c) (cadr c) (caddr c))))
        ;; どちらのバックエンドでも、0回は構文解釈時に拒否し、既存の生成物を保つ (#106)
        (dolist [mode '("pmd" "pmd-binary")]
          (let* ([source (source-output #"repeat-zero-~mode" "(mml A \"[a:b]0\")")]
                 [output (work-file #"repeat-zero-~|mode|.out")])
            (with-output-to-file output (^[] (display "既存の生成物")))
            (test* #"~mode は0回を回数の誤りとして終了値1で拒否し、既存の生成物を保つ"
                   '(1 #t "既存の生成物")
                   (append (status-and-message (sxlc-status "-m" mode "-o" output source)
                                               #/invalid repeat count: 0/)
                           (list (file->string output))))))
      )
    (remove-directory* workdir)))

(let* ([sxlc-command (make-test-sxlc-command)]
       [workdir (sys-mkdtemp (build-path (temporary-directory) "sxmml-test"))])
  (define (work-file name) (build-path workdir name))
  (define (run-sxlc source . options)
    (let* ([status 0]
           [lines (process-output->string-list
                   `(,@sxlc-command ,@options ,source)
                   :error :merge
                   :on-abnormal-exit (^p (set! status (process-exit-status p))))])
      (list (sys-wait-exit-status status) lines)))
  ;; ファイル名と内容を比較して、既存ファイルの変更や一時ファイルの残留を検出する。
  (define (snapshot dir)
    (map (^[name] (let1 path (build-path dir name)
                  (cons name (if (file-is-directory? path)
                               (snapshot path)
                               (file->bytevector path)))))
         (sort (directory-list dir :children? #t) string<?)))
  (unwind-protect
      (begin
        (dolist [case '(("read" "(mml G \"c8\"" "out.m" "読み込み")
                       ("generate" "(mml A \"@{undefined}c8\")" "out.m" "生成")
                       ("missing-dir" "(mml G \"c8\")" "missing/out.m" "出力先の不存在")
                       ("directory" "(mml G \"c8\")" "adir" "出力先への rename")
                       ("note-range" "(mml A \"o8c>c\")" "out.m" "音高の範囲外")
                       ("size-limit" "(mml A \"c%20000000\")" "out.m" "大きさの上限"))]
          (let* ([dir (work-file (car case))]
                 [source (build-path dir "input.sxl")])
            (make-directory* (build-path dir "adir"))
            (with-output-to-file source (^[] (display (cadr case))))
            (with-output-to-file (build-path dir "out.m") (^[] (display "既存の生成物")))
            (let* ([before (snapshot dir)]
                   [result (run-sxlc source "-m" "pmd-binary"
                                     "-o" (build-path dir (caddr case)))])
              (test* #"~(cadddr case)の失敗は既存ファイルとディレクトリの内容を変えない"
                     '(1 #t)
                     (list (car result) (equal? before (snapshot dir)))))))
        ;; PMD（pmd / pmd-binary / pmd3 / pmd3-binary）と MUCOM88 の
        ;; 両対応ハードウェア LFO ソースを同一入力から変換できる (#223)
        (let* ([dir (work-file "hlfo-compat")]
               [source (build-path dir "hlfo.sxl")]
               [out-pmd (build-path dir "out.mml")]
               [out-pmd3 (build-path dir "out3.mml")]
               [out-bin (build-path dir "out.m")]
               [out-bin3 (build-path dir "out3.m")]
               [out-muc (build-path dir "out.muc")])
          (make-directory* dir)
          (with-output-to-file source
            (^[]
              (display "(define-lfo osc opna-osc '(1 5))\n")
              (display "(define-lfo off opna-osc '(0 0))\n")
              (display "(define-lfo vib hardware '(3 2))\n")
              (display "(mml A \"H{osc} M{vib hardware} c8 Mf{hardware} d8 Mt{hardware} e8 H{off} f8\")\n")
              (display "(mml B \"M{vib hardware} c8 Mf{hardware} d8\")\n")))
          (let ([r-pmd  (run-sxlc source "-m" "pmd" "-o" out-pmd)]
                [r-pmd3 (run-sxlc source "-m" "pmd3" "-o" out-pmd3)]
                [r-bin  (run-sxlc source "-m" "pmd-binary" "-o" out-bin)]
                [r-bin3 (run-sxlc source "-m" "pmd3-binary" "-o" out-bin3)]
                [r-muc  (run-sxlc source "-m" "mucom88" "-o" out-muc)])
            (define (track-bytes data index)
              (let ([start (+ 1 (u8vector-ref data (+ 1 (* index 2)))
                              (ash (u8vector-ref data (+ 2 (* index 2))) 8))]
                    [end (+ 1 (u8vector-ref data (+ 3 (* index 2)))
                            (ash (u8vector-ref data (+ 4 (* index 2))) 8))])
                (u8vector->list data start end)))
            (let ([expected-a '(#xe0 #x0d #xe1 #x23 #x30 #x0c #xe1 #x00 #x32 #x0c #xe1 #x23 #x34 #x0c #xe0 #x00 #x35 #x0c #x80)]
                  [expected-b '(#xe1 #x23 #x30 #x0c #xe1 #x00 #x32 #x0c #x80)]
                  [bin-data (file->bytevector out-bin)]
                  [bin3-data (file->bytevector out-bin3)])
              (test* "PMD・MUCOM88 両対応ハードウェア LFO ソースを全 5 モードで変換できる"
                     (list 0 0 0 0 0 #t #t expected-a expected-b expected-a expected-b #t)
                     (list (car r-pmd)
                           (car r-pmd3)
                           (car r-bin)
                           (car r-bin3)
                           (car r-muc)
                           (boolean (#/#1,5H3,2o4cH0,0dH3,2e#0f/ (file->string out-pmd)))
                           (boolean (#/#1,5H3,2o4cH0,0dH3,2e#0f/ (file->string out-pmd3)))
                           (track-bytes bin-data 0)
                           (track-bytes bin-data 1)
                           (track-bytes bin3-data 0)
                           (track-bytes bin3-data 1)
                           (let ([muc (file->string out-muc)])
                             (and (boolean (#/H5,3,2o4cH5,0,0dH5,3,2ey\$22,\$00 f/ muc))
                                  (boolean (#/B .*H5,3,2o4cH5,0,0d/ muc))))))))

        ;; PMD4 FM3EX と sxmml-pmd-slot-set! を .sxl ソースから直接使用して sxlc で変換できる
        (let* ([source (build-path workdir "fm3ex.sxl")]
               [out-pmd (build-path workdir "fm3ex.mml")]
               [out-bin (build-path workdir "fm3ex.m")])
          (call-with-output-file source
            (^[p]
              (display "(define-opn-voice v0 (6 0) (0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0))\n" p)
              (display "(define-opn-voice v1 (4 0) (0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0) (0 0 0 0 0 0 0 0 0))\n" p)
              (display "(define-track (fm3a fm3b) :sound-source 'fm3ex :volume-delta 4)\n" p)
              (display "(sxmml-pmd-slot-set! 'C '(1 2))\n" p)
              (display "(mml C \"@{v0} o4c8d8 @{v1} e8f8 @{v0} c8d8\")\n" p)
              (display "(sxmml-pmd-slot-set! 'fm3a '(3))\n" p)
              (display "(mml fm3a \"@{v0} o4c8d8\")\n" p)
              (display "(sxmml-pmd-slot-set! 'fm3a '(3 4))\n" p)
              (display "(mml fm3a \"@{v1} e8f8\")\n" p)
              (display "(sxmml-pmd-slot-set! 'fm3a '(3))\n" p)
              (display "(mml fm3a \"@{v0} c8d8\")\n" p)
              (display "(sxmml-pmd-slot-set! 'fm3b '(4))\n" p)
              (display "(mml fm3b \"@{v0} o4c8d8\")\n" p)
              (display "(sxmml-pmd-slot-set! 'fm3b '())\n" p)
              (display "(mml fm3b \"r4\")\n" p)
              (display "(sxmml-pmd-slot-set! 'fm3b '(4))\n" p)
              (display "(mml fm3b \"@{v0} c8d8\")\n" p)))
          (let ([r-pmd (run-sxlc source "-m" "pmd" "-O" "2" "-o" out-pmd)]
                [r-bin (run-sxlc source "-m" "pmd-binary" "-O" "2" "-o" out-bin)])
            (test* "sxlc で FM3EX と sxmml-pmd-slot-set! を pmd-source / pmd-binary へ -O 2 変換できる"
                   '(0 0 #t #t #t #t)
                   (let ([text (file->string out-pmd)]
                         [bin (file->bytevector out-bin)])
                     (list (car r-pmd)
                           (car r-bin)
                           (boolean (#/#FM3Extend XY/ text))
                           (boolean (#/Y l%12s8@0o4cds0r%24s8@0cd/ text))
                           (= (u8vector-ref bin 27) #xc6)
                           (> (u8vector-length bin) 80)))))))
      )
    (remove-directory* workdir)))

(test-end :exit-on-failure #t)
