(use gauche.test)
(use file.util)
(use srfi.1)
(use srfi.13)
(use gauche.charconv)
(use sxmml)

(test-start "sxmml.backend.mucom88-source")
(use sxmml.backend.mucom88)
(use sxmml.backend.mucom88-source)
(test-module 'sxmml.backend.mucom88-source)

(let1 dir (sys-mkdtemp (build-path (temporary-directory) "sxmml-mucom88"))
  (define path (build-path dir "out.muc"))
  (define (op tl) (list 31 10 0 7 1 tl 0 1 0))
  (define (render setup :key (optimize 0) (jobs 1))
    (parameterize ([sxmml-environment (make <sxmml-environment>)])
      (sxmml-mode-select! 'mucom88)
      (setup)
      (let1 res (sxmml-mucom88-source-output
                 (make-sxmml-output-environment (sxmml-environment)
                                                :output path :optimize optimize :jobs jobs))
        (values (file->string path :encoding "cp932") res))))
  (define (has text . fragments)
    (every (^[fragment] (boolean (string-contains text fragment))) fragments))
  (unwind-protect
      (begin
        ;; 1. メタデータ・CP932・CRLF・FM音色書式1・yTL・デフォルト音長
        (receive (text res)
            (render
             (^[]
               (define-metadata title "日本語曲名")
               (define-metadata composer "作曲者")
               (define-metadata author "作者")
               (define-metadata date "2026/11/30")
               (define-metadata memo '("一行目" "二行目"))
               (define-metadata pcmfile "mucompcm.bin")
               (define-metadata driver "mucom88")
               (sxmml-opn-voice-set! 'lead '(4 3) (op 20) (op 21) (op 22) (op 23))
               (mml A "t120 @{lead} v100 o4 c8 d8 e8 r8")))
          (test* "CRLFとヘッダタグ（引用符なし）・FM音色書式1（@1・FB,AL）・yTL出力" #t
                 (has text
                      "#title 日本語曲名\r\n"
                      "#composer 作曲者\r\n"
                      "#author 作者\r\n"
                      "#date 2026/11/30\r\n"
                      "#comment 一行目\r\n"
                      "#comment 二行目\r\n"
                      "#pcm mucompcm.bin\r\n"
                      "#driver mucom88\r\n"
                      "  @1\r\n  3,4\r\n"
                      "  31,10,0,7,1,20,0,1,0\r\n"
                      "  31,10,0,7,1,23,0,1,0\r\n"
                      "A C96 %12 "
                      "T120"
                      "@1"
                      "yTL,2,48yTL,4,50"
                      "o4cder"))
          (test* "戻り値の出力先とトラック名" (list path #t)
                 (list (slot-ref res 'output) (boolean (memq 'A (slot-ref res 'track-names))))))

        ;; 2. 4音源のパート写像（FM D->H, SSG G->D, ADPCM J->K, Rhythm L->G）と各コマンド
        (receive (text _)
            (render
             (^[]
               (sxmml-opn-voice-set! 'v1 '(0 0) (op 10) (op 10) (op 10) (op 10))
               (define-lfo 0 '(10 1 12 4))
               (define-envelope 0 '(255 255 255 200 0 10))
               (define-pcm-voice kick 1)
               (mml D "@{v1} v127 p3 q2 D-5 c8&d8")
               (mml G "@0 E0 P3 w15 v12 v*2 v*-1 M0 c8 Mf d8")
               (mml J "@{kick} v100 ) ( o1 c8 d8")
               (rhythm L "V60 vb20 vs25 pb1 ps2 @b8 @bs8 r8"))
             :optimize 1)
          (test* "各音源の出力パートと固有コマンド" #t
                 (has text
                      "H C96 %12 @1p3q2D-5yTL,4,10o4c&d\r\n"
                      "D C96 %12 @0E255,255,255,200,0,10P3w15v13M10,1,12,4o4cMF0d\r\n"
                      "K C96 %12 @1v100o1cd\r\n"
                      "G C96 %12 v60,20,25,0,0,0,0p16p33@1c@3cr\r\n")))

        ;; 3. LFO の Mf M0 -> MF0 M...MF0 と M0 Mt -> M...
        (receive (text _)
            (render
             (^[]
               (define-lfo 0 '(10 1 12 4))
               (define-lfo 1 '(5 1 6 2))
               (mml G "Mf M0 c8 M1 Mt d8")))
          (test* "OFF状態のMにはMF0を補い、直後のMtとは統合する" #t
                 (has text "MF0M10,1,12,4MF0o4cM5,1,6,2d")))

        ;; 4. ポルタメント（±1オクターブ、後続のオクターブ更新、2オクターブ差エラー）
        (receive (text _)
            (render (^[] (mml G "o4 /{c >d}8 c8 o4 c8 /{d <c}8 c8")))
          (test* "ポルタメントと後続オクターブ追跡" #t
                 (has text "o4{c%12>d}c<c{d%12<c}c")))
        (test* "2オクターブ以上のポルタメントはエラー" (test-error <sxmml-value-error>)
               (render (^[] (mml G "o4 /{c >>d}8"))))
        (receive (text _)
            (render (^[] (rhythm L "@c8 !c @c8 !{bs} @h8 !{bscthi} @h8")))
          (test* "リズムダンプ!はy$10,$<80+mask> (末尾空白付き)で出力し発音マスクを維持する" #t
                 (has text "G C96 %12 @4cy$10,$84 cy$10,$83 @8cy$10,$BF c\r\n")))
        (test* "楽器ビットが空の異常なリズムダンプはエラー" (test-error <sxmml-value-error>)
               (parameterize ([sxmml-environment (make <sxmml-environment>)])
                 (sxmml-mode-select! 'mucom88)
                 (let1 tr (sxmml-track-get 'L)
                   (slot-set! tr 'compiled-data (list (make <sxmml-rhythm-dump>))))
                 (sxmml-mucom88-source-output
                  (make-sxmml-output-environment (sxmml-environment) :output path :optimize 0))))

        ;; L 跨ぎの FM @+v+v* 遅延 yTL 出力と #driver mucom88EM
        (receive (text _)
            (render
             (^[]
               (define-metadata driver "mucom88EM")
               (sxmml-opn-voice-set! 'v1 '(0 0) (op 10) (op 10) (op 10) (op 10))
               (sxmml-opn-voice-set! 'v2 '(4 0) (op 10) (op 20) (op 10) (op 15))
               (mml C "@{v1} v108 c8 L @{v2} v115 q3 v*-6 d8 @{v1} v107 e8"))
             :optimize 1)
          (test* "L先頭の@+v+v*で不要な旧音量yTLを出さず、#driver mucom88EMも出力する" #t
                 (has text
                      "#driver mucom88EM\r\n"
                      "C C96 %12 @1yTL,4,29o4cL@2q3yTL,2,38yTL,4,33o4d@1yTL,4,30e\r\n")))

        ;; 5. 255超の音符・休符・リズム発音の分割
        (receive (text _)
            (render
             (^[]
               (mml G "o4 c%300 r%300")
               (rhythm L "@b%300")))
          (test* "255超の音符は&分割、休符はr分割、リズムは再発音しないようc%255r%45分割" #t
                 (has text "o4c%255&c%45r%255r%45" "@1c%255r%45")))

        ;; 6. 反復の脱出（/）と L、および行折り返し（512バイト未満維持）
        (receive (text _)
            (render
             (^[]
               (mml G (string-concatenate (make-list 80 "c8d8")))
               (mml H "[c8:d8]2 L e8")))
          (test* "反復脱出/とLの出力" #t (has text "E C96 %12 [o4c/o4d]2Lo4e\r\n"))
          (test* "長いトラックは512バイト未満の複数行へ折り返す" '(#t #t)
                 (let1 d-lines (filter (cut string-prefix? "D " <>) (string-split text "\r\n"))
                   (list (> (length d-lines) 1)
                         (every (^[l] (< (string-size l) 512)) d-lines)))))

        ;; 7. 分解能の上限（63 OK / 64 エラー）
        (receive (text _)
            (render (^[] (sxmml-resolution 63) (mml G "c4")))
          (test* "resolution 63 -> C252" #t (has text "D C252 %63 o4c\r\n")))
        (test* "resolution 64 は C256 超過でエラー" (test-error <sxmml-value-error>)
               (render (^[] (sxmml-resolution 64) (mml G "c4"))))

        ;; 8. 並列圧縮と逐次圧縮のバイト一致（Q-03）および失敗時の既存ファイル保持（Q-02）
        (let ()
          (define (setup)
            (sxmml-opn-voice-set! 'v1 '(0 0) (op 10) (op 10) (op 10) (op 10))
            (mml A "@{v1}v100 c8d8c8d8c8d8c8d8")
            (mml G "v10 e8f8e8f8e8f8e8f8"))
          (render setup :optimize 4 :jobs 1)
          (let1 seq (file->bytevector path)
            (render setup :optimize 4 :jobs 2)
            (test* "O4の逐次・並列出力がバイト一致する" #t (equal? seq (file->bytevector path)))))

        (with-output-to-file path (^[] (display "existing")))
        (test* "生成失敗時に既存ファイルを変更しない" '(#t "existing")
               (list (guard (e [(sxmml-error? e) #t])
                       (render (^[] (mml A "@{missing}c8")))
                       #f)
                     (file->string path)))

        ;; 9. 出力先 #f はエラー
        (test* "出力先#fはエラー" (test-error <sxmml-value-error>)
               (parameterize ([sxmml-environment (make <sxmml-environment>)])
                 (sxmml-mode-select! 'mucom88)
                 (sxmml-mucom88-source-output
                  (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0))))

        ;; 10. emit-relative-volume (-O 0)・Timer-B直接指定・SSG異常値・音長モード省略・ネイティブ改名出力・LFO混在O2・rhythm-emit混入
        (receive (text _)
            (render
             (^[]
               (mml G "T200 v10 ) c8 ( d8 v*2 e8 v*-2 f8 v*0 g8")
               (mml J "v100 ) c8 ( d8 v*1 e8 v*-1 f8 v*0 g8"))
             :optimize 0)
          (test* "Timer-B直接指定とSSG/ADPCMの相対音量出力（O0）" #t
                 (has text
                      "D C96 %12 t200v10)o4c(d)2e(2fg\r\n"
                      "K C96 %12 v100)16o4c(16d)e(fg\r\n")))

        (test* "SSG @16 は範囲外エラー" (test-error <sxmml-value-error>)
               (render (^[] (mml G "@16 c8"))))
        (test* "音域外(o0c)はエラー" (test-error <sxmml-value-error>)
               (render (^[] (mml G "o0 c8"))))
        (test* "音域外(o9c)はエラー" (test-error <sxmml-value-error>)
               (render (^[] (mml G "o9 c8"))))

        (receive (text _)
            (render (^[] (mml G "o4 c%300")))
          (test* "1..255 ticksの音長がないトラックは既定音長(%n)を省略する" #t
                 (has text "D C96 o4c%255&c%45\r\n")))

        (receive (text _)
            (render
             (^[]
               (sxmml-mucom88-tracks-rename-native!)
               (sxmml-opn-voice-set! 'v1 '(0 0) (op 10) (op 10) (op 10) (op 10))
               (mml H "@{v1} v127 c8")
               (mml D "v10 d8")
               (mml K "v100 e8")
               (rhythm G "V60 vb20 @b8"))
             :optimize 1)
          (test* "sxmml-mucom88-tracks-rename-native!後のネイティブ名記述から.mucを生成できる" #t
                 (has text
                      "H C96 %12 @1yTL,4,10o4c\r\n"
                      "D C96 %12 v10o4d\r\n"
                      "K C96 %12 v100o4e\r\n"
                      "G C96 %12 v60,20,0,0,0,0,0@1c\r\n")))

        (receive (text _)
            (render
             (^[]
               (define-lfo 0 '(10 1 12 4))
               (define-lfo 1 '(5 1 6 2))
               (mml G "M0 Mf c8 Mt{A} d8 Mf e8")
               (mml H "M0 c8 M{1 A} d8 M0 e8"))
             :optimize 2)
          (test* "O2でLFOチャネル#fとAの混在が正しく出力される" #t
                 (has text
                      "D C96 %12 M10,1,12,4MF0o4cMF1dMF0e\r\n"
                      "E C96 %12 M10,1,12,4o4cM5,1,6,2dM10,1,12,4e\r\n")))

        (for-each
         (^[delta]
           (test* (format #f "通常トラックへのrhythm-emit混入(K~d)はsxmml-value-error" delta)
                  (test-error <sxmml-value-error>)
                  (parameterize ([sxmml-environment (make <sxmml-environment>)])
                    (sxmml-mode-select! 'mucom88)
                    (let1 tr (sxmml-track-get 'G)
                      (slot-set! tr 'compiled-data
                                 (list (make <sxmml-mml-transpose> :value delta)
                                       (make <sxmml-rhythm-emit> :value #t :ticks 12 :bass #t))))
                    (sxmml-mucom88-source-output
                     (make-sxmml-output-environment (sxmml-environment) :output path :optimize 0)))))
         '(0 2))

        ;; 11. ハードウェア LFO 出力（y$22, H, ソフト LFO 併用, 他トラック自動補完, 最適化等価性, 並列経路）(#223)
        (receive (text _)
            (render
             (^[]
               (sxmml-opn-voice-set! 'v1 '(0 0) (op 10) (op 10) (op 10) (op 10))
               (define-lfo soft '(10 1 12 4))
               (define-lfo osc5 opna-osc '(1 5))
               (define-lfo off opna-osc '(0 0))
               (define-lfo vib hardware '(3 2))
               ;; FM1 (パートA): H単独、統合、ソフトLFO併用、Mf、全体OFF
               (mml A "@{v1} v127 p3 H{osc5} c8 M{vib hardware} M{soft A} d8 Mf{hardware} e8 H{off} f8")
               ;; FM4 (パートH、Port 1): トラック内H省略で曲全体の単一speed(5)を自動補完
               (mml D "@{v1} v127 M{vib hardware} c8 Mf{hardware} d8"))
             :optimize 0)
          (test* "FM1とFM4のハードウェアLFO（y$22・H統合・ソフトLFO併用・自動補完・Mf・OFF）を出力する" #t
                 (has text
                      "A C96 %12 @1p3y$22,$0D yTL,4,10o4cH5,3,2M10,1,12,4dH5,0,0ey$22,$00 f\r\n"
                      "H C96 %12 @1H5,3,2yTL,4,10o4cH5,0,0d\r\n")))

        ;; H{osc} + M{vib hardware} 統合ゴールデンと @/p/yTL とのフラッシュ順
        (receive (text _)
            (render
             (^[]
               (sxmml-opn-voice-set! 'v1 '(0 0) (op 10) (op 10) (op 10) (op 10))
               (define-lfo osc0 opna-osc '(1 0))
               (define-lfo osc7 opna-osc '(1 7))
               (define-lfo vib hardware '(7 3))
               (mml A "@{v1} v100 p3 H{osc0} M{vib hardware} c8 H{osc7} d8"))
             :optimize 0)
          (test* "y$22境界値(0x08/0x0F)と@・p・H・yTLのフラッシュ順ゴールデン" #t
                 (has text "A C96 %12 @1p3H0,7,3yTL,4,37o4cy$22,$0F d\r\n")))

        ;; -O 0 と -O 1〜4, -O 9 で反例a/bおよび重複M{v hardware}を含む出力が等価であること
        (let ()
          (define (setup)
            (sxmml-opn-voice-set! 'v1 '(0 0) (op 10) (op 10) (op 10) (op 10))
            (define-lfo osc5 opna-osc '(1 5))
            (define-lfo osc3 opna-osc '(1 3))
            (define-lfo v1 hardware '(3 2))
            (define-lfo v2 hardware '(5 1))
            (mml A "@{v1} v127 H{osc5} M{v1 hardware} Mt{hardware} M{v2 hardware} c8 M{v2 hardware} d8")
            (mml B "@{v1} v127 H{osc5} M{v1 hardware} H{osc3} c8"))
          (receive (base _) (render setup :optimize 0)
            (for-each
             (^[level]
               (receive (out _) (render setup :optimize level)
                 (test* #"ハードウェアLFO出力が -O 0 と -O ~level で一致する" base out)))
             '(1 2 3 4 9))))

        ;; 並列経路（-O 3 -j 2, 2トラック以上）で重複M{v hardware}が保持され逐次とバイト一致する
        (let ()
          (define (setup)
            (sxmml-opn-voice-set! 'v1 '(0 0) (op 10) (op 10) (op 10) (op 10))
            (define-lfo osc5 opna-osc '(1 5))
            (define-lfo v1 hardware '(3 2))
            (mml A "@{v1} v127 H{osc5} M{v1 hardware} c8 M{v1 hardware} d8 e8 f8")
            (mml D "@{v1} v127 M{v1 hardware} e8 M{v1 hardware} f8 g8 a8"))
          (receive (seq _) (render setup :optimize 3 :jobs 1)
            (receive (par _) (render setup :optimize 3 :jobs 2)
              (test* "並列-O 3 -j 2でも重複H5,3,2が残り逐次出力と一致する"
                     (list #t seq)
                     (list (has par
                                "A C96 %12 @1H5,3,2yTL,4,10o4cH5,3,2def\r\n"
                                "H C96 %12 @1H5,3,2yTL,4,10o4eH5,3,2fga\r\n")
                           par)))))

        ;; 有限反復の不動点維持判定（#229）
        (receive (text _)
            (render
             (^[]
               (sxmml-opn-voice-set! 'v1 '(0 0) (op 10) (op 10) (op 10) (op 10))
               (define-lfo osc5 opna-osc '(1 5))
               (define-lfo vib hardware '(3 2))
               (mml A "[@{v1} v127 o4c8 d8]3")
               (mml B "[H{osc5} M{vib hardware} o4c8 d8]3")
               (mml G "[K2 o4c8 d8]3 c8")
               (mml H "[r8 : K2 o4d8]2 c8")
               (rhythm L "[V50 @b8]3"))
             :optimize 0)
          (test* "不動点条件を満たす有限反復がMUCOM88ソースで[... ]Nのまま出力される" #t
                 (has text
                      "A C96 %12 [@1yTL,4,10o4cd]3\r\n"
                      "B C96 %12 [H5,3,2o4cd]3\r\n"
                      "D C96 %12 [o4de]3o4d\r\n"
                      "E C96 %12 [r/o4e]2o4d\r\n"
                      "G C96 %12 [v50,0,0,0,0,0,0@1c]3\r\n")))
        (receive (text _)
            (render
             (^[]
               (sxmml-opn-voice-set! 'v1 '(0 0) (op 10) (op 10) (op 10) (op 10))
               (define-lfo osc5 opna-osc '(1 5))
               (define-lfo vib hardware '(3 2))
               (mml A "H{osc5} M{vib hardware} o4c8 d8 e8 f8 H{osc5} M{vib hardware} o4c8 d8 e8 f8"))
             :optimize 3)
          (test* "-O 3で反復圧縮されたハードウェアLFO列が不動点維持で展開されず出力される" #t
                 (has text "A C96 %12 [H5,3,2o4cdef]2\r\n")))

        ;; Pass 2 のリズム音量・パンの不要再指定削除と複数楽器命令の部分削減 (#150)
        (receive (text _)
            (render (^[] (rhythm L "V50 vb20 @b8 V50 vb20 @b8")) :optimize 2)
          (test* "MUCOM88のO2で不要なリズム音量再指定を削除する" #t
                 (has text "G C96 %12 v50,20,0,0,0,0,0@1cc\r\n")))
        (receive (text _)
            (render (^[] (rhythm L "V50 vb20 vs25 pb1 ps2 @b8 V50 v{bs}20 p{bs}1 @bs8")) :optimize 2)
          (test* "MUCOM88のO2で複数楽器パンの部分削減と音量更新を正しく出力する" #t
                 (has text "G C96 %12 v50,20,25,0,0,0,0p16p33@1cv50,20,20,0,0,0,0p17@3c\r\n")))

        ;; ソフトウェア LFO 統一（#248）: 課題 2・課題 3・単独 Mf 保護・HW LFO 併用・rhythm 拒否
        (for-each
         (^[level]
           (receive (text _)
               (render (^[]
                         (define-lfo 0 '(10 1 12 4))
                         (mml G "Mf [M0 Mt v8 Mf c8 Mt]2"))
                       :optimize level)
             (test* #"MUCOM88のO~|level|で同一時刻スイッチ重複を含む反復がエラーなく出力される" #t
                    (has text "D C96 %12 MF0[M10,1,12,4v8MF0o4cMF1]2\r\n"))))
         '(0 1 2 3 4 9))
        (for-each
         (^[level]
           (receive (text _)
               (render (^[]
                         (define-lfo 0 '(10 1 12 4))
                         (define-lfo 1 '(20 2 8 6))
                         (mml G "M0 c8 Mt d8 M1 e8 Mf f8 M0 c8 Mt d8 M1 e8 Mf f8 M0 c8 Mt d8 M1 e8 Mf f8"))
                       :optimize level)
             (test* #"MUCOM88のO~|level|でM0/M1/Mf反復圧縮がON/OFF状態を保って出力される" #t
                    (has text
                         (if (< level 3)
                           "D C96 %12 M10,1,12,4o4cMF1dM20,2,8,6eMF0fM10,1,12,4MF0cMF1dM20,2,8,6eMF0fM10,1,12,4MF0cMF1dM20,2,8,6eMF0f\r\n"
                           "D C96 %12 M10,1,12,4[o4cMF1dM20,2,8,6eMF0f/M10,1,12,4MF0]3\r\n")))))
         '(0 3 4 9))
        (receive (text _)
            (render (^[]
                      (define-lfo 0 '(10 1 12 4))
                      (mml G "Mf c8 M0 Mt d8 Mf e8"))
                    :optimize 2)
          (test* "MUCOM88のO2でLFOセット後の単独Mfを誤削除せず出力する" #t
                 (has text "D C96 %12 MF0o4cM10,1,12,4dMF0e\r\n")))
        (receive (text _)
            (render (^[]
                      (sxmml-opn-voice-set! 'v1 '(0 0) (op 10) (op 10) (op 10) (op 10))
                      (define-lfo 0 '(10 1 12 4))
                      (define-lfo osc5 opna-osc '(1 5))
                      (define-lfo vib hardware '(3 2))
                      (mml A "@{v1} v127 H{osc5} M0 M{vib hardware} Mt c8"))
                    :optimize 2)
          (test* "MUCOM88の案BでHW LFOを跨いでソフトLFOスイッチを吸収し正しく出力する" #t
                 (has text "A C96 %12 @1M10,1,12,4H5,3,2yTL,4,10o4c\r\n")))
        (test* "リズムトラックへ直接ソフトLFO IRを注入するとunsupportedエラーになる"
               (test-error <sxmml-value-error>)
               (render (^[]
                         (define-lfo 0 '(10 1 12 4))
                         (sxmml-ir-register! (list (make <sxmml-mml-lfo> :value '|0| :channel #f)) 'L))
                       :optimize 0))
        ;; 最適化による隣接相対指定の合成値が 1 命令上限を超えると変換エラーになる
        (test* "MUCOM88 -O 1 でSSG相対音量の合成値が±15を超えるとエラーになる"
               '(#t #t)
               (list (receive (text _) (render (^[] (mml G "v*10 v*10 c8")) :optimize 0)
                       (has text ")10)10"))
                     (guard (e [(sxmml-value-error? e)
                                (boolean (string-contains (condition-message e) "invalid relative volume: 20"))]
                               [else #f])
                       (render (^[] (mml G "v*10 v*10 c8")) :optimize 1) #f)))
        (test* "MUCOM88 -O 1 で相対移調の合成値が127を超えるとエラーになる"
               '(#t #t)
               (list (receive (text _) (render (^[] (mml G "K-100 r8 K*64 K*64 o4c8")) :optimize 0)
                       (has text "D C96 %12 ro6e\r\n"))
                     (guard (e [(sxmml-value-error? e)
                                (boolean (string-contains (condition-message e) "invalid relative transpose: 128"))]
                               [else #f])
                       (render (^[] (mml G "K-100 r8 K*64 K*64 o4c8")) :optimize 1) #f))))
    (remove-directory* dir)))

(test-end :exit-on-failure #t)
