(use gauche.test)
(use file.util)
(use srfi.13)
(use srfi.1)
(use gauche.charconv)
(use sxmml)
(test-start "sxmml.backend.fmp7-source")
(use sxmml.backend.fmp7-source)
(test-module 'sxmml.backend.fmp7-source)

(let1 dir (sys-mkdtemp (build-path (temporary-directory) "sxmml-fmp7"))
  (unwind-protect
      (parameterize ([sxmml-environment (make <sxmml-environment>)])
        (define-track lead :sound-source 'opn)
        (define-lfo 0 default '(8 2 1 24))
        (mml lead "M0 c8")
        (let* ([path (build-path dir "lfo.mwi")]
               [out (make-sxmml-output-environment (sxmml-environment) :output path :optimize 0)])
          (sxmml-fmp7-source-output out)
          (test* "M0 c8では先頭からLFOが有効" #t
                 (boolean (#/MPV8,2,1,24,0,1,0o4c#12/
                           (call-with-input-file path port->string :encoding "cp932"))))))
    (remove-directory* dir)))

(let1 dir (sys-mkdtemp (build-path (temporary-directory) "sxmml-fmp7"))
  (define path (build-path dir "out.mwi"))
  (define (render kind phrase :optional (setup (^[] #f)) (level 0))
    (parameterize ([sxmml-environment (make <sxmml-environment>)])
      (sxmml-track-set! 'lead :sound-source kind)
      (setup)
      (mml lead phrase)
      (sxmml-fmp7-source-output
       (make-sxmml-output-environment (sxmml-environment) :output path :optimize level))
      (file->string path :encoding "cp932")))
  (define (has text . fragments)
    (every (^[fragment] (boolean (string-contains text fragment))) fragments))
  (define (lfo-setup)
    (define-lfo 0 '(8 2 1 24))
    (define-lfo 1 '(0 1 2 3)))
  (unwind-protect
      (begin
        (parameterize ([sxmml-environment (make <sxmml-environment>)])
          (define (output)
            (sxmml-fmp7-source-output (make-sxmml-output-environment (sxmml-environment) :output path :optimize 0)))
          (define-track drums :part 'A0 :sound-source 'rhythm)
          (rhythm drums "@b8@s8")
          (define-track lead :sound-source 'ssg)
          (mml lead "c8")
          (let1 err (open-output-string)
            (test* "未対応のリズムを1回警告しA0を空ける"
                   '(("warning: fmp7-source: ignoring track drums (unsupported sound-source: rhythm)") (lead) #t)
                   (let1 result (parameterize ([current-error-port err]) (output))
                     (list (string-split (string-trim-right (get-output-string err)) "\n")
                           (slot-ref result 'track-names)
                           (has (file->string path) "PartSSG=A0" "'A0 o4c#12")))))
          (for-each (^[kind n] (dotimes [i n] (sxmml-track-set! (string->symbol (format #f "~a~a" kind i)) :sound-source kind)))
                    '(opm ssg) '(32 31))
          (test* "未対応音源は合計64の枠を使わない" 64
                 (parameterize ([current-error-port (open-output-string)])
                   (length (slot-ref (output) 'track-names)))))
        (parameterize ([sxmml-environment (make <sxmml-environment>)])
          (define (render-jobs level jobs)
            (sxmml-fmp7-source-output
             (make-sxmml-output-environment (sxmml-environment) :output path :optimize level :jobs jobs))
            (file->bytevector path))
          (define-track (a b) :sound-source 'pcm)
          (define-pcm-voice kick '("drums" 1))
          (define-pcm-voice snare '("drums" 2))
          (lfo-setup)
          (mml a "@{snare}v80[cc]3v80M0c8M0d8r8r8")
          (mml b "@{kick}v90ddv90Mfe8Mff8r8r8")
          (for-each (^[level]
                      (test* #"O~level で音色の初出順を含めて並列・逐次の生成物が一致" #t
                             (equal? (render-jobs level 1) (render-jobs level 2))))
                    '(3 4 9))
          (let1 text (begin (render-jobs 3 2) (file->string path :encoding "cp932"))
            (test* "並列経路でもO2の重複音量除去・休符結合とLFO保護が効く" #t
                   (and (has text "r#24"
                             "MPV8,2,1,24,0,1,0o4c#12MPV8,2,1,24,0,1,0o4d#12"
                             "SP0o4e#12SP0o4f#12")
                        (not (string-contains text "r#12r#12"))
                        (not (string-contains text "]3v80"))
                        (not (string-contains text "o4d#12v90")))))
          (sxmml-ir-register! (list (make <sxmml-mml-lfo> :channel 'X :value 'bad)) 'b)
          (test* "前処理のエラーにトラック名が付く" '("invalid LFO channel: X (expected A, B, C or D)" b)
                 (guard (e [(sxmml-value-error? e)
                            (list (condition-message e) (sxmml-track-context-track e))])
                   (render-jobs 4 2))))
        (test* "分解能とパート属性" #t (has (render 'opn "") "ClockCount=96" "VolumeExtend=1" "PartOPNA=A0"))
        (test* "音符・休符・相対音量" #t (has (render 'ssg "v8c8r8v*2v*-1v*0") "v8o4c#12r#12)2(1"))
        (test* "テンポ・パン・ゲート・デチューン・移調" #t
               (has (render 'opm "t120T130p128q3D4K2K*1K$1c8") "T120T130P128q3D4K2K)1o4c+#12"))
        (test* "範囲外音量にトラック情報を付ける" '("invalid v: 128 (expected an integer from 0 to 127)" lead)
               (guard (e [(sxmml-value-error? e)
                          (list (condition-message e) (sxmml-track-context-track e))])
                 (render 'opm "v128")))
        (test* "手作りのゲート値を検査する" (test-error <sxmml-value-error>)
               (render 'opn "" (^[] (sxmml-ir-register! (make <sxmml-mml-gate-time> :value 1.5) 'lead))))
        (test* "反復・タイ・ループ" #t (has (render 'opm "[c8:c8&c8]2Lr8") "[o4c#12/o4c#12&o4c#12]2Lr#12"))
        (test* "ポルタメントの後も絶対音程を使う" #t (has (render 'opn "/{c >g}4 o6d8") "o4c#24_o5go6d#12"))
        (test* "SSGミキサーとノイズ" #t (has (render 'ssg "P1P2P3w31") "m1,0m0,1m1,1w31"))
        (test* "PCMファイルの先頭・位置・直接指定" #t
               (has (render 'pcm "@0@1@2"
                      (^[] (define-metadata pcmfile '("drums1" "drums2"))
                           (define-pcm-voice 0 0) (define-pcm-voice 1 '(1 25))
                           (define-pcm-voice 2 '("kick" 65535))))
                    "'@ P 0,\"drums1\",i0" "'@ P 1,\"drums2\",i25" "'@ P 2,\"kick\",i65535"))
        (test* "FMP7の数値PCM名にも定義が必要" (test-error <sxmml-reference-error>) (render 'pcm "@0"))
        (test* "PCMファイル名にパスは指定できない" (test-error <sxmml-value-error>)
               (render 'pcm "@0" (^[] (define-pcm-voice 0 '("dir/drums" 0)))))
        (test* "SSGの固定プリセット" #t
               (has (render 'ssg
                      (string-concatenate (map (cut format #f "@{~a}" <>) '(square triangle1 triangle2 pulse1 pulse2 pulse3 pulse4 pulse5 pulse6 pulse7 pulse8 pulse9 sawtooth1 sawtooth2))))
                    "@0,0@1,1@1,2@2,1@2,2@2,3@2,4@2,5@2,6@2,7@2,8@2,9@3,1@3,2"))
        (test* "SSGに未定義の数値プリセット" (test-error <sxmml-reference-error>) (render 'ssg "@0"))
        (test* "FMでエンベロープを拒否" (test-error <sxmml-value-error>) (render 'opm "E0"))
        (test* "FMP7でハードウェアLFO(H)を拒否" (test-error <sxmml-value-error>)
               (render 'opn "H{osc1}c8" (^[] (define-lfo osc1 opna-osc '(1 5)))))
        (test* "O0は連続音量命令を保ちO1・O2で整理する" #t
               (and (has (render 'opn "v120v*20v*-20c8" (^[] #f) 0) "v120)20(20o4c#12")
                    (has (render 'opn "v120v*20v*-20c8" (^[] #f) 1) "v120o4c#12")
                    (has (render 'opn "v80p128c8v80p128d8r8r8" (^[] #f) 2) "v80P128o4c#12o4d#12r#24")))
        (for-each (^[level]
                    (test* #"O~level でLFOと非LFO設定が混在してもLFOの意味と重複保持を守る" #t
                           (has (render 'opn "v80Mf M0 M1 c8 v80 M1 Mt d8 Mf e8 Mf f8 r8 r8" lfo-setup level)
                                "v80SP0MPV8,2,1,24,0,1,0SP0MPV0,1,2,3,0,1,0SP0o4c#12MPV0,1,2,3,0,1,0SP1o4d#12SP0o4e#12SP0o4f#12r#24")))
                  '(2 3 4 9))
        (for-each (^[phrase fragment]
                    (test* phrase #t (has (render 'opn phrase lfo-setup) fragment)))
                  '("Mf M0 c8 Mt" "Mf[c8 M0Mtd8]2" "M0Mt[c8 d8 M1]2" "M0Mf[c8 Mtd8]2"
                    "Mf L c8 M0Mt d8" "Mf[c8:M0d8Mt]2")
                  '("SP0MPV8,2,1,24,0,1,0SP0o4c#12SP1" "MPV8,2,1,24,0,1,0SP1o4d#12"
                    "MPV0,1,2,3,0,1,0]2" "SP0[o4c#12SP1o4d#12]2"
                    "Lo4c#12MPV8,2,1,24,0,1,0SP1" "/MPV8,2,1,24,0,1,0SP0o4d#12SP1"))
        (test* "反復で有効・無効が混在する単独M" (test-error <sxmml-value-error>)
               (render 'opn "Mf[M0 c8 Mt d8]2" lfo-setup))
        (for-each (^[level]
                    (test* #"O~level で M0 c8 Mf d8 反復圧縮が ON/OFF 状態を保って出力される" #t
                           (has (render 'opn "M0 c8 Mf d8 M0 c8 Mf d8 M0 c8 Mf d8" lfo-setup level)
                                (if (< level 3)
                                  "MPV8,2,1,24,0,1,0o4c#12SP0o4d#12MPV8,2,1,24,0,1,0SP0o4c#12SP0o4d#12MPV8,2,1,24,0,1,0SP0o4c#12SP0o4d#12"
                                  "MPV8,2,1,24,0,1,0[o4c#12SP0o4d#12/MPV8,2,1,24,0,1,0SP0]3"))))
                  '(0 3 4 9))
        (test* "案B: 同一時刻の別設定・別チャンネル跨ぎと複数スイッチの出力" #t
               (and (has (render 'opn "Mf [M0 v8 Mt c8]2" lfo-setup 0)
                         "SP0[MPV8,2,1,24,0,1,0SP1v8o4c#12]2")
                    (has (render 'opn "M{0 A} M{1 B} Mt{A} Mt{B} c8" lfo-setup 0)
                         "MPV8,2,1,24,0,1,0SP1MQV0,1,2,3,0,1,0SQ1o4c#12")
                    (has (render 'opn "M0 Mf Mt c8" lfo-setup 0)
                         "MPV8,2,1,24,0,1,0SP0SP1o4c#12")))
        (test* "LFOの速度0" (test-error <sxmml-value-error>) (render 'ssg "M0" (^[] (define-lfo 0 '(0 0 1 24)))))
        (test* "未定義のLFO" (test-error <sxmml-reference-error>) (render 'ssg "M0"))
        (test* "未対応のLFOチャネル" (test-error <sxmml-value-error>) (render 'ssg "M{0 E}" lfo-setup))
        (let ([op (make-list 11 0)] [env6 (make-list 6 10)] [env13 (make-list 13 20)])
          (define (fm id)
            (apply sxmml-opn-voice-set! id '(1 2) (make-list 4 op)))
          (define (voices count)
            (dotimes [i count] (fm (string->symbol (number->string i)))))
          (test* "未使用定義を採番せず初出を0にする" #t
                 (has (render 'opn "@256" (cut voices 257)) "'@ FA 0" "'A0 @0"))
          (test* "257個の使用音色は出力できない" (test-error <sxmml-value-error>)
                 (render 'opn (string-concatenate (map (cut format #f "@~a" <>) (iota 257))) (cut voices 257)))
          (parameterize ([sxmml-environment (make <sxmml-environment>)])
            (define-track a :sound-source 'opn)
            (define-track b :sound-source 'opm)
            (define-track c :sound-source 'pcm)
            (define-track d :sound-source 'ssg)
            (fm '|0|)
            (define-opm-voice 0 '(2 3) op op op op)
            (define-pcm-voice 0 '("bank" 25))
            (define-envelope 0 default env6)
            (define-envelope 1 extended env13)
            (mml (a b) "@0c8")
            (mml c "@0E0c8")
            (mml d "E1c8")
            (let1 out (make-sxmml-output-environment (sxmml-environment) :output path :optimize 0)
              (sxmml-fmp7-source-output out)
              (let1 first (file->string path :encoding "cp932")
                (test* "FM共有番号、PCM・E独立番号" #t
                       (has first "'@ FA 0" "'@ FC 1" "'@ P 0" "'A0 @0" "'A1 @1" "'A2 @0E0" "'A3 E1"))
                (test* "PCMとSSGのE/EX" #t
                       (has first "'@ E 0,10,10,10,10,10,10" "'@ EX 1,20,20,20,20,20,20,20,20,20,20,20,20,20"))
                (sxmml-fmp7-source-output out)
                (test* "同じ環境で再出力しても割当と生成物を保持する" (list #f first)
                       (list (slot-ref (sxmml-track-get 'a) 'part) (file->string path :encoding "cp932")))))))
        (for-each (^[kind wave]
                    (test* #"波形 ~kind" #t
                           (has (render 'opn "M0" (^[] (sxmml-lfo-set! '|0| kind '(8 2 1 24 0 -3))))
                                (format #f "MPV8,2,1,24,~a,0,-3" wave))))
                  '(default triangle saw square one-shot random) '(0 0 1 2 3 4))
        (test* "省略とA、B、C、Dのチャネル" #t
               (has (render 'opm "M0M{0 A}M{0 B}M{0 C}M{0 D}" lfo-setup)
                    "MPV8,2,1,24,0,1,0MPV" "MQV" "MRV" "MSV"))
        (test* "曲情報をCP932で出力し、各値の次の行で定義を閉じる" #t
               (let1 text (render 'pcm ""
                            (^[] (define-metadata title "曲名")
                                 (define-metadata composer "作曲者")
                                 (define-metadata creator "作成者")
                                 (define-metadata arranger "編曲者")
                                 (define-metadata memo '("その一" "その二"))))
                 (and (has text "Title=曲名\r\n}\r\n" "Composer=作曲者\r\n}\r\n"
                                "DataCreator=作成者\r\n}\r\n" "Comment=その一 / その二\r\n}\r\n")
                      (not (string-contains text "編曲者")))))
        (test* "出力先未指定" (test-error <sxmml-value-error>)
               (sxmml-fmp7-source-output (make <sxmml-output-environment>)))
        ;; 最適化による結合・合成後の 1 命令上限超過は変換エラーになる
        (test* "FMP7 -O 1 の長休符は結合せず成功し -O 2 の結合65535超過はエラーになる"
               '(#t #t)
               (list (has (render 'opn "r%40000 r%40000" (^[] #f) 1) "r#40000r#40000")
                     (guard (e [(sxmml-value-error? e)
                                (boolean (string-contains (condition-message e) "invalid duration: 80000"))]
                               [else #f])
                       (render 'opn "r%40000 r%40000" (^[] #f) 2) #f)))
        (test* "FMP7 -O 1 で隣接相対音量の合成値が±127を超えるとエラーになる"
               '(#t #t)
               (list (has (render 'opn "v*100 v*100 c8" (^[] #f) 0) ")100)100")
                     (guard (e [(sxmml-value-error? e)
                                (boolean (string-contains (condition-message e) "invalid : 200"))]
                               [else #f])
                       (render 'opn "v*100 v*100 c8" (^[] #f) 1) #f)))
        (test* "FMP7 -O 1 で隣接相対移調の合成値が±96を超えるとエラーになる"
               '(#t #t)
               (list (has (render 'opn "K*60 K*60 c8" (^[] #f) 0) "K)60K)60")
                     (guard (e [(sxmml-value-error? e)
                                (boolean (string-contains (condition-message e) "invalid K: 120"))]
                               [else #f])
                       (render 'opn "K*60 K*60 c8" (^[] #f) 1) #f))))
    (remove-directory* dir)))

(test-end :exit-on-failure #t)
