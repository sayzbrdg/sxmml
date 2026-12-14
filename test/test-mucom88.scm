(use gauche.test)
(use sxmml)
(use srfi.1)
(use srfi.13)
(use util.match)
(use test.ir-meaning)

(test-start "sxmml.backend.mucom88")
(use sxmml.backend.mucom88)
(test-module 'sxmml.backend.mucom88)

(define (with-mucom-env thunk)
  (parameterize ([sxmml-environment (make <sxmml-environment>)])
    (sxmml-mucom88-setup!)
    (thunk)))

;; 1. 既定トラック初期化と MUCOM88 パート対応
(with-mucom-env
 (^[]
   (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
          [selected (sxmml-mucom88-tracks-select out)])
     (test* "既定11トラックのパート写像と音源種別"
            '((A A opn) (B B opn) (C C opn) (D H opn) (E I opn) (F J opn)
              (G D ssg) (H E ssg) (I F ssg) (J K pcm) (L G rhythm))
            (map (match-lambda [(t p s) (list (slot-ref t 'name) p s)]) selected))
     (test* "既定のvolume-delta（FM:4, SSG:1, PCM:16, Rhythm:1）"
            '(4 4 4 4 4 4 1 1 1 16 1)
            (map (^[name] (slot-ref (sxmml-track-get name) 'volume-delta))
                 '(A B C D E F G H I J L))))))

;; 2. sxmml-mucom88-tracks-rename-native!
(with-mucom-env
 (^[]
   (mml A "c8")
   (mml D "d8")
   (mml G "e8")
   (mml J "c8")
   (rhythm L "@b8")
   (sxmml-mucom88-tracks-rename-native!)
   (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
          [selected (sxmml-mucom88-tracks-select out)])
     (test* "一括リネーム後はトラック名とMUCOM88出力パート名が一致する"
            '((A A opn) (B B opn) (C C opn) (H H opn) (I I opn) (J J opn)
              (D D ssg) (E E ssg) (F F ssg) (K K pcm) (G G rhythm))
            (map (match-lambda [(t p s) (list (slot-ref t 'name) p s)]) selected))
     (test* "リネーム前の登録データとvolume-deltaを保持する"
            '(12 12 12 12 12 4 1 16 1)
            (append (map (^[name] (slot-ref (hash-table-get (slot-ref out 'track) name) 'total-ticks))
                         '(A H D K G))
                    (map (^[name] (slot-ref (sxmml-track-get name) 'volume-delta))
                         '(H D K G)))))
   ;; 冪等性: 2回呼んでもエラーにならず状態が変わらない
   (sxmml-mucom88-tracks-rename-native!)
   (test* "2回目の呼び出しは冪等"
          '(A B C D E F G H I J K)
          (sort (sxmml-track-list) (^[a b] (string<? (symbol->string a) (symbol->string b)))))))

;; 衝突時はエラーかつ既存トラック表を変更しない（原子性）
(with-mucom-env
 (^[]
   (define-track K :sound-source 'opn)
   (let1 before (sort (sxmml-track-list) (^[a b] (string<? (symbol->string a) (symbol->string b))))
     (test* "変換先と同名の無関係トラックがある場合は衝突エラー" (test-error <sxmml-value-error>)
            (sxmml-mucom88-tracks-rename-native!))
     (test* "衝突エラー時も既存トラック表は変更されない" before
            (sort (sxmml-track-list) (^[a b] (string<? (symbol->string a) (symbol->string b))))))))

;; 3. トラック選択の衝突・未対応音源警告
(parameterize ([sxmml-environment (make <sxmml-environment>)])
  (define-track A :sound-source 'opn)
  (define-track lead :part 'A :sound-source 'opn)
  (let1 out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)
    (test* "暗黙トラックと明示パートの衝突" (test-error <sxmml-value-error>)
           (sxmml-mucom88-tracks-select out))))

(parameterize ([sxmml-environment (make <sxmml-environment>)])
  (define-track lead :part 'A :sound-source 'ssg)
  (let1 out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)
    (test* "パートと音源種別の不一致" (test-error <sxmml-value-error>)
           (sxmml-mucom88-tracks-select out))))

(parameterize ([sxmml-environment (make <sxmml-environment>)])
  (define-track lead :part 'A :sound-source 'opn)
  (define-track extra :sound-source 'ppz8)
  (let ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
        [err (open-output-string)])
    (let1 selected (parameterize ([current-error-port err]) (sxmml-mucom88-tracks-select out))
      (test* "未対応音源は警告して無視する"
             '(#t ((lead A opn)))
             (list (boolean (string-contains (get-output-string err) "unsupported sound-source: ppz8"))
                   (map (match-lambda [(t p s) (list (slot-ref t 'name) p s)]) selected))))))

;; 4. 最適化選択・入れ子16段上限・意味保持
(let* ([cd (map (^[pitch] (make <sxmml-mml-note> :ticks 12 :value pitch)) '(48 50))]
       [start (make <sxmml-mml-repeat-start>)]
       [end (make <sxmml-mml-repeat-end> :value 3)]
       [flat (apply append (make-list 4 cd))]
       [block (append (list start) cd (list end) cd)])
  (let ([o3 (sxmml-mucom88-ir-optimize flat 3)]
        [o4 (sxmml-mucom88-ir-optimize block 4)]
        [o9 (sxmml-mucom88-ir-optimize block 9)])
    (test* "O3・O4・O9は削減しつつ意味を保持する" '(#t match #t match #t match)
           (list (< (length o3) (length flat)) (compare-ir-meaning flat o3)
                 (< (length o4) (length block)) (compare-ir-meaning block o4)
                 (< (length o9) (length block)) (compare-ir-meaning block o9))))
  (let ([nest16 (append (make-list 16 start) cd (make-list 16 (make <sxmml-mml-repeat-end> :value 1)))]
        [nest17 (append (make-list 17 start) cd (make-list 17 (make <sxmml-mml-repeat-end> :value 1)))])
    (test* "16段の既存反復は受理する" #t (pair? (sxmml-mucom88-ir-optimize nest16 3)))
    (test* "17段の既存反復はエラー" (test-error <sxmml-value-error>)
           (sxmml-mucom88-ir-optimize nest17 0)))
  (test* "反復回数0はエラー" (test-error <sxmml-value-error>)
         (sxmml-mucom88-ir-optimize (list start (make <sxmml-mml-repeat-end> :value 0)) 0))
  (test* "反復内のLはエラー" (test-error <sxmml-value-error>)
         (sxmml-mucom88-ir-optimize (list start (make <sxmml-mml-loop>) end) 0))
  (test* "重複したLはエラー" (test-error <sxmml-value-error>)
         (sxmml-mucom88-ir-optimize (list (make <sxmml-mml-loop>) (make <sxmml-mml-loop>)) 0)))

;; 4b. Pass 2 での移調・出力選択の状態追跡 (#249)
(parameterize ([sxmml-environment (make <sxmml-environment>)])
  (sxmml-mucom88-setup!)
  (mml G "K2 P1 c8 K2 P1 d8 K*1 e8 K3 P1 f8 K2 P3 g8")
  (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
         [track (hash-table-get (slot-ref out 'track) 'G)]
         [o0 (sxmml-mucom88-ir-optimize (slot-ref track 'ir) 0)]
         [o2 (sxmml-mucom88-ir-optimize (slot-ref track 'ir) 2)]
         [summarize (^[nodes]
                      (map (^[o] (cons (class-of o) (slot-ref o 'value))) nodes))])
    (test* "MUCOM88 -O 2 は冗長な移調・出力選択を除去し必要な再指定を保持する"
           (list (cons <sxmml-mml-transpose> 2)
                 (cons <sxmml-mml-output-switch> 1)
                 (cons <sxmml-mml-note> 48)
                 (cons <sxmml-mml-note> 50)
                 (cons <sxmml-mml-transpose-change> 1)
                 (cons <sxmml-mml-note> 52)
                 (cons <sxmml-mml-note> 53)
                 (cons <sxmml-mml-transpose> 2)
                 (cons <sxmml-mml-output-switch> 3)
                 (cons <sxmml-mml-note> 55))
           (summarize o2))
    (test* "MUCOM88 の移調解決後の音符列が -O 0 と -O 2 で一致する"
           (summarize (filter (cut is-a? <> <sxmml-mml-note>)
                              (sxmml-mucom88-track-prepare out track 'ssg o0)))
           (summarize (filter (cut is-a? <> <sxmml-mml-note>)
                              (sxmml-mucom88-track-prepare out track 'ssg o2))))))

;; 5. FM音色採番（1..32、33個目でエラー）
(let ()
  (define (op tl) (list 31 10 0 7 1 tl 0 1 0))
  (parameterize ([sxmml-environment (make <sxmml-environment>)])
    (dotimes [i 33]
      (sxmml-opn-voice-set! (string->symbol #"v~i") '(4 3) (op 20) (op 21) (op 22) (op 23)))
    (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
           [voices (make <sxmml-mucom88-fm-voices> :definitions (sxmml-voice-table-find out 'opn))])
      (test* "初出順に1から32まで採番する" (iota 32 1)
             (map (^[i] (sxmml-mucom88-fm-voice-number! voices (string->symbol #"v~i"))) (iota 32)))
      (test* "既出の音色は同じ番号を返す" 1 (sxmml-mucom88-fm-voice-number! voices 'v0))
      (test* "33音色目でエラー" (test-error <sxmml-value-error>)
             (sxmml-mucom88-fm-voice-number! voices 'v32))
      (test* "未定義音色は参照エラー" (test-error <sxmml-reference-error>)
             (sxmml-mucom88-fm-voice-number! voices 'nosuch)))))

;; 6. メタデータ（author/creator 二重指定エラー含む）
(let ([ht (make-hash-table eq-comparator)])
  (hash-table-put! ht 'title "曲名")
  (hash-table-put! ht 'composer "作曲")
  (hash-table-put! ht 'creator "作成")
  (hash-table-put! ht 'date "2026/11/30")
  (hash-table-put! ht 'memo '("行1" "行2"))
  (hash-table-put! ht 'pcmfile "mucompcm.bin")
  (hash-table-put! ht 'driver "mucom88")
  (test* "メタデータ一覧を既定順で返す"
         '(("title" . "曲名") ("composer" . "作曲") ("author" . "作成")
           ("date" . "2026/11/30") ("comment" . "行1") ("comment" . "行2")
           ("pcm" . "mucompcm.bin") ("driver" . "mucom88"))
         (sxmml-mucom88-metadata-entries ht))
  (hash-table-put! ht 'author "別作者")
  (test* "authorとcreatorの二重指定はエラー" (test-error <sxmml-value-error>)
         (sxmml-mucom88-metadata-entries ht)))

(let ([ht (make-hash-table eq-comparator)])
  (hash-table-put! ht 'author "作者のみ")
  (test* "author単独指定を受け付ける" '(("author" . "作者のみ"))
         (sxmml-mucom88-metadata-entries ht)))

(let ([ht (make-hash-table eq-comparator)])
  (hash-table-put! ht 'title "a\nb")
  (test* "改行を含むメタデータはエラー" (test-error <sxmml-value-error>)
         (sxmml-mucom88-metadata-entries ht)))

;; 7. LFO・エンベロープ・PCM 検査
(test* "LFO default/triangle 4値" '((10 1 -20 4) (0 255 32767 -1))
       (list (sxmml-mucom88-lfo-values (make <sxmml-lfo> :id 'a :type 'default :value '(10 1 -20 4)))
             (sxmml-mucom88-lfo-values (make <sxmml-lfo> :id 'b :type 'triangle :value '(0 255 32767 -1)))))
(test* "LFO 未対応type" (test-error <sxmml-value-error>)
       (sxmml-mucom88-lfo-values (make <sxmml-lfo> :id 'a :type 'saw :value '(1 1 1 1))))
(test* "LFO 範囲外" (test-error <sxmml-value-error>)
       (sxmml-mucom88-lfo-values (make <sxmml-lfo> :id 'a :type 'default :value '(256 1 1 1))))

(test* "エンベロープ 6値" '(255 255 255 200 0 10)
       (sxmml-mucom88-envelope-values (make <sxmml-envelope> :id 'e :type 'default :value '(255 255 255 200 0 10))))
(test* "エンベロープ 値数不正" (test-error <sxmml-value-error>)
       (sxmml-mucom88-envelope-values (make <sxmml-envelope> :id 'e :type 'default :value '(1 2 3 4))))

(parameterize ([sxmml-environment (make <sxmml-environment>)])
  (define-pcm-voice kick 1)
  (define-pcm-voice bad '(0 1))
  (let1 out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)
    (test* "PCM名前・数値参照" '(1 16)
           (list (sxmml-mucom88-pcm-voice-number out 'kick)
                 (sxmml-mucom88-pcm-voice-number out '|16|)))
    (test* "未定義PCM参照" (test-error <sxmml-reference-error>)
           (sxmml-mucom88-pcm-voice-number out 'nosuch))
    (test* "不正PCM定義" (test-error <sxmml-value-error>)
           (sxmml-mucom88-pcm-voice-number out 'bad))))

;; 8. 状態解決（FM yTL、移調、リズム7値音量、LFO到達状態）
(let ()
  (define (prepare-track setup track-name source phrase)
    (with-mucom-env
     (^[]
       (setup)
       (if (eq? source 'rhythm)
         (eval `(rhythm ,track-name ,phrase) (current-module))
         (eval `(mml ,track-name ,phrase) (current-module)))
       (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
              [track (hash-table-get (slot-ref out 'track) track-name)])
         (sxmml-mucom88-track-prepare out track source (slot-ref track 'ir))))))
  (define (op tl) (list 31 10 0 7 1 tl 0 1 0))
  (define (fm-setup)
    (sxmml-opn-voice-set! 'al0 '(0 0) (op 10) (op 20) (op 30) (op 15))
    (sxmml-opn-voice-set! 'al4 '(4 0) (op 10) (op 20) (op 30) (op 15))
    (sxmml-opn-voice-set! 'al5 '(5 0) (op 10) (op 20) (op 30) (op 15))
    (sxmml-opn-voice-set! 'al7 '(7 0) (op 10) (op 20) (op 30) (op 15))
    (define-lfo 0 '(10 1 12 4))
    (define-lfo 1 '(5 1 6 2)))
  (define (ytls nodes)
    (append-map (match-lambda
                  [('ytl . pairs) (list pairs)]
                  [('repeat _ front _ back _) (append (ytls front) (ytls back))]
                  [_ '()])
                nodes))
  ;; AL ごとのキャリアスロットと TL 計算 (v=100 => delta=27)
  (test* "AL0はOP4のみ" '(((4 . 42))) (ytls (prepare-track fm-setup 'A 'opn "@{al0}v100c8")))
  (test* "AL4はOP2・OP4" '(((2 . 47) (4 . 42))) (ytls (prepare-track fm-setup 'A 'opn "@{al4}v100c8")))
  (test* "AL5はOP2・OP3・OP4" '(((2 . 47) (3 . 57) (4 . 42))) (ytls (prepare-track fm-setup 'A 'opn "@{al5}v100c8")))
  (test* "AL7は全OPかつ127でクランプ" '(((1 . 127) (2 . 127) (3 . 127) (4 . 127)))
         (ytls (prepare-track fm-setup 'A 'opn "@{al7}v0c8")))
  ;; @ の前の v は @ 時に反映される
  (test* "@より前のvは@適用時にyTLへ反映" '(((2 . 47) (4 . 42)))
         (ytls (prepare-track fm-setup 'A 'opn "v100@{al4}c8")))
  ;; 変動する有限反復は展開される
  (test* "反復内の相対音量は展開して各回のyTLを出力"
         '(((4 . 42)) ((4 . 46)) ((4 . 50)) ((4 . 54)))
         (ytls (prepare-track fm-setup 'A 'opn "@{al0}v100[c8(]3")))
  ;; 不変反復はそのまま維持される
  (let1 nodes (prepare-track fm-setup 'A 'opn "@{al0}v100[c8d8]3")
    (test* "状態不変な反復は維持される" #t
           (boolean (any (^[n] (and (pair? n) (eq? (car n) 'repeat))) nodes))))
  ;; 音量未指定での相対音量はエラー
  (test* "音量未指定での相対音量はエラー" (test-error <sxmml-value-error>)
         (prepare-track fm-setup 'A 'opn "@{al0}(c8"))
  ;; L を跨いで音量が変化し続ける場合はエラー
  (test* "L跨ぎの非定常な相対音量はエラー" (test-error <sxmml-value-error>)
         (prepare-track fm-setup 'A 'opn "@{al0}v100 L (c8"))
  ;; L 内で変化してもL直後に絶対設定でリセットすれば受理
  (test* "L直後に絶対音量でリセットすれば受理" #t
         (pair? (prepare-track fm-setup 'A 'opn "@{al0}v100 L v100 c8 (d8")))
  ;; yTL 遅延発行: L 前に未設定・L 先頭で @ と v を連続指定・L 前後で音量が違う場合も誤検知しない
  (test* "L前未設定でL先頭に@とvがあっても受理しyTLは1回のみ"
         '(((4 . 42)))
         (ytls (prepare-track fm-setup 'A 'opn "L @{al0} v100 c8")))
  (test* "L前未設定でL先頭にvと@があっても受理しyTLは1回のみ"
         '(((4 . 42)))
         (ytls (prepare-track fm-setup 'A 'opn "L v100 @{al0} c8")))
  (test* "L前後で音量が異なってもL先頭で@+設定+v+v*を上書きすれば誤検知しない"
         '(((4 . 34)) ((2 . 38) (4 . 33)) ((4 . 35)))
         (ytls (prepare-track fm-setup 'A 'opn
                              "@{al0} v108 c8 L @{al4} v115 q3 M0 Mt v*-6 d8 @{al0} v109 v*-2 e8")))
  (let1 nodes (prepare-track fm-setup 'A 'opn "@{al0} v100 [c8 v90 d8 v100]2")
    (test* "反復末尾で元音量に戻る場合は不変反復として維持される" #t
           (boolean (any (^[n] (and (pair? n) (eq? (car n) 'repeat))) nodes))))
  (test* "タイの直前でも保留中のyTLが出力される"
         '(((4 . 42)) ((4 . 62)))
         (ytls (prepare-track fm-setup 'A 'opn "@{al0} v100 c8 v80 & c8")))
  ;; 移調の反復展開と L 非定常エラー
  (let1 nodes (prepare-track fm-setup 'A 'opn "@{al0}v100 [c8 K*2]3")
    (test* "移調が変化する有限反復は展開して音高へ反映" '(48 50 52)
           (filter-map (^[n] (and (is-a? n <sxmml-mml-note>) (slot-ref n 'value)))
                       nodes)))
  (test* "L跨ぎの非定常な相対移調はエラー" (test-error <sxmml-value-error>)
         (prepare-track fm-setup 'A 'opn "@{al0}v100 L K*1 c8"))
  ;; リズム7値音量（初期値0、順序: 全体,BD,SD,CY,HH,TM,RY）
  (let1 nodes (prepare-track (^[] #f) 'L 'rhythm "V60 vb20 vs21 vt22 vc23 vh24 vi25 @b8")
    (test* "リズム7値音量は初期値0から更新しMUCOM88順で出力"
           '((60 0 0 0 0 0 0) (60 20 0 0 0 0 0) (60 20 21 0 0 0 0)
             (60 20 21 0 0 22 0) (60 20 21 23 0 22 0) (60 20 21 23 24 22 0)
             (60 20 21 23 24 22 25))
           (filter-map (match-lambda [('rhythm-volume . vals) vals] [_ #f]) nodes)))
  (test* "リズム音量未指定時はrhythm-volumeノードを出さない" '()
         (filter-map (match-lambda [('rhythm-volume . vals) vals] [_ #f])
                     (prepare-track (^[] #f) 'L 'rhythm "@b8")))
  (test* "リズム相対音量の範囲外エラー" (test-error <sxmml-value-error>)
         (prepare-track (^[] #f) 'L 'rhythm "(b1 @b8"))
  ;; LFO 到達状態解析
  (test* "反復でLFOのON/OFFが曖昧な単独Mはエラー" (test-error <sxmml-value-error>)
         (prepare-track fm-setup 'G 'ssg "Mf[M0 c8 Mt d8]2"))
  (test* "未対応LFOチャネルBはエラー" (test-error <sxmml-value-error>)
         (prepare-track fm-setup 'G 'ssg "M{0 B}c8"))
  (test* "1回反復の未到達脱出部に不正LFOチャネルがあってもエラー" (test-error <sxmml-value-error>)
         (prepare-track fm-setup 'G 'ssg "[c8 : M{0 B} d8]1"))

  ;; LFO チャンネル正規化（#f -> A）と最適化の整合
  (with-mucom-env
   (^[]
     (fm-setup)
     (mml G "M0 Mf c8 Mt{A} d8 Mf e8")
     (let* ([raw (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data))]
            [norm (sxmml-mucom88-ir-prepare raw)]
            [opt (sxmml-mucom88-ir-optimize raw 2)])
       (test* "ir-prepareは元IRを破壊せず#fをAへ正規化してLFOセットへ解決する"
              '(#f A #f)
              (list (slot-ref (car raw) 'channel)
                    (slot-ref (car norm) 'channel)
                    (slot-ref (car norm) 'enabled)))
       (test* "O2でM0 Mf吸収後の単独Mt{A}と末尾Mfを誤削除しない" '(#t #f)
              (map (cut slot-ref <> 'value)
                   (filter (cut is-a? <> <sxmml-mml-lfo-switch>) opt))))))
  (with-mucom-env
   (^[]
     (fm-setup)
     (mml G "M0 c8 M{1 A} d8 M0 e8")
     (let* ([raw (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data))]
            [opt (sxmml-mucom88-ir-optimize raw 2)])
       (test* "O2でM0とM{1 A}の混在から末尾M0を誤削除しない" '(|0| |1| |0|)
              (filter-map (^[o] (and (is-a? o <sxmml-mucom88-lfo-set>)
                                     (slot-ref o 'value)))
                          opt)))))

  ;; 最適化前解決への統一: 反復で ON/OFF が曖昧な単独 M は後段の展開有無によらずエラー
  (test* "状態変化を伴う反復でもON/OFFが曖昧な単独Mはエラー（FMP7・PMD HW LFOと統一）"
         (test-error <sxmml-value-error>)
         (prepare-track fm-setup 'G 'ssg "Mf [M0 c8 Mt d8 K*2]2"))
  (let1 nodes (prepare-track fm-setup 'G 'ssg "Mf M0 K1 Mt c8")
    (test* "案B: 同一時刻のK1を跨いでM0とMtが<sxmml-mucom88-lfo-set>へ統合される"
           '((|0| A #t))
           (filter-map (^[n] (and (is-a? n <sxmml-mucom88-lfo-set>)
                                  (list (slot-ref n 'value) (slot-ref n 'channel) (slot-ref n 'enabled))))
                       nodes)))

  ;; 課題 2: 同一時刻内にスイッチが重複する反復でも -O 0〜-O 4, -O 9 すべて成功する
  (for-each
   (^[level]
     (with-mucom-env
      (^[]
        (fm-setup)
        (mml G "Mf [M0 Mt v8 Mf c8 Mt]2")
        (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize level)]
               [track (hash-table-get (slot-ref out 'track) 'G)]
               [opt (sxmml-mucom88-ir-optimize (slot-ref track 'ir) level 'G)]
               [nodes (sxmml-mucom88-track-prepare out track 'ssg opt)])
          (test* #"O~level で Mf [M0 Mt v8 Mf c8 Mt]2 がエラーにならず解決される"
                 #t
                 (pair? nodes))))))
   '(0 1 2 3 4 9))

  ;; 課題 3: -O 3/-O 4/-O 9 の反復圧縮でも ON/OFF 到達状態別の <sxmml-mucom88-lfo-set> が区別される
  (for-each
   (^[level]
     (with-mucom-env
      (^[]
        (fm-setup)
        (mml G "M0 c8 Mt d8 M1 e8 Mf f8 M0 c8 Mt d8 M1 e8 Mf f8 M0 c8 Mt d8 M1 e8 Mf f8")
        (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize level)]
               [track (hash-table-get (slot-ref out 'track) 'G)]
               [opt (sxmml-mucom88-ir-optimize (slot-ref track 'ir) level 'G)]
               [sets (filter (cut is-a? <> <sxmml-mucom88-lfo-set>) opt)])
          (test* #"O~level で反復圧縮されたソフトLFO列がON/OFF状態を区別して成功する"
                 '(#t ((|0| #t) (|1| #t) (|0| #f)))
                 (list (boolean (any (cut is-a? <> <sxmml-mml-repeat-start>) opt))
                       (map (^[s] (list (slot-ref s 'value) (slot-ref s 'enabled))) sets)))))))
   '(3 4 9))

  ;; 単独 Mf 保護と Pass 1 境界
  (with-mucom-env
   (^[]
     (fm-setup)
     (mml G "Mf c8 M0 Mt d8 Mf e8")
     (let* ([raw (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data))]
            [opt (sxmml-mucom88-ir-optimize raw 2)])
       (test* "O2はLFOセット後の単独Mfを誤削除しない"
              '((|0| #t) (#f #f))
              (list (let1 s (find (cut is-a? <> <sxmml-mucom88-lfo-set>) opt)
                      (list (slot-ref s 'value) (slot-ref s 'enabled)))
                    (map (cut slot-ref <> 'value)
                         (filter (cut is-a? <> <sxmml-mml-lfo-switch>) opt)))))))
  (with-mucom-env
   (^[]
     (fm-setup)
     (mml G "v8 M0 v*2 c8")
     (let* ([raw (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data))]
            [opt (sxmml-mucom88-ir-optimize raw 1)])
       (test* "O1は<sxmml-mucom88-lfo-set>を境界として前後の音量設定を合成しない"
              (list <sxmml-mml-volume> <sxmml-mucom88-lfo-set> <sxmml-mml-volume-change> <sxmml-mml-note>)
              (map class-of opt)))))
  (with-mucom-env
   (^[]
     (fm-setup)
     (mml G "Mf [M0 v8 Mt v*2 Mf c8 Mt]2")
     (let* ([raw (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data))]
            [opt (sxmml-mucom88-ir-optimize raw 1)])
       (test* "案BでMt吸収後に隣接したv8とv*2はO1でv10へ合成される"
              '(10)
              (map (cut slot-ref <> 'value)
                   (filter (cut is-a? <> <sxmml-mml-volume>) opt))))))

  ;; 案 B の境界ケース（同一 ch 停止・複数スイッチ・未知 IR・n=1 未到達脱出部・HW LFO 素通り）
  (with-mucom-env
   (^[]
     (fm-setup)
     (mml G "M0 M1 Mt c8")
     (let1 ir (sxmml-mucom88-ir-prepare (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data)))
       (test* "案B: 同一チャンネルの別Mで探索を停止し後続M1のみがMtを吸収する"
              '(((|0| #t) (|1| #t)) 0)
              (list (map (^[s] (list (slot-ref s 'value) (slot-ref s 'enabled)))
                         (filter (cut is-a? <> <sxmml-mucom88-lfo-set>) ir))
                    (count (cut is-a? <> <sxmml-mml-lfo-switch>) ir))))))
  (with-mucom-env
   (^[]
     (fm-setup)
     (mml G "M0 Mf Mt c8")
     (let1 ir (sxmml-mucom88-ir-prepare (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data)))
       (test* "案B: 同一時刻にスイッチが2個ある場合は先頭1個のみ吸収し2個目を残す"
              '((|0| #f) (#t))
              (list (let1 s (find (cut is-a? <> <sxmml-mucom88-lfo-set>) ir)
                      (list (slot-ref s 'value) (slot-ref s 'enabled)))
                    (map (cut slot-ref <> 'value)
                         (filter (cut is-a? <> <sxmml-mml-lfo-switch>) ir)))))))
  (let* ([unknown (make <sxmml-mml> :value 'dummy)]
         [raw (list (make <sxmml-mml-lfo> :value '|0| :channel #f)
                    unknown
                    (make <sxmml-mml-lfo-switch> :value #f :channel #f)
                    (make <sxmml-mml-note> :value 48 :ticks 12))]
         [ir (sxmml-mucom88-ir-prepare raw)])
    (test* "案B: <sxmml-mml-setting>でない未知IRを跨いでスイッチを吸収しない"
           '((|0| #t) (#f))
           (list (let1 s (find (cut is-a? <> <sxmml-mucom88-lfo-set>) ir)
                   (list (slot-ref s 'value) (slot-ref s 'enabled)))
                 (map (cut slot-ref <> 'value)
                      (filter (cut is-a? <> <sxmml-mml-lfo-switch>) ir)))))
  (with-mucom-env
   (^[]
     (fm-setup)
     (mml G "[c8 : M0 d8]1")
     (let1 ir (sxmml-mucom88-ir-prepare (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data)))
       (test* "1回反復の未到達脱出部のMも<sxmml-mucom88-lfo-set>へ変換する"
              '(0 ((|0| #f)))
              (list (count (cut is-a? <> <sxmml-mml-lfo>) ir)
                    (map (^[s] (list (slot-ref s 'value) (slot-ref s 'enabled)))
                         (filter (cut is-a? <> <sxmml-mucom88-lfo-set>) ir)))))))
  (with-mucom-env
   (^[]
     (fm-setup)
     (define-lfo osc5 opna-osc '(1 5))
     (define-lfo vib hardware '(3 2))
     (mml A "H{osc5} M0 M{vib hardware} Mt c8")
     (let* ([raw (sxmml-ir-flatten (slot-ref (sxmml-track-get 'A) 'compiled-data))]
            [ir (sxmml-mucom88-ir-prepare raw)])
       (test* "案B: ハードウェアLFO(channel=hardware)を跨いでソフトLFOスイッチを吸収しHW LFOは保持する"
              '(((|0| #t)) (vib) 0)
              (list (map (^[s] (list (slot-ref s 'value) (slot-ref s 'enabled)))
                         (filter (cut is-a? <> <sxmml-mucom88-lfo-set>) ir))
                    (filter-map (^[o] (and (is-a? o <sxmml-mml-lfo>)
                                           (eq? (slot-ref o 'channel) 'hardware)
                                           (slot-ref o 'value)))
                                ir)
                    (count (cut is-a? <> <sxmml-mml-lfo-switch>) ir))))))
  (with-mucom-env
   (^[]
     (fm-setup)
     (mml G "Mf M0 c8 Mt d8")
     (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
            [track (hash-table-get (slot-ref out 'track) 'G)]
            [raw (slot-ref track 'ir)]
            [via-prepare (sxmml-mucom88-track-prepare out track 'ssg (sxmml-mucom88-ir-prepare raw))]
            [via-fallback (sxmml-mucom88-track-prepare out track 'ssg raw)])
       (test* "track-prepareの未準備IRフォールバックがir-prepare経由と同一結果を返す"
              (map (^[n] (if (is-a? n <sxmml-mucom88-lfo-set>)
                           (list 'lfo-set (slot-ref n 'value) (slot-ref n 'enabled))
                           (class-of n)))
                   via-prepare)
              (map (^[n] (if (is-a? n <sxmml-mucom88-lfo-set>)
                           (list 'lfo-set (slot-ref n 'value) (slot-ref n 'enabled))
                           (class-of n)))
                   via-fallback)))))

  ;; ir-prepare の冪等性とスイッチのみ IR の正規化・不正チャンネル拒否
  (with-mucom-env
   (^[]
     (fm-setup)
     (mml G "Mf M0 c8 Mt d8")
     (let* ([raw (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data))]
            [first (sxmml-mucom88-ir-prepare raw)]
            [second (sxmml-mucom88-ir-prepare first)])
       (test* "sxmml-mucom88-ir-prepareは2回連続呼び出しでも同じLFOセット・スイッチを保つ"
              (map (^[o] (if (is-a? o <sxmml-mucom88-lfo-set>)
                           (list 'lfo-set (slot-ref o 'value) (slot-ref o 'channel) (slot-ref o 'enabled))
                           (class-of o)))
                   first)
              (map (^[o] (if (is-a? o <sxmml-mucom88-lfo-set>)
                           (list 'lfo-set (slot-ref o 'value) (slot-ref o 'channel) (slot-ref o 'enabled))
                           (class-of o)))
                   second)))))
  (with-mucom-env
   (^[]
     (mml G "Mf c8 Mt d8")
     (let1 ir (sxmml-mucom88-ir-prepare (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data)))
       (test* "スイッチのみのIRでも省略チャンネルがAへ正規化される"
              '((A #f) (A #t))
              (map (^[o] (list (slot-ref o 'channel) (slot-ref o 'value)))
                   (filter (cut is-a? <> <sxmml-mml-lfo-switch>) ir))))))
  (test* "スイッチのみのIRでも不正チャンネルBはエラーになる"
         (test-error <sxmml-value-error>)
         (sxmml-mucom88-ir-prepare (list (make <sxmml-mml-lfo-switch> :value #f :channel 'B))))

  ;; 脱出付き反復・1回反復・入れ子反復・-O 2 後の @ 切替 yTL 再出力
  (let1 nodes (prepare-track fm-setup 'G 'ssg "[K2 c8 : K0 d8]2 c8")
    (test* "状態不変な脱出付き反復は維持し後続は脱出時の移調(K2)を引き継ぐ"
           '(#t 50)
           (list (boolean (any (^[n] (and (pair? n) (eq? (car n) 'repeat))) nodes))
                 (slot-ref (last nodes) 'value))))
  (let1 nodes (prepare-track fm-setup 'A 'opn "@{al0} v100 [c8 ( : d8]2 c8")
    (test* "状態変化する脱出付き反復は展開し最終回はbackを省略する"
           '(48 50 48 48)
           (filter-map (^[n] (and (eq? (class-of n) <sxmml-mml-note>) (slot-ref n 'value))) nodes)))
  (let1 nodes (prepare-track fm-setup 'G 'ssg "[c8 : d8]1")
    (test* "1回反復はfrontのみを展開する" '(48)
           (filter-map (^[n] (and (eq? (class-of n) <sxmml-mml-note>) (slot-ref n 'value))) nodes)))
  (let1 nodes (prepare-track fm-setup 'G 'ssg "[[c8 K*1]2]2")
    (test* "入れ子反復内の移調変化を正しく展開する" '(48 49 50 51)
           (filter-map (^[n] (and (eq? (class-of n) <sxmml-mml-note>) (slot-ref n 'value))) nodes)))
  (with-mucom-env
   (^[]
     (fm-setup)
     (mml A "@{al0} v100 c8 @{al4} v100 d8")
     (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 2)]
            [track (hash-table-get (slot-ref out 'track) 'A)]
            [opt (sxmml-mucom88-ir-optimize (slot-ref track 'ir) 2)]
            [nodes (sxmml-mucom88-track-prepare out track 'opn opt)])
       (test* "O2で冗長vを除去した後も@切替でyTLが再出力される"
              '(((4 . 42)) ((2 . 47) (4 . 42)))
              (ytls nodes)))))

  ;; 並列最適化でのトラック文脈付与（-O 3 / -O 9）と二重ラップ防止
  (for-each
   (^[level]
     (with-mucom-env
      (^[]
        (mml A "c8d8c8d8")
        (mml G "M{0 B}c8")
        (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize level :jobs 2)]
               [tracks (sxmml-mucom88-tracks-select out)]
               [caught (guard (e [else e])
                         (sxmml-mucom88-for-each-track-ir (^[p s t ir] #f) tracks out)
                         #f)])
          (test* (format #f "並列-O ~dでのエラーにトラック文脈が付く" level) '(#t G)
                 (list (sxmml-value-error? caught)
                       (and (sxmml-track-context? caught) (sxmml-track-context-track caught))))))))
   '(3 9))

  ;; %note-shift の防御的検査（派生クラスや非整数値）
  (with-mucom-env
   (^[]
     (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
            [track (hash-table-get (slot-ref out 'track) 'G)]
            [remit (make <sxmml-rhythm-emit> :value #t :ticks 12 :bass #t)]
            [ir (list (make <sxmml-mml-transpose> :value 2) remit)])
       (test* "通常トラックへrhythm-emitと移調が混入しても%note-shiftで型エラーにしない"
              (list remit)
              (sxmml-mucom88-track-prepare out track 'ssg ir)))
     (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
            [track (hash-table-get (slot-ref out 'track) 'G)])
       (test* "非整数の音符値に対する移調はsxmml-value-error" (test-error <sxmml-value-error>)
              (sxmml-mucom88-track-prepare
               out track 'ssg
               (list (make <sxmml-mml-transpose> :value 2)
                     (make <sxmml-mml-note> :value 'bad :ticks 12))))
       (test* "非整数のポルタメント値に対する移調はsxmml-value-error" (test-error <sxmml-value-error>)
              (sxmml-mucom88-track-prepare
               out track 'ssg
               (list (make <sxmml-mml-transpose> :value 2)
                     (make <sxmml-mml-portamento> :value (cons 48 'bad) :ticks 12))))))))

;; 9. ハードウェア LFO 定義検証・最適化フィルタ・曲全体速度算出・状態解決 (#223)
(let ()
  ;; 9-1. 公開定義検証手続き
  (test* "opna-osc の境界値を受理する"
         '((0 0) (0 7) (1 0) (1 7))
         (list (sxmml-mucom88-hardware-osc-values (make <sxmml-lfo> :id 'o0 :type 'opna-osc :value '(0 0)))
               (sxmml-mucom88-hardware-osc-values (make <sxmml-lfo> :id 'o1 :type 'opna-osc :value '(0 7)))
               (sxmml-mucom88-hardware-osc-values (make <sxmml-lfo> :id 'o2 :type 'opna-osc :value '(1 0)))
               (sxmml-mucom88-hardware-osc-values (make <sxmml-lfo> :id 'o3 :type 'opna-osc :value '(1 7)))))
  (for-each
   (match-lambda
     [(label type val)
      (test* #"opna-osc 異常値を拒否する: ~label" (test-error <sxmml-value-error>)
             (sxmml-mucom88-hardware-osc-values (make <sxmml-lfo> :id 'bad :type type :value val)))])
   '(("type違い(hardware)" hardware (1 5))
     ("type違い(default)" default (1 5))
     ("要素数不足" opna-osc (1))
     ("要素数超過" opna-osc (1 5 0))
     ("非リスト" opna-osc 5)
     ("enable負値" opna-osc (-1 5))
     ("enable上限超過" opna-osc (2 5))
     ("enable非整数" opna-osc (1.0 5))
     ("speed負値" opna-osc (1 -1))
     ("speed上限超過" opna-osc (1 8))
     ("speed非整数" opna-osc (1 5.5))))

  (test* "hardware 型の境界値を受理する"
         '((0 0) (7 0) (0 3) (7 3))
         (list (sxmml-mucom88-hardware-lfo-values (make <sxmml-lfo> :id 'h0 :type 'hardware :value '(0 0)))
               (sxmml-mucom88-hardware-lfo-values (make <sxmml-lfo> :id 'h1 :type 'hardware :value '(7 0)))
               (sxmml-mucom88-hardware-lfo-values (make <sxmml-lfo> :id 'h2 :type 'hardware :value '(0 3)))
               (sxmml-mucom88-hardware-lfo-values (make <sxmml-lfo> :id 'h3 :type 'hardware :value '(7 3)))))
  (for-each
   (match-lambda
     [(label type val)
      (test* #"hardware 型異常値を拒否する: ~label" (test-error <sxmml-value-error>)
             (sxmml-mucom88-hardware-lfo-values (make <sxmml-lfo> :id 'bad :type type :value val)))])
   '(("type違い(opna-osc)" opna-osc (3 2))
     ("type違い(default)" default (3 2))
     ("要素数不足" hardware (3))
     ("3値目delayは当面拒否" hardware (3 2 10))
     ("非リスト" hardware 3)
     ("pms負値" hardware (-1 2))
     ("pms上限超過" hardware (8 2))
     ("pms非整数" hardware (3.5 2))
     ("ams負値" hardware (3 -1))
     ("ams上限超過(4でパンbit破壊)" hardware (3 4))
     ("ams非整数" hardware (3 1.5))))

  ;; 9-2. 最適化フィルタ（Pass 1 / Pass 2 / -O 1〜4, -O 9, 並列 -O 3 -j 2）
  (with-mucom-env
   (^[]
     (define-lfo osc1 opna-osc '(1 5))
     (define-lfo osc2 opna-osc '(1 3))
     (define-lfo v1 hardware '(3 2))
     (define-lfo v2 hardware '(5 1))
     ;; 反例a: M{v1 hardware} Mt{hardware} M{v2 hardware} c8 の順序が Pass 1 で壊れないこと
     (mml A "M{v1 hardware} Mt{hardware} M{v2 hardware} c8")
     (let1 raw (sxmml-ir-flatten (slot-ref (sxmml-track-get 'A) 'compiled-data))
       (for-each
        (^[level]
          (let* ([opt (sxmml-mucom88-ir-optimize raw level)]
                 [seq (filter-map (^[o] (and (is-a? o <sxmml-mml-lfo-command>)
                                             (list (class-name (class-of o)) (slot-ref o 'value) (slot-ref o 'channel))))
                                  opt)])
            (test* #"反例a: -O ~level で M/Mt/M の順序を保持する"
                   '((<sxmml-mml-lfo> v1 hardware)
                     (<sxmml-mml-lfo-switch> #t hardware)
                     (<sxmml-mml-lfo> v2 hardware))
                   seq)))
        '(0 1 2 3 4 9)))
     ;; 反例b: H{osc1} M{v1 hardware} H{osc2} c8 の順序が Pass 1 で壊れないこと
     (mml B "H{osc1} M{v1 hardware} H{osc2} c8")
     (let1 raw (sxmml-ir-flatten (slot-ref (sxmml-track-get 'B) 'compiled-data))
       (for-each
        (^[level]
          (let* ([opt (sxmml-mucom88-ir-optimize raw level)]
                 [seq (filter-map (^[o] (cond [(is-a? o <sxmml-mml-hardware-lfo>) (list 'H (slot-ref o 'value))]
                                              [(is-a? o <sxmml-mml-lfo>) (list 'M (slot-ref o 'value))]
                                              [else #f]))
                                  opt)])
            (test* #"反例b: -O ~level で H/M/H の順序を保持する"
                   '((H osc1) (M v1) (H osc2))
                   seq)))
        '(0 1 2 3 4 9)))
     ;; Pass 2: 重複する M{v1 hardware} が除去されないこと
     (mml C "H{osc1} M{v1 hardware} c8 M{v1 hardware} d8")
     (let1 raw (sxmml-ir-flatten (slot-ref (sxmml-track-get 'C) 'compiled-data))
       (for-each
        (^[level]
          (let* ([opt (sxmml-mucom88-ir-optimize raw level)]
                 [ms (filter (^[o] (and (is-a? o <sxmml-mml-lfo>) (eq? (slot-ref o 'channel) 'hardware))) opt)])
            (test* #"-O ~level で重複 M{v1 hardware} が残る" '(v1 v1)
                   (map (cut slot-ref <> 'value) ms))))
        '(0 1 2 3 4 9)))))

  ;; 並列経路（-O 3, jobs=2, 2トラック以上）で重複 M{v1 hardware} が残ること
  (with-mucom-env
   (^[]
     (define-lfo osc1 opna-osc '(1 5))
     (define-lfo v1 hardware '(3 2))
     (mml A "H{osc1} M{v1 hardware} c8 M{v1 hardware} d8")
     (mml B "M{v1 hardware} e8 M{v1 hardware} f8")
     (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 3 :jobs 2)]
            [tracks (sxmml-mucom88-tracks-select out)]
            [counts '()])
       (sxmml-mucom88-for-each-track-ir
        (^[part source track ir]
          (when (pair? ir)
            (push! counts (cons part (count (^[o] (and (is-a? o <sxmml-mml-lfo>)
                                                       (eq? (slot-ref o 'channel) 'hardware)))
                                            ir)))))
        tracks out)
       (test* "並列-O 3 -j 2(2トラック以上)で重複M{v1 hardware}が除去されない"
              '((A . 2) (B . 2))
              (reverse counts)))))

  ;; 9-3. sxmml-mucom88-default-osc-speed
  (with-mucom-env
   (^[]
     (define-lfo osc5 opna-osc '(1 5))
     (define-lfo osc5b opna-osc '(1 5))
     (define-lfo osc3 opna-osc '(1 3))
     (define-lfo off opna-osc '(0 0))
     (mml A "H{osc5} c8 H{off} d8")
     (mml B "H{osc5b} e8")
     (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
            [tracks (sxmml-mucom88-tracks-select out)])
       (test* "全opnトラックでenable=1のspeedが1種類ならその整数を返す" 5
              (sxmml-mucom88-default-osc-speed out tracks)))))

  (with-mucom-env
   (^[]
     (define-lfo off opna-osc '(0 3))
     (mml A "H{off} c8")
     (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
            [tracks (sxmml-mucom88-tracks-select out)])
       (test* "enable=0のみのときは#fを返す" #f
              (sxmml-mucom88-default-osc-speed out tracks)))))

  (with-mucom-env
   (^[]
     (mml A "c8")
     (mml G "H{nonfm_only} d8")
     (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
            [tracks (sxmml-mucom88-tracks-select out)])
       (test* "opnにHがなく非opnトラックにHがあっても無視して#fを返す" #f
              (sxmml-mucom88-default-osc-speed out tracks)))))

  (with-mucom-env
   (^[]
     (define-lfo osc5 opna-osc '(1 5))
     (define-lfo osc3 opna-osc '(1 3))
     ;; 未最適化 IR 上で同一時刻に並んだ H{osc5} H{osc3} でも 2 種類として ambiguous を返す
     (mml A "H{osc5} H{osc3} c8")
     (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 2)]
            [tracks (sxmml-mucom88-tracks-select out)])
       (test* "enable=1のspeedが2種類以上ならambiguousを返す（未最適化IRから算出）" 'ambiguous
              (sxmml-mucom88-default-osc-speed out tracks)))))

  (with-mucom-env
   (^[]
     (mml B "H{missing} c8")
     (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
            [tracks (sxmml-mucom88-tracks-select out)]
            [caught (guard (e [else e]) (sxmml-mucom88-default-osc-speed out tracks) #f)])
       (test* "default-osc-speedの未定義IDはトラック文脈付き参照エラー" '(#t B)
              (list (sxmml-reference-error? caught)
                    (and (sxmml-track-context? caught) (sxmml-track-context-track caught)))))))

  (with-mucom-env
   (^[]
     (define-lfo wrong hardware '(3 2))
     (mml C "H{wrong} c8")
     (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
            [tracks (sxmml-mucom88-tracks-select out)]
            [caught (guard (e [else e]) (sxmml-mucom88-default-osc-speed out tracks) #f)])
       (test* "default-osc-speedの定義種別違いはトラック文脈付き値エラー" '(#t C)
              (list (sxmml-value-error? caught)
                    (and (sxmml-track-context? caught) (sxmml-track-context-track caught)))))))

  ;; 9-4. 非 FM トラック（ssg / pcm / rhythm）でのハードウェア LFO 拒否
  (let ()
    (define (check-non-fm track-name source phrase)
      (with-mucom-env
       (^[]
         (define-lfo osc5 opna-osc '(1 5))
         (define-lfo vib hardware '(3 2))
         (if (eq? source 'rhythm)
           (sxmml-ir-register! phrase track-name)
           (eval `(mml ,track-name ,phrase) (current-module)))
         (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
                [track (hash-table-get (slot-ref out 'track) track-name)]
                [caught (guard (e [else e])
                          (sxmml-mucom88-track-prepare out track source (slot-ref track 'ir) 5)
                          #f)])
           (list (sxmml-value-error? caught)
                 (and (sxmml-track-context? caught) (sxmml-track-context-track caught)))))))
    (for-each
     (match-lambda
       [(label tr src phrase)
        (test* #"非FMトラック(~label)のハードウェアLFOを拒否する" (list #t tr)
               (check-non-fm tr src phrase))])
     `(("ssg H" G ssg "H{osc5} c8")
       ("ssg M{hardware}" G ssg "M{vib hardware} c8")
       ("ssg Mt{hardware}" G ssg "Mt{hardware} c8")
       ("ssg Mf{hardware}" G ssg "Mf{hardware} c8")
       ("ssg 1回反復未到達H" G ssg "[c8 : H{osc5} d8]1")
       ("pcm H" J pcm "H{osc5} c8")
       ("pcm M{hardware}" J pcm "M{vib hardware} c8")
       ("rhythm H(直接IR)" L rhythm ,(list (make <sxmml-mml-hardware-lfo> :value 'osc5)))
       ("rhythm M{hardware}(直接IR)" L rhythm ,(list (make <sxmml-mml-lfo> :value 'vib :channel 'hardware))))))

  (with-mucom-env
   (^[]
     (define-lfo osc5 opna-osc '(1 5))
     (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
            [track (hash-table-get (slot-ref out 'track) 'G)])
       (test* "track-prepareは反復構造エラーを不正LFOチャンネルより先に検出する"
              (test-error <sxmml-value-error> #/missing MUCOM88 repeat end/)
              (sxmml-mucom88-track-prepare
               out track 'ssg
               (list (make <sxmml-mml-repeat-start>)
                     (make <sxmml-mml-lfo> :value 'osc5 :channel 'B))
               5))
       (test* "track-prepareは不正LFOチャンネルを非FMハードウェアLFOより先に検出する"
              (test-error <sxmml-value-error> #/invalid MUCOM88 LFO channel/)
              (sxmml-mucom88-track-prepare
               out track 'ssg
               (list (make <sxmml-mml-hardware-lfo> :value 'osc5)
                     (make <sxmml-mml-lfo> :value 'osc5 :channel 'B))
               5)))))

  ;; 9-5. opn トラックの状態解決（sxmml-mucom88-track-prepare）
  (let ()
    (define (op tl) (list 31 10 0 7 1 tl 0 1 0))
    (define (hw-setup)
      (sxmml-opn-voice-set! 'v1 '(0 0) (op 10) (op 10) (op 10) (op 10))
      (define-lfo 0 '(10 1 12 4))
      (define-lfo osc5 opna-osc '(1 5))
      (define-lfo osc3 opna-osc '(1 3))
      (define-lfo off opna-osc '(0 0))
      (define-lfo vib1 hardware '(3 2))
      (define-lfo vib2 hardware '(6 1)))
    (define (prepare phrase :optional (default-speed #f))
      (with-mucom-env
       (^[]
         (hw-setup)
         (mml A phrase)
         (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
                [track (hash-table-get (slot-ref out 'track) 'A)])
           (sxmml-mucom88-track-prepare out track 'opn (slot-ref track 'ir) default-speed)))))
    (define (hw-nodes nodes)
      (append-map (match-lambda
                    [('hw-osc . xs) (list (cons 'hw-osc xs))]
                    [('hw-lfo . xs) (list (cons 'hw-lfo xs))]
                    [('repeat _ front _ back _) (append (hw-nodes front) (hw-nodes back))]
                    [_ '()])
                  nodes))
    (test* "H{osc5}単独とH{off}単独はhw-oscノードを出力する"
           '((hw-osc 1 5) (hw-osc 0 0))
           (hw-nodes (prepare "H{osc5} c8 H{off} d8")))
    (test* "同一時刻のH{osc5}とM{vib1 hardware}はhw-lfo 1命令に統合する"
           '((hw-lfo 5 3 2))
           (hw-nodes (prepare "H{osc5} M{vib1 hardware} c8")))
    (test* "連続するH{osc5} H{osc3}は前のHをフラッシュしてから次を更新する"
           '((hw-osc 1 5) (hw-osc 1 3))
           (hw-nodes (prepare "H{osc5} H{osc3} c8")))
    (test* "トラック内未指定時はdefault-osc-speedで自動補完する"
           '((hw-lfo 5 3 2))
           (hw-nodes (prepare "M{vib1 hardware} c8" 5)))
    (test* "トラック内のH{osc3}がdefault-osc-speedを上書きする"
           '((hw-lfo 5 3 2) (hw-lfo 3 6 1))
           (hw-nodes (prepare "M{vib1 hardware} c8 H{osc3} M{vib2 hardware} d8" 5)))
    (test* "default-osc-speedが#fでH未指定のパート適用はエラー"
           (test-error <sxmml-value-error>)
           (prepare "M{vib1 hardware} c8" #f))
    (test* "default-osc-speedがambiguousでH未指定のパート適用はエラー"
           (test-error <sxmml-value-error>)
           (prepare "M{vib1 hardware} c8" 'ambiguous))
    (test* "H{off}後に再有効化せずM{vib1 hardware}はエラー"
           (test-error <sxmml-value-error>)
           (prepare "H{off} M{vib1 hardware} c8" 5))
    (test* "Mf{hardware}中の単独M{vib2 hardware}は出力せず次のMt{hardware}で反映する"
           '((hw-lfo 5 3 2) (hw-lfo 5 0 0) (hw-lfo 5 6 1))
           (hw-nodes (prepare "H{osc5} M{vib1 hardware} c8 Mf{hardware} M{vib2 hardware} d8 Mt{hardware} e8")))
    (test* "M{vib1 hardware} Mf{hardware}はペア統合してH5,0,0のみ出力しMtでvib1を鳴らす"
           '((hw-lfo 5 0 0) (hw-lfo 5 3 2))
           (hw-nodes (prepare "H{osc5} M{vib1 hardware} Mf{hardware} c8 Mt{hardware} d8")))
    (test* "M{vib1 hardware} Mt{hardware}はペア統合して1回だけ出力する"
           '((hw-lfo 5 3 2))
           (hw-nodes (prepare "H{osc5} M{vib1 hardware} Mt{hardware} c8")))
    (test* "Mf{hardware}直後のM{vib1 hardware} Mt{hardware}はH5,0,0に続き1回だけH5,3,2を出力する"
           '((hw-lfo 5 0 0) (hw-lfo 5 3 2))
           (hw-nodes (prepare "H{osc5} Mf{hardware} M{vib1 hardware} Mt{hardware} c8")))
    (test* "M{id hardware}未設定での単独Mt{hardware}はエラー"
           (test-error <sxmml-value-error>)
           (prepare "H{osc5} Mt{hardware} c8"))
    (test* "speed未確定での単独Mf{hardware}はエラー"
           (test-error <sxmml-value-error>)
           (prepare "Mf{hardware} c8" #f))
    (test* "H{off}後のMf{hardware}はエラー"
           (test-error <sxmml-value-error>)
           (prepare "H{off} Mf{hardware} c8" 5))
    (test* "ソフトLFOのM0とMf{hardware}が隣接しても誤ってペアにならない"
           '(#t (hw-lfo 5 0 0))
           (let1 nodes (prepare "M0 Mf{hardware} c8" 5)
             (list (boolean (any (^[n] (and (is-a? n <sxmml-mucom88-lfo-set>)
                                            (slot-ref n 'enabled)))
                                 nodes))
                   (find (match-lambda [('hw-lfo . _) #t] [_ #f]) nodes))))
    (test* "M{vib1 hardware}とソフトLFOのMfが隣接しても誤ってペアにならない"
           '((hw-lfo 5 3 2) #t)
           (let1 nodes (prepare "M{vib1 hardware} Mf c8" 5)
             (list (find (match-lambda [('hw-lfo . _) #t] [_ #f]) nodes)
                   (boolean (any (^[n] (and (is-a? n <sxmml-mml-lfo-switch>)
                                            (eq? (slot-ref n 'channel) 'A)
                                            (not (slot-ref n 'value))))
                                 nodes)))))
    (test* "タイ直前で保留中のhw-pending-oscがフラッシュされる"
           '((hw-osc 1 5) (hw-osc 1 3))
           (hw-nodes (prepare "H{osc5} c8 H{osc3} & c8")))
    (test* "脱出節付き反復で状態不変なら維持し出口状態はmid-stateを引き継ぐ"
           '(#t (hw-lfo 5 6 1))
           (let1 nodes (prepare "H{osc5} M{vib1 hardware} [M{vib2 hardware} c8 : M{vib1 hardware} d8]2 Mt{hardware} e8")
             (list (boolean (any (^[n] (and (pair? n) (eq? (car n) 'repeat))) nodes))
                   (last (hw-nodes nodes)))))
    (test* "L前未設定でL先頭にH{osc5} M{vib1 hardware}があれば2巡一致検査を通過する"
           '((hw-lfo 5 3 2))
           (hw-nodes (prepare "L H{osc5} M{vib1 hardware} c8")))
    (test* "L跨ぎでspeedが変わる非定常ループは2巡一致検査でエラー"
           (test-error <sxmml-value-error>)
           (prepare "H{osc5} c8 L M{vib1 hardware} d8 H{osc3} e8"))
    (test* "L跨ぎでhw-enabled?が変わる非定常ループは2巡一致検査でエラー"
           (test-error <sxmml-value-error>)
           (prepare "H{osc5} M{vib1 hardware} c8 L M{vib2 hardware} d8 Mf{hardware} e8"))
    (test* "同時刻の@・v(yTL)・p・Hのフラッシュ順が固定されている"
           '(<sxmml-mml-voice> <sxmml-mml-pan> hw-osc ytl <sxmml-mml-note>)
           (map (^[n] (if (pair? n) (car n) (class-name (class-of n))))
                (prepare "@{v1} v100 p3 H{osc5} c8")))
    (let1 nodes (prepare "[H{osc5} c8]2")
      (test* "反復先頭でH{osc5}を設定する有限反復は不動点比較で維持される"
             '(#t ((hw-osc 1 5)))
             (list (boolean (any (^[n] (and (pair? n) (eq? (car n) 'repeat))) nodes))
                   (hw-nodes nodes))))
    (let1 nodes (prepare "[H{osc5} M{vib1 hardware} c8 d8]3 Mf{hardware} e8 Mt{hardware} f8")
      (test* "反復先頭でH{osc}とM{vib hardware}を設定する有限反復は不動点比較で維持され出口状態を引き継ぐ"
             '(#t ((hw-lfo 5 3 2) (hw-lfo 5 0 0) (hw-lfo 5 3 2)))
             (list (boolean (any (^[n] (and (pair? n) (eq? (car n) 'repeat))) nodes))
                   (hw-nodes nodes))))
    (let1 nodes (prepare "H{osc5} [M{vib1 hardware} c8 H{osc3} d8]2")
      (test* "周回ごとにspeedが変わるハードウェアLFO有限反復は自動展開される"
             '(#f ((hw-osc 1 5) (hw-lfo 5 3 2) (hw-osc 1 3) (hw-lfo 3 3 2) (hw-osc 1 3)))
             (list (boolean (any (^[n] (and (pair? n) (eq? (car n) 'repeat))) nodes))
                   (hw-nodes nodes))))
    (let1 nodes (prepare "H{osc5} [M{vib1 hardware} c8 Mf{hardware} d8]2")
      (test* "周回ごとにhw-enabled?が変わるハードウェアLFO有限反復は自動展開される"
             '(#f ((hw-osc 1 5) (hw-lfo 5 3 2) (hw-lfo 5 0 0) (hw-lfo 5 0 0)))
             (list (boolean (any (^[n] (and (pair? n) (eq? (car n) 'repeat))) nodes))
                   (hw-nodes nodes))))
    (test* "数値IDのH0とM{1 hardware}をエンドツーエンドで解決する"
           '((hw-lfo 5 3 2))
           (with-mucom-env
            (^[]
              (define-lfo 0 opna-osc '(1 5))
              (define-lfo 1 hardware '(3 2))
              (mml A "H0 M{1 hardware} c8")
              (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
                     [track (hash-table-get (slot-ref out 'track) 'A)])
                (hw-nodes (sxmml-mucom88-track-prepare out track 'opn (slot-ref track 'ir) #f))))))))

;; 10. 有限反復の不動点維持判定（#229）
(let ()
  (define (prepare-track setup track-name source phrase)
    (with-mucom-env
     (^[]
       (setup)
       (if (eq? source 'rhythm)
         (eval `(rhythm ,track-name ,phrase) (current-module))
         (eval `(mml ,track-name ,phrase) (current-module)))
       (let* ([out (make-sxmml-output-environment (sxmml-environment) :output #f :optimize 0)]
              [track (hash-table-get (slot-ref out 'track) track-name)])
         (sxmml-mucom88-track-prepare out track source (slot-ref track 'ir))))))
  (define (op tl) (list 31 10 0 7 1 tl 0 1 0))
  (define (fm-setup)
    (sxmml-opn-voice-set! 'al0 '(0 0) (op 10) (op 20) (op 30) (op 15)))
  (define (has-repeat? nodes)
    (boolean (any (^[n] (and (pair? n) (eq? (car n) 'repeat))) nodes)))
  (define (ytls nodes)
    (append-map (match-lambda
                  [('ytl . pairs) (list pairs)]
                  [('repeat _ front _ back _) (append (ytls front) (ytls back))]
                  [_ '()])
                nodes))
  (define (note-values nodes)
    (append-map (^[n]
                  (cond [(and (pair? n) (eq? (car n) 'repeat))
                         (append (note-values (list-ref n 2)) (note-values (list-ref n 4)))]
                        [(eq? (class-of n) <sxmml-mml-note>) (list (slot-ref n 'value))]
                        [else '()]))
                nodes))
  (define (rvols nodes)
    (append-map (match-lambda
                  [('rhythm-volume . vals) (list vals)]
                  [('repeat _ front _ back _) (append (rvols front) (rvols back))]
                  [_ '()])
                nodes))

  ;; FM yTL
  (let1 nodes (prepare-track fm-setup 'A 'opn "[@{al0} v100 c8 d8]3 (e8")
    (test* "未設定入口からFM @とvを絶対設定する反復は維持され出口音量を引き継ぐ"
           '(#t (((4 . 42)) ((4 . 46))))
           (list (has-repeat? nodes) (ytls nodes))))
  (let1 nodes (prepare-track fm-setup 'A 'opn "[@{al0} c8 v100]2")
    (test* "1周目と2周目でyTL位置が異なる反復は展開される"
           '(#f (((4 . 42)) ((4 . 42))))
           (list (has-repeat? nodes) (ytls nodes))))

  ;; 移調 K
  (let1 nodes (prepare-track (^[] #f) 'G 'ssg "[K2 c8 d8]3 c8")
    (test* "反復先頭で絶対移調K2を設定する反復は維持され出口移調を引き継ぐ"
           '(#t (50 52 50))
           (list (has-repeat? nodes) (note-values nodes))))
  (let1 nodes (prepare-track (^[] #f) 'G 'ssg "[K2 /{c d}8]2")
    (test* "移調付きポルタメントを含む反復もnode-equal?の値比較で不動点維持される"
           '(#t (50 . 52))
           (list (has-repeat? nodes)
                 (slot-ref (find (cut is-a? <> <sxmml-mml-portamento>)
                                 (list-ref (find (^[n] (and (pair? n) (eq? (car n) 'repeat))) nodes) 2))
                           'value))))
  (let1 nodes (prepare-track (^[] #f) 'G 'ssg "[K*1]2 c8")
    (test* "空出力でも終了状態が不動点でない反復は維持せず展開して移調を引き継ぐ"
           '(#f (50))
           (list (has-repeat? nodes) (note-values nodes))))

  ;; リズム音量
  (let1 nodes (prepare-track (^[] #f) 'L 'rhythm "[V50 @b8]3 vs10 @s8")
    (test* "単一絶対指定のリズム音量反復は維持され出口状態を引き継ぐ"
           '(#t ((50 0 0 0 0 0 0) (50 0 10 0 0 0 0)))
           (list (has-repeat? nodes) (rvols nodes))))
  (let1 nodes (prepare-track (^[] #f) 'L 'rhythm "[V50 vb20 @b8]3")
    (test* "1周目と2周目で出力が異なる複数リズム音量反復は展開される"
           '(#f ((50 0 0 0 0 0 0) (50 20 0 0 0 0 0)
                 (50 20 0 0 0 0 0) (50 20 0 0 0 0 0)
                 (50 20 0 0 0 0 0) (50 20 0 0 0 0 0)))
           (list (has-repeat? nodes) (rvols nodes))))
  (let1 nodes (prepare-track (^[] #f) 'L 'rhythm "[)b1 @b8]3")
    (test* "相対リズム音量変更の反復は展開される"
           '(#f ((0 1 0 0 0 0 0) (0 2 0 0 0 0 0) (0 3 0 0 0 0 0)))
           (list (has-repeat? nodes) (rvols nodes))))

  ;; 脱出節付き反復（n = 2 と n >= 3）
  (let1 nodes (prepare-track (^[] #f) 'G 'ssg "[r8 : K2 d8]2 c8")
    (test* "脱出節付きn=2反復はfront一致で維持されmid2(K2)を後続へ引き継ぐ"
           '(#t (52 50))
           (list (has-repeat? nodes) (note-values nodes))))
  (let1 nodes (prepare-track fm-setup 'A 'opn "@{al0} v20 [c8 : v*-20 d8]2 v*30 e8")
    (test* "脱出節付きn=2反復は未到達の2回目backを評価せず偽エラーを防ぎmid2(v0)を引き継ぐ"
           '(#t (((4 . 122)) ((4 . 127)) ((4 . 112))))
           (list (has-repeat? nodes) (ytls nodes))))
  (let1 nodes (prepare-track (^[] #f) 'G 'ssg "[r8 : K2]3 c8")
    (test* "脱出節付きn=3反復は不動点維持されmid2(K2)を後続へ引き継ぐ"
           '(#t (50))
           (list (has-repeat? nodes) (note-values nodes))))
  (let1 nodes (prepare-track (^[] #f) 'G 'ssg "K5 [K0 c8 : K2 d8]3 e8")
    (test* "入口状態と異なる脱出節付きn=3反復も不動点維持されmid2(K0)を引き継ぐ"
           '(#t (48 52 52))
           (list (has-repeat? nodes) (note-values nodes))))
  (let1 nodes (prepare-track (^[] #f) 'G 'ssg "[r8 : K*1]3 c8")
    (test* "脱出節付きn=3反復でback状態が収束しない場合は展開され最終移調を引き継ぐ"
           '(#f (50))
           (list (has-repeat? nodes) (note-values nodes))))
  (let1 nodes (prepare-track (^[] #f) 'G 'ssg "[r8 : d8 K2]3 c8")
    (test* "脱出節付きn=3反復でfrontと終了状態が一致してもback出力が異なれば展開される"
           '(#f (50 52 50))
           (list (has-repeat? nodes) (note-values nodes))))

  ;; 入れ子反復と複数楽器リズムの L
  (let1 nodes (prepare-track fm-setup 'A 'opn "[[@{al0} v100 c8]2]2")
    (test* "入れ子反復でも外側・内側ともに不動点維持される"
           '(#t #t (((4 . 42))))
           (list (has-repeat? nodes)
                 (has-repeat? (list-ref (find (^[n] (and (pair? n) (eq? (car n) 'repeat))) nodes) 2))
                 (ytls nodes))))
  (let1 nodes (prepare-track (^[] #f) 'L 'rhythm "L [V50 @b8]2 @s8")
    (test* "リズムL内の不動点反復と複数楽器が正しく維持される"
           '(#t ((50 0 0 0 0 0 0)))
           (list (has-repeat? nodes) (rvols nodes)))))

;; R-03: MUCOM88 の最適化水準別（0〜4, 9）の平坦化 IR 要素数削減
(let ()
  (define (counts phrase)
    (with-mucom-env
     (^[]
       (mml G phrase)
       (let1 ir (sxmml-ir-flatten (slot-ref (sxmml-track-get 'G) 'compiled-data))
         (map (^[lv] (length (sxmml-mucom88-ir-optimize ir lv))) '(0 1 2 3 4 9))))))
  (dolist [case '(("v8v8c8r8r8"       (5 4 3 3 3 3))
                  ("r8r8r8r8r8r8r8r8" (8 8 1 1 1 1))
                  ("c8d8c8d8c8d8c8d8" (8 8 8 4 4 4))
                  ("[c8c8c8c8c8c8]2"  (8 8 8 5 3 3))
                  ("[c8c8c8c8]2"      (6 6 6 6 3 3))
                  ("[v8c8]2"          (4 4 4 4 4 3)))]
    (test* #"R-03 MUCOM88水準別要素数削減: ~(car case)"
           (cadr case) (counts (car case)))))

(test-end :exit-on-failure #t)
