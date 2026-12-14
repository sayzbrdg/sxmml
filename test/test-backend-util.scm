;;;
;;; sxmml.backend-util の検査
;;;

(use gauche.test)
(use file.util)
(use srfi.1)

(test-start "sxmml.backend-util")
(use sxmml.backend-util)
(test-module 'sxmml.backend-util)
(use sxmml.classes)

;; sxmml-backend-with-track-context
(let ([track-a (make <sxmml-output-track> :name 'A :sound-source 'opn)]
      [track-b (make <sxmml-output-track> :name 'B :sound-source 'ssg)]
      [caught (^[thunk] (guard (e [else e]) (thunk)))])
  (test* "正常終了時は thunk の戻り値を返す" 42
         (sxmml-backend-with-track-context track-a (^[] 42)))
  (test* "既知の <sxmml-error> にトラック文脈を付与する"
         '(#t "bad" A)
         (let1 e (caught (^[] (sxmml-backend-with-track-context
                               track-a (^[] (error <sxmml-value-error> "bad")))))
           (list (sxmml-value-error? e) (condition-message e) (sxmml-track-context-track e))))
  (test* "既にトラック文脈がある場合は内側のトラック名を保持する"
         '("inner" B)
         (let1 e (caught (^[] (sxmml-backend-with-track-context
                               track-a
                               (^[] (sxmml-backend-with-track-context
                                     track-b (^[] (error <sxmml-value-error> "inner")))))))
           (list (condition-message e) (sxmml-track-context-track e))))
  (let1 unknown (make-condition <error> 'message "unknown")
    (test* "未知の Gauche エラーはそのまま通過する" #t
           (eq? unknown (caught (^[] (sxmml-backend-with-track-context
                                      track-a (^[] (raise unknown)))))))))

;; sxmml-backend-bounded-integer
(test* "境界値と中間値を受理して返す" '(-10 0 127)
       (list (sxmml-backend-bounded-integer "v" -10 -10 127)
             (sxmml-backend-bounded-integer "v" 0 -10 127)
             (sxmml-backend-bounded-integer "v" 127 -10 127)))
(test* "範囲外の整数を <sxmml-value-error> で拒否する"
       (test-error <sxmml-value-error> "invalid volume: 128 (expected an integer from 0 to 127)")
       (sxmml-backend-bounded-integer "volume" 128 0 127))
(test* "非整数を <sxmml-value-error> で拒否する"
       (test-error <sxmml-value-error> "invalid volume: 1.5 (expected an integer from 0 to 127)")
       (sxmml-backend-bounded-integer "volume" 1.5 0 127))

;; sxmml-backend-table-lookup
(let1 tbl (make-hash-table 'eq?)
  (hash-table-put! tbl 'lead '(1 2 3))
  (test* "登録済みの定義を引ける" '(1 2 3)
         (sxmml-backend-table-lookup tbl 'lead "voice"))
  (test* "未登録キーは <sxmml-reference-error> を送出する"
         (test-error <sxmml-reference-error> "undefined voice: bass")
         (sxmml-backend-table-lookup tbl 'bass "voice"))
  (test* "テーブルが #f の場合も <sxmml-reference-error> を送出する"
         (test-error <sxmml-reference-error> "undefined LFO: vib")
         (sxmml-backend-table-lookup #f 'vib "LFO")))

;; sxmml-backend-csv
(test* "数値列をカンマ区切り文字列へ変換する" '("" "7" "1,-2,30")
       (list (sxmml-backend-csv '())
             (sxmml-backend-csv '(7))
             (sxmml-backend-csv '(1 -2 30))))

;; sxmml-backend-output-file-atomic / sxmml-backend-output-text-file
(let1 dir (sys-mkdtemp (build-path (temporary-directory) "sxmml-backend-util-test"))
  (unwind-protect
      (let ([bin-path (build-path dir "out.bin")]
            [txt-path (build-path dir "out.txt")])
        (sxmml-backend-output-file-atomic bin-path (^[p] (display "ABC" p)))
        (test* "バイナリを原子的に書き出せる" "ABC" (file->string bin-path))
        (sxmml-backend-output-text-file txt-path "cp932" (^[] (display "テスト\r\n")))
        (test* "CP932 テキストを原子的に書き出せる" "テスト\r\n"
               (file->string txt-path :encoding "cp932"))
        (test* "出力途中の例外時は既存ファイルを変更せず一時ファイルも残さない"
               '(#t "テスト\r\n" 2)
               (let1 failed?
                   (guard (e [(sxmml-value-error? e) #t] [else #f])
                     (sxmml-backend-output-text-file
                      txt-path "UTF-8"
                      (^[] (display "broken") (error <sxmml-value-error> "abort"))))
                 (list failed?
                       (file->string txt-path :encoding "cp932")
                       (length (directory-list dir :children? #t))))))
    (remove-directory* dir)))

;; sxmml-backend-warn-ignored-track
(test* "未対応音源の警告を標準エラーへ出力する"
       "warning: fmp7: ignoring track X (unsupported sound-source: rhythm)\n"
       (call-with-output-string
         (^[p]
           (with-error-to-port p
             (^[] (sxmml-backend-warn-ignored-track
                   'fmp7 (make <sxmml-output-track> :name 'X :sound-source 'rhythm)))))))

;; sxmml-backend-ir-copy
(let* ([orig (make <sxmml-mml-lfo> :value 'vib :channel #f)]
       [copied (sxmml-backend-ir-copy orig 'channel 'A)])
  (test* "浅コピーでスロットを上書きし元オブジェクトは変更しない"
         '(#t #f vib #f A)
         (list (equal? (class-of orig) (class-of copied))
               (eq? orig copied)
               (slot-ref copied 'value)
               (slot-ref orig 'channel)
               (slot-ref copied 'channel)))
  (test* "上書き引数が奇数個なら <sxmml-value-error> を送出する"
         (test-error <sxmml-value-error>)
         (sxmml-backend-ir-copy orig 'channel))
  (let* ([unbound (make <sxmml-mml-note>)]
         [plain (sxmml-backend-ir-copy unbound)]
         [partial (sxmml-backend-ir-copy unbound 'ticks 24)])
    (test* "0 個上書きおよび部分上書きで未束縛スロットは未束縛のまま保持する"
           '(#f #f #f #t #f #f #t 24)
           (list (eq? unbound plain)
                 (slot-bound? unbound 'value)
                 (slot-bound? plain 'value)
                 (slot-bound? plain 'ticks)
                 (slot-ref plain 'ticks)
                 (slot-bound? partial 'value)
                 (slot-bound? partial 'ticks)
                 (slot-ref partial 'ticks)))))

;; sxmml-backend-hardware-lfo-command?
(test* "hardware チャンネルの LFO 命令のみ真を返す"
       '(#t #t #f #f #f)
       (map sxmml-backend-hardware-lfo-command?
            (list (make <sxmml-mml-lfo> :value 'h1 :channel 'hardware)
                  (make <sxmml-mml-lfo-switch> :value #t :channel 'hardware)
                  (make <sxmml-mml-lfo> :value 's1 :channel 'A)
                  (make <sxmml-mml-lfo-switch> :value #t :channel #f)
                  (make <sxmml-mml-note> :value 48 :ticks 12))))

;; sxmml-backend-lfo-extract-paired-switch
(let* ([vol (make <sxmml-mml-volume> :value 10)]
       [other-lfo (make <sxmml-mml-lfo> :value 'b :channel 'B)]
       [sw-a (make <sxmml-mml-lfo-switch> :value #t :channel 'A)]
       [lfo-a2 (make <sxmml-mml-lfo> :value 'a2 :channel 'A)]
       [note (make <sxmml-mml-note> :value 48 :ticks 12)])
  (receive (sw rest) (sxmml-backend-lfo-extract-paired-switch (list vol other-lfo sw-a note) 'A)
    (test* "同一時刻の設定や他チャンネル LFO を跨いで同一チャンネルのスイッチを吸収する"
           (list sw-a (list vol other-lfo note))
           (list sw rest)))
  (receive (sw rest) (sxmml-backend-lfo-extract-paired-switch (list vol lfo-a2 sw-a) 'A)
    (test* "同一チャンネルの次の LFO 定義は越えない"
           (list #f (list vol lfo-a2 sw-a))
           (list sw rest)))
  (receive (sw rest) (sxmml-backend-lfo-extract-paired-switch (list vol note sw-a) 'A)
    (test* "音符は越えない"
           (list #f (list vol note sw-a))
           (list sw rest)))
  (let1 rep-node (list 'repeat (make <sxmml-mml-repeat-start>) (list note) #f '() (make <sxmml-mml-repeat-end> :value 2))
    (receive (sw rest) (sxmml-backend-lfo-extract-paired-switch (list vol rep-node sw-a) 'A)
      (test* "反復木ノード（ペア）は越えない"
             (list #f (list vol rep-node sw-a))
             (list sw rest)))))

;; sxmml-backend-repeat-tree-parse / map / flatten
(let* ([s (make <sxmml-mml-repeat-start>)]
       [b (make <sxmml-mml-repeat-break>)]
       [e (make <sxmml-mml-repeat-end> :value 2)]
       [l (make <sxmml-mml-loop>)]
       [n1 (make <sxmml-mml-note> :value 48 :ticks 12)]
       [n2 (make <sxmml-mml-note> :value 50 :ticks 12)]
       [ir (list l s n1 b n2 e)]
       [tree (sxmml-backend-repeat-tree-parse ir "TEST" :max-depth 2)])
  (test* "構築した反復木を平坦化すると元の列へ戻る"
         ir
         (sxmml-backend-repeat-tree-flatten tree))
  (test* "map で反復構造を保ったまま葉を変換できる"
         (list l s 48 b 50 e)
         (sxmml-backend-repeat-tree-flatten
          (sxmml-backend-repeat-tree-map
           (^[obj] (if (is-a? obj <sxmml-mml-note>) (slot-ref obj 'value) obj))
           tree)))
  (test* "入れ子上限を超えると <sxmml-value-error> を送出する"
         (test-error <sxmml-value-error> "TEST repeat nesting exceeds max depth 1")
         (sxmml-backend-repeat-tree-parse (list s s n1 e e) "TEST" :max-depth 1))
  (test* "max-depth が #f なら入れ子上限を課さない"
         (list s s n1 e e)
         (sxmml-backend-repeat-tree-flatten
          (sxmml-backend-repeat-tree-parse (list s s n1 e e) "TEST" :max-depth #f)))
  (test* "反復内の L は拒否する"
         (test-error <sxmml-value-error> "invalid TEST loop position")
         (sxmml-backend-repeat-tree-parse (list s l e) "TEST"))
  (test* "終端欠落は拒否する"
         (test-error <sxmml-value-error> "missing TEST repeat end")
         (sxmml-backend-repeat-tree-parse (list s n1) "TEST"))
  (test* "余剰区切りは拒否する"
         (test-error <sxmml-value-error> "unexpected TEST repeat delimiter")
         (sxmml-backend-repeat-tree-parse (list n1 e) "TEST"))
  (test* "回数範囲外は拒否する"
         (test-error <sxmml-value-error> "invalid repeat count: 0 (expected an integer from 1 to 255)")
         (sxmml-backend-repeat-tree-parse (list s n1 (make <sxmml-mml-repeat-end> :value 0)) "TEST")))

;; sxmml-backend-ir-optimize
(let* ([v1 (make <sxmml-mml-volume> :value 10)]
       [v2 (make <sxmml-mml-volume> :value 12)]
       [n (make <sxmml-mml-note> :value 48 :ticks 12)]
       ;; 長さ 12: 先頭 v1 のあと (v2 n) が 5 回＋n が 1 回（合計 n が 6 回）
       [ir (list v1 v2 n v2 n v2 n v2 n v2 n n)])
  (test* "level 0 以下は入力をそのまま返す" (list ir ir)
         (list (sxmml-backend-ir-optimize ir 0)
               (sxmml-backend-ir-optimize ir -1)))
  (test* "level 1 は局所整理のみ行う（先頭 v1 のみ除去）" 11
         (length (sxmml-backend-ir-optimize ir 1)))
  (test* "level 2 は冗長設定も除去する（残る v2 4 個を除去）" 7
         (length (sxmml-backend-ir-optimize ir 2)))
  (test* "target? で対象外にした設定は残る" 12
         (length (sxmml-backend-ir-optimize ir 2
                   :local-target? (^[x] (not (is-a? x <sxmml-mml-volume>)))
                   :state-target? (^[x] (not (is-a? x <sxmml-mml-volume>))))))
  (test* "level 3・4・5・9 で反復圧縮が動作する"
         '(#t #t #t #t)
         (map (^[lv] (any (cut is-a? <> <sxmml-mml-repeat-start>)
                          (sxmml-backend-ir-optimize ir lv :max-depth 16)))
              '(3 4 5 9)))
  (let1 warn (with-module sxmml.backend-util %warn-large-search)
    (test* "大探索警告は track-name ありでトラック名を添える"
           "warning: track A: full-width repeat search over 3073 elements may take a long time. Press Ctrl-C to interrupt. If there is no response, press Ctrl-C again.\n"
           (call-with-output-string
             (^[p] (with-error-to-port p (^[] (warn 'A 3073))))))
    (test* "大探索警告は track-name なしでトラック名を省く"
           "warning: full-width repeat search over 4000 elements may take a long time. Press Ctrl-C to interrupt. If there is no response, press Ctrl-C again.\n"
           (call-with-output-string
             (^[p] (with-error-to-port p (^[] (warn #f 4000))))))))

(test-end :exit-on-failure #t)
