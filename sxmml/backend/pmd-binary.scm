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

(define-module sxmml.backend.pmd-binary
  (use gauche.charconv)
  (use gauche.uvector)
  (use file.util)
  (use util.match)
  (use sxmml.classes)
  (use sxmml.environment)
  (use sxmml.compiler)
  (use sxmml.output)
  (use sxmml.voice)
  (use sxmml.util)
  (use sxmml.backend.pmd)
  (export <sxmml-pmd-binary-environment>
          sxmml-pmd3-binary-output sxmml-pmd4-binary-output sxmml-pmd-binary-output
          ))
(select-module sxmml.backend.pmd-binary)

;;;
;;; クラス
;;;

;; バイナリ生成中の作業バッファとメタ情報を保持するクラス。
;; `initialize` メソッドが `track` ベクタの各要素へ 65600 バイトの `u8vector` を確保する。
;; `mode` は PMD3 向けが `'fc88`、PMD4 向けが `#f`。
(define-class <sxmml-pmd-binary-environment> ()
  ([offset :init-keyword :offset] [mode :init-keyword :mode :init-value #f]
   [head :init-form (make-u8vector 26 0)] [head-length :init-keyword :head-length :init-value 26]
   [track :init-keyword :track :init-form (make-vector 13)]
   [track-length :init-keyword :track-length :init-form (make-vector 13 0)]
   [max-total-ticks :init-value 0] [max-loop-ticks :init-value 0]
   [fm-voices :init-keyword :fm-voices]
   [environment :init-keyword :environment]))

(define-class <sxmml-pmd-binary-track-environment> ()
  ([work :init-keyword :work]
   [buffer :init-keyword :buffer]
   [base-offset :init-keyword :base-offset]
   [voice-set! :init-keyword :voice-set!]
   [volume-set! :init-keyword :volume-set!]
   [volume-change-set! :init-keyword :volume-change-set!]))

(define-method initialize ([self <sxmml-pmd-binary-environment>] initargs)
  (next-method)
  (let1 track (slot-ref self 'track)
    (vector-for-each-with-index (^[i v] (vector-set! track i (make-u8vector 65600 0))) track)))

;; 大きさの上限を超えたときに、エラーに表示する生成中の場所
(define %pmd-section (make-parameter #f))

;;;
;;; 変換手続き
;;;

;; 出力環境 `env` から PMD3 向け（`mode` を `'fc88`）のバイナリ（`.m`）を生成し、`<sxmml-output-result>` を返す。
;; 出力先が `#f` の場合、または PMD3 非対応機能（拡張設定・FM3EX・PPZ8・スロット選択・LFO チャンネル `B`・
;; 3 値 `evolution` LFO・3 値 `hardware` LFO・5 値/6 値エンベロープ）の使用時は `<sxmml-value-error>` になる。
(define (sxmml-pmd3-binary-output env)
  (%sxmml-pmdx-binary-output env 'fc88))

;; `sxmml-pmd-binary-output` と同じ PMD4 向けの公開出力手続き。
(define (sxmml-pmd4-binary-output env)
  (%sxmml-pmdx-binary-output env #f))

;; 出力環境 `env` から PMD4 向けのバイナリ（`.m`）を生成し、`<sxmml-output-result>` を返す。
;; `env` の `output` が `#f` の場合は `<sxmml-value-error>`（`output file is not specified`）になる。
(define (sxmml-pmd-binary-output env)
  (%sxmml-pmdx-binary-output env #f))

(define (%pmd-initial-commands settings source)
  (define (extended? key) (eq? (assq-ref settings key) 'extend))
  (list->u8vector
   (append (if (and (eq? source 'ssg) (extended? 'detune)) '(#xcc 1) ())
           (if (and (memq source '(ssg pcm)) (extended? 'envelopespeed)) '(#xc9 1) ())
           (if (extended? 'lfospeed) '(#xca 1 #xbb 1) ()))))

(define (%sxmml-pmdx-binary-output env mode)
  (unless (slot-ref env 'output)
    (error <sxmml-value-error> "output file is not specified"))
  (let* ([tracks (sxmml-pmd-output-tracks-select env 'pmd-binary)]
         [fm3ex-count (length (sxmml-pmd-fm3ex-parts tracks))]
         [ppz-count (length (sxmml-pmd-ppz-parts tracks))]
         [sections (+ 13 fm3ex-count ppz-count)]
         [settings (sxmml-pmd-extended-settings (slot-ref env 'metadata))]
         [fm-prefix (%pmd-initial-commands settings 'opn)]
         [ssg-prefix (%pmd-initial-commands settings 'ssg)]
         [pcm-prefix (%pmd-initial-commands settings 'pcm)]
         [work (make <sxmml-pmd-binary-environment>
                 :offset 26 :head-length 26 :mode mode :environment env
                 :track (make-vector sections) :track-length (make-vector sections 0)
                 :fm-voices (make <sxmml-pmd-fm-voices> :definitions (sxmml-voice-table-find env 'opn)))]
         [rhythm ()]
         [rhythm-loop? #f])
    (define (write-prefix! i start commands)
      (u8vector-copy! (vector-ref (slot-ref work 'track) i) start commands)
      (+ start (u8vector-length commands)))
    (when (and (eq? mode 'fc88) (pair? settings))
      (errorf <sxmml-value-error> "unsupported setting in PMD3: ~a" (caar settings)))
    (when (and (positive? fm3ex-count) (eq? mode 'fc88))
      (error <sxmml-value-error> "FM3EX tracks are unsupported in PMD3"))
    (when (and (positive? ppz-count) (eq? mode 'fc88))
      (error <sxmml-value-error> "PPZ8 tracks are unsupported in PMD3"))
    (u8vector-set! (slot-ref work 'head) 0 (slot-ref work 'head-length))
    (sxmml-pmd-for-each-track-ir
     (^[i part source track ir]
       (when track (%ticks-update! work track))
       (parameterize ([%pmd-section (format #f "track ~a" part)])
         (let1 header-offset (* 2 (+ i 1))
           (case source
             [(opn)
              (when (and (zero? i) (positive? fm3ex-count))
                (u8vector-set! (vector-ref (slot-ref work 'track) 0) 0 #xc6))
              (%fm-track-u8vector-set! work i header-offset ir
                                       (write-prefix! i (if (and (zero? i) (positive? fm3ex-count)) 7 0) fm-prefix))]
             [(ssg) (%ssg-track-u8vector-set! work i header-offset ir (write-prefix! i 0 ssg-prefix))]
             [(pcm)
              (when (positive? ppz-count)
                (u8vector-set! (vector-ref (slot-ref work 'track) i) 0 #xb4))
              (%pcm-track-u8vector-set! work i header-offset ir source
                                        (write-prefix! i (if (zero? ppz-count) 0 17) pcm-prefix))]
             [(rhythm)
              (set! rhythm ir)
              (set! rhythm-loop? (boolean (find (cut is-a? <> <sxmml-mml-loop>) ir)))
              (%pmd-rhythm-deploy-track-u8vector-set! work rhythm-loop? ir)]
             [(fm3ex)
              ;; K の直後に各 FM3EX 本文を書き、その先頭を A の参照表に登録する。
              (receive (lo hi) (%short->le-bytes (slot-ref work 'offset))
                (let ([a (vector-ref (slot-ref work 'track) 0)] [entry (+ 1 (* 2 (- i 11)))])
                  (u8vector-set! a entry lo)
                  (u8vector-set! a (+ entry 1) hi)))
              (%fm-track-u8vector-set! work i #f ir (write-prefix! i 0 fm-prefix))]
             [(ppz8)
              ;; FM3EX（あれば）の直後に各 PPZ8 本文を書き、その先頭を J の参照表に登録する。
              (receive (lo hi) (%short->le-bytes (slot-ref work 'offset))
                (let ([j (vector-ref (slot-ref work 'track) 9)] [entry (+ 1 (* 2 (- i 11 fm3ex-count)))])
                  (u8vector-set! j entry lo)
                  (u8vector-set! j (+ entry 1) hi)))
              (%pcm-track-u8vector-set! work i #f ir source (write-prefix! i 0 pcm-prefix))]))))
     tracks env)
    (parameterize ([%pmd-section "track L"])
      (receive (lo hi) (%short->le-bytes (slot-ref work 'offset))
        (u8vector-set! (slot-ref work 'head) 22 lo)
        (u8vector-set! (slot-ref work 'head) 23 hi))
      (%pmd-rhythm-definition-track-u8vector-set! work rhythm-loop? rhythm))
    (%pmd-meta-track-u8vector-set! work)
    (%size-check (slot-ref work 'offset))
    (make <sxmml-output-result> :output (%pmd-binary-output work)
          :track-names (filter-map (^[t] (and t (slot-ref t 'name))) tracks))))


(define (%fm-track-u8vector-set! work index hoffset lis start)
  (%pmd-track-u8vector-set! work index hoffset lis
                            (cut %pmd-fm-voice-set! work <> <> <>)
                            %pmd-fm-volume-set!
                            %pmd-fm-volume-change-set! start))

(define (%ssg-track-u8vector-set! work index hoffset lis start)
  (%pmd-track-u8vector-set! work index hoffset lis
                            %pmd-ssg-voice-set!
                            %pmd-ssg-volume-set!
                            %pmd-ssg-volume-change-set! start))

(define (%pcm-track-u8vector-set! work index hoffset lis source start)
  (%pmd-track-u8vector-set! work index hoffset lis
                            (cut %pmd-pcm-voice-set! (slot-ref work 'environment) <> <> <> source)
                            %pmd-pcm-volume-set!
                            %pmd-pcm-volume-change-set! start))

(define (%pmd-track-u8vector-set! work index hoffset lis voiceproc volproc volcproc start)
  (define u8vec (vector-ref (slot-ref work 'track) index))
  (define overall-offset (slot-ref work 'offset))
  (define context
    (make <sxmml-pmd-binary-track-environment>
      :work work :buffer u8vec :base-offset overall-offset
      :voice-set! voiceproc :volume-set! volproc :volume-change-set! volcproc))
  (let loop ([rest lis] [track-offset start] [loop-seen? #f] [repeat-stack ()])
    (%size-check (+ overall-offset track-offset))
    (if (null? rest)
      (begin
        (%size-check (+ overall-offset track-offset 1))
        (u8vector-set! u8vec track-offset #x80)
        (vector-set! (slot-ref work 'track-length) index (+ track-offset 1))
        (slot-set! work 'offset (+ overall-offset track-offset 1))
        (when hoffset
          (receive (lb hb) (%short->le-bytes (slot-ref work 'offset))
            (u8vector-set! (slot-ref work 'head) hoffset lb)
            (u8vector-set! (slot-ref work 'head) (+ hoffset 1) hb)))
        work)
      (receive (next-offset next-loop-seen? next-repeat-stack)
          (%pmd-ir-u8vector-set! context (car rest) track-offset loop-seen? repeat-stack)
        (loop (cdr rest) next-offset next-loop-seen? next-repeat-stack)))))

(define (%pmd-ir-u8vector-set! context obj track-offset loop-seen? repeat-stack)
  (let ([work (slot-ref context 'work)]
        [u8vec (slot-ref context 'buffer)]
        [overall-offset (slot-ref context 'base-offset)])
    (cond [(is-a? obj <sxmml-mml-rest>)
           (values (%pmd-rest-set! work u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-portamento>)
           (values (%pmd-portamento-set! u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-note>)
           (values (%pmd-note-set! work u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-voice>)
           (values ((slot-ref context 'voice-set!) u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-gate-time>)
           (values (%pmd-gate-time-set! u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-volume>)
           (values ((slot-ref context 'volume-set!) u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-tempo-absolute>)
           (values (%pmd-tempo-absolute-set! u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-tempo>)
           (values (%pmd-tempo-set! work u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-tie>)
           (values (%pmd-tie-set! u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-detune>)
           (values (%pmd-detune-set! u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-repeat-start>)
           (values (%pmd-repeat-start-set! u8vec track-offset obj) loop-seen? (cons (cons (+ track-offset 1) 0) repeat-stack))]
          [(is-a? obj <sxmml-mml-repeat-end>)
           (values (%pmd-repeat-end-set! u8vec track-offset obj (car repeat-stack) overall-offset) loop-seen? (cdr repeat-stack))]
          [(is-a? obj <sxmml-mml-repeat-break>)
           (values (%pmd-repeat-break-set! u8vec track-offset obj) loop-seen? (cons (cons (caar repeat-stack) (+ track-offset 1)) (cdr repeat-stack)))]
          [(is-a? obj <sxmml-mml-loop>)
           (when loop-seen?
             (error <sxmml-mml-syntax-error> "loop command can be used only once in a track"))
           (values (%pmd-loop-set! u8vec track-offset obj) #t repeat-stack)]
          [(is-a? obj <sxmml-mml-transpose>)
           (values (%pmd-transpose-set! u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-hardware-lfo>)
           (values (%pmd-hardware-osc-set! work u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-pmd-hardware-lfo>)
           (values (%pmd-hardware-lfo-set! u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-pmd-hardware-lfo-delay>)
           (values (%pmd-hardware-lfo-delay-set! work u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-pmd-slot-mask>)
           (values (%pmd-slot-mask-set! work u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-lfo-switch>)
           (values (%pmd-lfo-switch-set! work u8vec track-offset obj) loop-seen? repeat-stack)]
          [(or (is-a? obj <sxmml-mml-lfo>) (is-a? obj <sxmml-pmd-lfo-evolution>))
           (values (%pmd-lfo-set! work u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-envelope>)
           (values (%pmd-envelope-set! work u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-pan>)
           (values (%pmd-pan-set! u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-transpose-change>)
           (values (%pmd-transpose-change-set! u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-volume-change>)
           (values ((slot-ref context 'volume-change-set!) u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-noise-frequency>)
           (values (%pmd-noise-freq-set! u8vec track-offset obj) loop-seen? repeat-stack)]
          [(is-a? obj <sxmml-mml-output-switch>)
           (values (%pmd-output-switch-set! u8vec track-offset obj) loop-seen? repeat-stack)]
          [else
           (values track-offset loop-seen? repeat-stack)])))

(define (%pmd-rhythm-deploy-track-u8vector-set! work has-loop? lis)
  (define (overall-offset) (slot-ref work 'offset))
  (define u8vec (vector-ref (slot-ref work 'track) 10))
  (cond [(null? lis)
         (u8vector-set! u8vec 0 #x80)
         (vector-set! (slot-ref work 'track-length) 10 1)
         (slot-set! work 'offset (+ (overall-offset) 1))]
        [has-loop?
         (u8vector-set! u8vec 0 #x00)
         (u8vector-set! u8vec 1 #xf6)
         (u8vector-set! u8vec 2 #x01)
         (u8vector-set! u8vec 3 #x80)
         (vector-set! (slot-ref work 'track-length) 10 4)
         (slot-set! work 'offset (+ (overall-offset) 4))]
        [else
         (u8vector-set! u8vec 0 #x00)
         (u8vector-set! u8vec 1 #x80)
         (vector-set! (slot-ref work 'track-length) 10 2)
         (slot-set! work 'offset (+ (overall-offset) 2))]))

(define (%pmd-rhythm-definition-track-u8vector-set! work has-loop? lis)
  (define (overall-offset) (slot-ref work 'offset))
  (define rhythm-index (- (vector-length (slot-ref work 'track)) 2))
  (define u8vec (vector-ref (slot-ref work 'track) rhythm-index))
  (define (set-ir! obj offset repeat-stack)
    (cond [(is-a? obj <sxmml-mml-rest>)
           (values (%pmd-rest-set! work u8vec offset obj) repeat-stack)]
          [(or (is-a? obj <sxmml-rhythm-emit>) (is-a? obj <sxmml-rhythm-dump>))
           (values (%pmd-rhythm-emit-set! work u8vec offset obj) repeat-stack)]
          [(is-a? obj <sxmml-mml-repeat-start>)
           (values (%pmd-repeat-start-set! u8vec offset obj)
                   (cons (cons (+ offset 1) 0) repeat-stack))]
          [(is-a? obj <sxmml-mml-repeat-end>)
           (values (%pmd-repeat-end-set! u8vec offset obj (car repeat-stack) (overall-offset))
                   (cdr repeat-stack))]
          [(is-a? obj <sxmml-mml-repeat-break>)
           (values (%pmd-repeat-break-set! u8vec offset obj)
                   (cons (cons (caar repeat-stack) (+ offset 1)) (cdr repeat-stack)))]
          [(is-a? obj <sxmml-rhythm-volume>)
           (values (%pmd-rhythm-volume-set! u8vec offset obj) repeat-stack)]
          [(is-a? obj <sxmml-rhythm-volume-change>)
           (values (%pmd-rhythm-volume-change-set! u8vec offset obj) repeat-stack)]
          [(is-a? obj <sxmml-rhythm-pan>)
           (values (%pmd-rhythm-pan-set! u8vec offset obj) repeat-stack)]
          [else (values offset repeat-stack)]))
  (define (finish! offset)
    ;; パターンの終わりの ff の次（パターンがなければ先頭）から、PMD4 の末尾の 12 バイトを書く
    (let ([metasize (if (eq? (slot-ref work 'mode) 'fc88) 0 12)]
          [end (if (null? lis)
                 0
                 (begin (u8vector-set! u8vec offset #xff)
                        (+ offset 1)))])
      (vector-set! (slot-ref work 'track-length) rhythm-index (+ end metasize))
      (slot-set! work 'offset (+ (overall-offset) end metasize))
      (receive (lb hb) (%short->le-bytes (slot-ref work 'offset))
        (u8vector-set! (slot-ref work 'head) 24 lb)
        (u8vector-set! (slot-ref work 'head) 25 hb))
      (unless (eq? (slot-ref work 'mode) 'fc88)
        ;; 合計 tick は 2 バイトで書く。loop tick は合計 tick を超えない
        (let1 ticks (slot-ref work 'max-total-ticks)
          (when (> ticks 65535)
            (errorf <sxmml-error> "total ticks exceed the limit: ~a (max 65535)" ticks)))
        (receive (lb hb) (%short->le-bytes (slot-ref work 'max-total-ticks))
          (u8vector-set! u8vec end lb)
          (u8vector-set! u8vec (+ end 1) hb))
        (receive (lb hb) (%short->le-bytes (slot-ref work 'max-loop-ticks))
          (u8vector-set! u8vec (+ end 4) lb)
          (u8vector-set! u8vec (+ end 5) hb))
        (u8vector-set! u8vec (- (+ end metasize) 2) #x48)
        (u8vector-set! u8vec (- (+ end metasize) 1) #xfe)))
    work)
  ;; 先頭はパターンの位置の表で、L がなければ 1 つ、あれば 2 つ。リズムがなければ
  ;; パターンを作らず、位置の表も中身も書かない
  (define table-size (cond [(null? lis) 0] [has-loop? 4] [else 2]))
  (unless (null? lis)
    (receive (lb hb) (%short->le-bytes (+ (slot-ref work 'offset) table-size))
      (u8vector-set! u8vec 0 lb)
      (u8vector-set! u8vec 1 hb)))
  (let loop ([rest lis]
             [track-offset table-size]
             [loop-seen? #f]
             [repeat-stack ()])
    (%size-check (+ (overall-offset) track-offset))
    (cond [(null? rest) (finish! track-offset)]
          [(is-a? (car rest) <sxmml-mml-loop>)
           (when loop-seen?
             (error <sxmml-mml-syntax-error> "loop command can be used only once in a track"))
           (u8vector-set! u8vec track-offset #xff)
           (receive (lb hb) (%short->le-bytes (+ (overall-offset) track-offset 1))
             (u8vector-set! u8vec 2 lb)
             (u8vector-set! u8vec 3 hb))
           (loop (cdr rest) (+ track-offset 1) #t repeat-stack)]
          [else
           (receive (next-offset next-stack) (set-ir! (car rest) track-offset repeat-stack)
             (loop (cdr rest) next-offset loop-seen? next-stack))])))

(define (%pmd-meta-track-u8vector-set! work)
  (define voice-index (- (vector-length (slot-ref work 'track)) 1))
  (define rhythm-index (- voice-index 1))
  (define t12u8vec (vector-ref (slot-ref work 'track) rhythm-index))
  (define t13u8vec (vector-ref (slot-ref work 'track) voice-index))
  (define track-start-pos (slot-ref work 'offset))
  (define (write-voices!)
    (define (write-voice! number voice)
      (let1 offset (* number 26)
        (%size-check (+ track-start-pos offset 26))
        (u8vector-set! t13u8vec offset number)
        (u8vector-copy! t13u8vec (+ offset 1)
                        (list->u8vector
                         (%opn-voice-form->register-data (slot-ref voice 'value)
                                                         (slot-ref voice 'id))))))
    (let1 track-offset
        (parameterize ([%pmd-section "voice table"])
          (* 26 (sxmml-pmd-for-each-fm-voice write-voice! (slot-ref work 'fm-voices))))
      (if (eq? (slot-ref work 'mode) 'fc88)
        (begin (vector-set! (slot-ref work 'track-length) voice-index track-offset)
               (slot-set! work 'offset (+ track-start-pos track-offset))
               track-offset)
        (begin (u8vector-set! t13u8vec track-offset #x00)
               (u8vector-set! t13u8vec (+ track-offset 1) #xff)
               (vector-set! (slot-ref work 'track-length) voice-index (+ track-offset 2))
               (slot-set! work 'offset (+ track-start-pos track-offset 2))
               (+ track-offset 2)))))
  (define (write-strings! offset)
    (let loop ([rest '(ppzfile ppsfile pcmfile title composer arranger memo)]
               [meta-offset offset]
               [offset-stack ()])
      (cond [(null? rest) (values meta-offset (reverse! offset-stack))]
            [(eq? (car rest) 'memo)
             ;; memoは文字列のリストとして受け取り、要素の数だけ書く。空なら書かない
             (let recur ([stack (sxmml-pmd-metadata-value (slot-ref (slot-ref work 'environment) 'metadata) 'memo)]
                         [moffset meta-offset]
                         [ostack offset-stack])
               (if (null? stack)
                 (loop (cdr rest) moffset ostack)
                 (let1 doffset (%shift-jis-u8vector-copy! t13u8vec (car stack) moffset track-start-pos)
                   (recur (cdr stack) doffset (cons moffset ostack)))))]
            [else
             (if-let1 data (sxmml-pmd-metadata-value (slot-ref (slot-ref work 'environment) 'metadata) (car rest))
               (let1 doffset (%shift-jis-u8vector-copy! t13u8vec data meta-offset track-start-pos)
                 (loop (cdr rest) doffset (cons meta-offset offset-stack)))
               (begin (u8vector-set! t13u8vec meta-offset #x00)
                      (loop (cdr rest) (+ meta-offset 1) (cons meta-offset offset-stack))))])))
  (define (finish! offset positions)
    (receive (lb hb) (%short->le-bytes (+ track-start-pos offset))
      (u8vector-set! t12u8vec (- (vector-ref (slot-ref work 'track-length) rhythm-index) 4) lb)
      (u8vector-set! t12u8vec (- (vector-ref (slot-ref work 'track-length) rhythm-index) 3) hb))
    (let loop ([rest positions] [toffset offset])
      (if (null? rest)
        (begin (u8vector-set! t13u8vec toffset #x00)
               (u8vector-set! t13u8vec (+ toffset 1) #x00)
               (vector-set! (slot-ref work 'track-length) voice-index (+ toffset 2))
               (slot-set! work 'offset (+ track-start-pos toffset 2))
               (+ toffset 2))
        (receive (lb hb) (%short->le-bytes (+ track-start-pos (car rest)))
          (%size-check (+ track-start-pos toffset 2))
          (u8vector-set! t13u8vec toffset lb)
          (u8vector-set! t13u8vec (+ toffset 1) hb)
          (loop (cdr rest) (+ toffset 2))))))
  (let1 offset (write-voices!)
    (unless (eq? (slot-ref work 'mode) 'fc88)
      (parameterize ([%pmd-section "metadata"])
        (receive (next-offset positions) (write-strings! offset)
          (finish! next-offset positions))))))

(define (%pmd-binary-output work)
  (sxmml-pmd-check-obsolete-metadata (slot-ref (slot-ref work 'environment) 'metadata))
  (let1 output-file (slot-ref (slot-ref work 'environment) 'output)
    (call-with-temporary-file
        (^[p n]
          (display #\null p)
          (write-uvector (slot-ref work 'head) p 0
                         (slot-ref work 'head-length))
          (vector-for-each (^[uvec len]
                             (write-uvector uvec p 0 len))
                           (slot-ref work 'track)
                           (slot-ref work 'track-length))
          (close-port p)
          (sys-rename n output-file))
      :directory (sys-dirname output-file))
    output-file))


;;;
;;; 命令出力
;;;

;;; PMD 命令

(define (%pmd-rest-set! work u8vec offset obj)
  (let recur ([ticks (slot-ref obj 'ticks)]
              [cur offset])
    (%size-check (+ (slot-ref work 'offset) cur 2))
    (u8vector-set! u8vec cur #x0f)
    (if (> ticks 255)
      (begin (u8vector-set! u8vec (+ cur 1) #xff)
             (recur (- ticks 255) (+ cur 2)))
      (begin (u8vector-set! u8vec (+ cur 1) ticks)
             (+ cur 2)))))

(define (%pmd-note-set! work u8vec offset obj)
  (let recur ([note (%note-number->pmd-note (slot-ref obj 'value))]
              [ticks (slot-ref obj 'ticks)]
              [cur offset])
    (%size-check (+ (slot-ref work 'offset) cur (if (> ticks 255) 3 2)))
    (u8vector-set! u8vec cur note)
    (if (> ticks 255)
      (begin (u8vector-set! u8vec (+ cur 1) #xff)
             (u8vector-set! u8vec (+ cur 2) #xfb)
             (recur note (- ticks 255) (+ cur 3)))
      (begin (u8vector-set! u8vec (+ cur 1) ticks)
             (+ cur 2)))))

(define (%pmd-fm-voice-set! work u8vec offset obj)
  (let1 number (sxmml-pmd-fm-voice-number! (slot-ref work 'fm-voices) (slot-ref obj 'value))
    (%pmd-1byte-set! u8vec offset #xff number 255 0 "FM voice number")))

(define (%pmd-gate-time-set! u8vec offset obj)
  (%pmd-1byte-set! u8vec offset #xfe (slot-ref obj 'value) 255 0 "gate time"))

(define (%pmd-fm-volume-set! u8vec offset obj)
  (%pmd-1byte-set! u8vec offset #xfd (slot-ref obj 'value) 127 0 "FM volume"))

(define (%pmd-ssg-volume-set! u8vec offset obj)
  (%pmd-1byte-set! u8vec offset #xfd (slot-ref obj 'value) 15 0 "SSG volume"))

(define (%pmd-pcm-volume-set! u8vec offset obj)
  (%pmd-1byte-set! u8vec offset #xfd (slot-ref obj 'value) 255 0 "PCM volume"))

(define (%pmd-tempo-absolute-set! u8vec offset obj)
  (%pmd-1byte-set! u8vec offset #xfc (slot-ref obj 'value) 250 0 "Timer-B"))

(define (%pmd-tempo-set! work u8vec offset obj)
  (let* ([bpm (slot-ref obj 'value)]
         [timerb (sxmml-bpm->timer-b bpm (slot-ref (slot-ref work 'environment) 'resolution))])
    (when (> timerb 250)
      (errorf <sxmml-value-error>
              "invalid calculated Timer-B: ~s (from BPM ~s; expected an integer from 0 to 250)"
              timerb bpm))
    (%pmd-1byte-set! u8vec offset #xfc timerb 250 0 "Timer-B")))

(define (%pmd-tie-set! u8vec offset obj)
  (%pmd-single-set! u8vec offset #xfb))

(define (%pmd-detune-set! u8vec offset obj)
  (%pmd-2bytes-set! u8vec offset #xfa (slot-ref obj 'value) 32767 -32768 "detune"))

(define (%pmd-repeat-start-set! u8vec offset obj)
  (%pmd-2bytes-set! u8vec offset #xf9 0 0 0 "repeat offset"))

(define (%pmd-repeat-end-set! u8vec offset obj addr overall)
  (receive (lb hb) (%short->le-bytes (+ overall offset 1))
    (u8vector-set! u8vec (car addr) lb)
    (u8vector-set! u8vec (+ (car addr) 1) hb)
    (unless (zero? (cdr addr))
      (u8vector-set! u8vec (cdr addr) lb)
      (u8vector-set! u8vec (+ (cdr addr) 1) hb)))
  (let1 repcnt (slot-ref obj 'value)
    (when (> repcnt 255)
      (errorf <sxmml-value-error> "invalid repeat count: ~s (expected at most 255)" repcnt))
    (u8vector-set! u8vec offset #xf8)
    (u8vector-set! u8vec (+ offset 1) repcnt)
    ;; 回数はコンパイル時に正の正確な整数を保証する。3 バイト目は脱出があれば回数 - 1。
    (u8vector-set! u8vec (+ offset 2) (if (zero? (cdr addr))
                                        repcnt
                                        (- repcnt 1)))
    (receive (lb hb) (%short->le-bytes (+ overall (car addr)))
      (u8vector-set! u8vec (+ offset 3) lb)
      (u8vector-set! u8vec (+ offset 4) hb)
      (+ offset 5))))

(define (%pmd-repeat-break-set! u8vec offset obj)
  (%pmd-2bytes-set! u8vec offset #xf7 0 0 0 "repeat break offset"))

(define (%pmd-loop-set! u8vec offset obj)
  (%pmd-single-set! u8vec offset #xf6))

(define (%pmd-transpose-set! u8vec offset obj)
  (%pmd-1byte-set! u8vec offset #xf5 (slot-ref obj 'value) 127 -128 "transpose"))

(define (%pmd-lfo-set! work u8vec offset obj)
  (let1 lfo (hash-table-get (slot-ref (slot-ref work 'environment) 'lfo) (slot-ref obj 'value) #f)
    (unless lfo
      (errorf <sxmml-reference-error> "undefined LFO: ~a" (slot-ref obj 'value)))
    (let ([channel (slot-ref obj 'channel)])
      (when (or (not (memq channel '(#f A B)))
                (and (eq? (slot-ref work 'mode) 'fc88) (eq? channel 'B)))
        (errorf <sxmml-value-error> "invalid LFO channel: ~a" channel))
      (let1 value (sxmml-pmd-lfo-values lfo)
        (if (eq? (slot-ref lfo 'type) 'evolution)
          (let ([b? (eq? channel 'B)]
                [three? (= (length value) 3)])
            (when three?
              (when (eq? (slot-ref work 'mode) 'fc88)
                (errorf <sxmml-value-error>
                        "unsupported evolution LFO values in PMD3: ~a has ~a values (expected 1 or 2)"
                        (slot-ref lfo 'id) (length value)))
              (when (zero? (car value))
                (errorf <sxmml-value-error>
                        "invalid LFO ~a: 3 values are not allowed when value 1 is 0"
                        (slot-ref lfo 'id))))
            (u8vector-set! u8vec offset (if b? #xbd #xd6))
            (u8vector-set! u8vec (+ offset 1) (car value))
            (u8vector-set! u8vec (+ offset 2) (logand (cadr value) #xff))
            (if three?
              (begin
                (u8vector-set! u8vec (+ offset 3) #xb7)
                (u8vector-set! u8vec (+ offset 4) (if b? (logior (caddr value) #x80) (caddr value)))
                (+ offset 5))
              (+ offset 3)))
          (begin
            (u8vector-set! u8vec offset (if (or (eq? channel #f) (eq? channel 'A)) #xf2 #xbf))
            (u8vector-set! u8vec (+ offset 1) (car value))
            (u8vector-set! u8vec (+ offset 2) (cadr value))
            (u8vector-set! u8vec (+ offset 3) (logand (caddr value) #xff))
            (u8vector-set! u8vec (+ offset 4) (cadddr value))
            (+ offset 5)))))))

(define (%pmd-lfo-switch-set! work u8vec offset obj)
  (let ([channel (slot-ref obj 'channel)]
        [switch (slot-ref obj 'value)])
    (when (or (and (not (eq? channel 'A)) (not (eq? channel 'B)) (not (eq? channel #f)))
              (and (eq? (slot-ref work 'mode) 'fc88) (eq? channel 'B)))
        (errorf <sxmml-value-error> "invalid LFO channel: ~a" channel))
    (u8vector-set! u8vec offset (if (or (eq? channel #f) (eq? channel 'A)) #xf1 #xbe))
    (u8vector-set! u8vec (+ offset 1) (if switch 1 0))
    (+ offset 2)))

(define (%pmd-hardware-osc-set! work u8vec offset obj)
  (let1 lfo (hash-table-get (slot-ref (slot-ref work 'environment) 'lfo) (slot-ref obj 'value) #f)
    (unless lfo
      (errorf <sxmml-reference-error> "undefined LFO: ~a" (slot-ref obj 'value)))
    (match-let1 (enable speed) (sxmml-pmd-hardware-osc-values lfo)
      (u8vector-set! u8vec offset #xe0)
      (u8vector-set! u8vec (+ offset 1) (if (= enable 1) (logior #x08 speed) 0))
      (+ offset 2))))

(define (%pmd-hardware-lfo-set! u8vec offset obj)
  (match (slot-ref obj 'value)
    [(pms . ams)
     (unless (and (exact-integer? pms) (<= 0 pms 7))
       (errorf <sxmml-value-error> "invalid hardware LFO PMS: ~s (expected an integer from 0 to 7)" pms))
     (unless (and (exact-integer? ams) (<= 0 ams 3))
       (errorf <sxmml-value-error> "invalid hardware LFO AMS: ~s (expected an integer from 0 to 3)" ams))
     (u8vector-set! u8vec offset #xe1)
     (u8vector-set! u8vec (+ offset 1) (logior (ash ams 4) pms))
     (+ offset 2)]
    [other (errorf <sxmml-value-error> "invalid hardware LFO value: ~s" other)]))

(define (%pmd-hardware-lfo-delay-set! work u8vec offset obj)
  (when (eq? (slot-ref work 'mode) 'fc88)
    (errorf <sxmml-value-error>
            "unsupported hardware LFO values in PMD3: ~a has 3 values (expected 2)"
            (or (slot-ref obj 'id) 'hardware)))
  (let1 delay (slot-ref obj 'value)
    (unless (and (exact-integer? delay) (<= 0 delay 255))
      (errorf <sxmml-value-error> "invalid hardware LFO delay: ~s (expected an integer from 0 to 255)" delay))
    (u8vector-set! u8vec offset #xe4)
    (u8vector-set! u8vec (+ offset 1) delay)
    (+ offset 2)))

(define (%pmd-slot-mask-set! work u8vec offset obj)
  (when (eq? (slot-ref work 'mode) 'fc88)
    (error <sxmml-value-error> "slot mask is unsupported in PMD3"))
  (let1 mask (slot-ref obj 'value)
    (unless (and (exact-integer? mask) (<= 0 mask 15))
      (errorf <sxmml-value-error> "invalid slot mask: ~s (expected an integer from 0 to 15)" mask))
    (u8vector-set! u8vec offset #xcf)
    (u8vector-set! u8vec (+ offset 1) (ash mask 4))
    (+ offset 2)))

(define (%pmd-envelope-set! work u8vec offset obj)
  (let1 envelope (hash-table-get (slot-ref (slot-ref work 'environment) 'envelope) (slot-ref obj 'value) #f)
    (unless envelope
      (errorf <sxmml-reference-error> "undefined envelope: ~a" (slot-ref obj 'value)))
    (let1 value (sxmml-pmd-envelope-values envelope)
      ;; PMD3 は 4 値の書式だけを書ける
      (when (and (eq? (slot-ref work 'mode) 'fc88) (> (length value) 4))
        (errorf <sxmml-value-error> "unsupported envelope values in PMD3: ~a has ~a values (expected 4)"
                (slot-ref envelope 'id) (length value)))
      (if (= (length value) 4)
        (begin (u8vector-set! u8vec offset #xf0)
               (u8vector-set! u8vec (+ offset 1) (car value))
               (u8vector-set! u8vec (+ offset 2) (logand (cadr value) #xff))
               (u8vector-set! u8vec (+ offset 3) (caddr value))
               (u8vector-set! u8vec (+ offset 4) (cadddr value))
               (+ offset 5))
        (begin (u8vector-set! u8vec offset #xcd)
               (u8vector-set! u8vec (+ offset 1) (car value))
               (u8vector-set! u8vec (+ offset 2) (cadr value))
               (u8vector-set! u8vec (+ offset 3) (caddr value))
               (u8vector-set! u8vec (+ offset 4) (logior (cadddr value) (ash (cadddr (cdr value)) 4)))
               (u8vector-set! u8vec (+ offset 5) (if (= (length value) 6) (cadddr (cddr value)) 0))
               (+ offset 6))))))

(define (%pmd-pan-set! u8vec offset obj)
  (%pmd-1byte-set! u8vec offset #xec (slot-ref obj 'value) 3 0 "pan"))

(define (%pmd-transpose-change-set! u8vec offset obj)
  (%pmd-1byte-set! u8vec offset #xe7 (slot-ref obj 'value) 127 -128 "relative transpose"))

(define (%pmd-volume-change-value obj max kind)
  (let1 value (slot-ref obj 'value)
    (unless (and (exact-integer? value) (<= (- max) value max))
      (errorf <sxmml-value-error>
              "invalid ~a relative volume: ~s (expected an integer from ~a to ~a)"
              kind value (- max) max))
    value))

(define (%pmd-fm-volume-change-set! u8vec offset obj)
  (let1 value (%pmd-volume-change-value obj 127 "FM")
    (cond [(= value 4)
           (%pmd-single-set! u8vec offset #xf4)]
          [(= value -4)
           (%pmd-single-set! u8vec offset #xf3)]
          [(>= value 0)
           (u8vector-set! u8vec offset #xe3)
           (u8vector-set! u8vec (+ offset 1) value)
           (+ offset 2)]
          [else
           (u8vector-set! u8vec offset #xe2)
           (u8vector-set! u8vec (+ offset 1) (- value))
           (+ offset 2)])))

(define (%pmd-ssg-volume-change-set! u8vec offset obj)
  (let1 value (%pmd-volume-change-value obj 15 "SSG")
    (cond [(= value 1)
           (%pmd-single-set! u8vec offset #xf4)]
          [(= value -1)
           (%pmd-single-set! u8vec offset #xf3)]
          [(>= value 0)
           (u8vector-set! u8vec offset #xe3)
           (u8vector-set! u8vec (+ offset 1) value)
           (+ offset 2)]
          [else
           (u8vector-set! u8vec offset #xe2)
           (u8vector-set! u8vec (+ offset 1) (- value))
           (+ offset 2)])))

(define (%pmd-pcm-volume-change-set! u8vec offset obj)
  (let1 value (%pmd-volume-change-value obj 255 "PCM")
    (cond [(= value 16)
           (%pmd-single-set! u8vec offset #xf4)]
          [(= value -16)
           (%pmd-single-set! u8vec offset #xf3)]
          [(>= value 0)
           (u8vector-set! u8vec offset #xe3)
           (u8vector-set! u8vec (+ offset 1) value)
           (+ offset 2)]
          [else
           (u8vector-set! u8vec offset #xe2)
           (u8vector-set! u8vec (+ offset 1) (- value))
           (+ offset 2)])))

;; ポルタメントの音長は 1 バイトなので、音符のように分割できない。255 tick までとする
(define (%pmd-portamento-set! u8vec offset obj)
  (let ([start (%note-number->pmd-note (car (slot-ref obj 'value)) "portamento start note")]
        [end (%note-number->pmd-note (cdr (slot-ref obj 'value)) "portamento end note")]
        [ticks (slot-ref obj 'ticks)])
    (unless (<= 1 ticks 255)
      (errorf <sxmml-value-error> "invalid portamento ticks: ~s (expected an integer from 1 to 255)" ticks))
    (u8vector-set! u8vec offset #xda)
    (u8vector-set! u8vec (+ offset 1) start)
    (u8vector-set! u8vec (+ offset 2) end)
    (u8vector-set! u8vec (+ offset 3) ticks)
    (+ offset 4)))

(define (%pmd-ssg-voice-set! u8vec offset obj)
  (define (data-set! p1 p2 p3 p4)
    (u8vector-set! u8vec offset #xf0)
    (u8vector-set! u8vec (+ offset 1) p1)
    (u8vector-set! u8vec (+ offset 2) (logand p2 #xff))
    (u8vector-set! u8vec (+ offset 3) p3)
    (u8vector-set! u8vec (+ offset 4) p4)
    (+ offset 5))
  (let1 value (slot-ref obj 'value)
    (case value
      [(|0|) (data-set! 0 0 0 0)]
      [(|1|) (data-set! 2 -1 0 1)]
      [(|2|) (data-set! 2 -2 0 1)]
      [(|3|) (data-set! 2 -2 0 8)]
      [(|4|) (data-set! 2 -1 24 1)]
      [(|5|) (data-set! 2 -2 24 1)]
      [(|6|) (data-set! 2 -2 4 1)]
      [(|7|) (data-set! 2 1 0 1)]
      [(|8|) (data-set! 1 2 0 1)]
      [(|9|) (data-set! 1 2 24 1)]
      [else
       (errorf <sxmml-value-error> "invalid SSG voice number: ~s (expected an integer from 0 to 9)" value)])))

(define (%pmd-pcm-voice-set! env u8vec offset obj source)
  (%pmd-1byte-set! u8vec offset #xff (sxmml-pmd-pcm-voice-number env (slot-ref obj 'value) source)
                   255 0 "PCM voice number"))

(define (%pmd-noise-freq-set! u8vec offset obj)
  (%pmd-1byte-set! u8vec offset #xee (slot-ref obj 'value) 31 0 "noise frequency"))

(define (%pmd-output-switch-set! u8vec offset obj)
  (let1 value (slot-ref obj 'value)
    (when (or (> value 3) (< value 1))
      (errorf <sxmml-value-error> "invalid output switch: ~s (expected an integer from 1 to 3)" value))
    (u8vector-set! u8vec offset #xed)
    (u8vector-set! u8vec (+ offset 1) (case value ([1] #x07) ([2] #x38) ([3] #x3f)))
    (+ offset 2)))

;;; リズム命令

(define (%pmd-rhythm-emit-set! work u8vec offset obj)
  (let* ([on? (and (is-a? obj <sxmml-rhythm-emit>) (slot-ref obj 'value))]
         [sw (if on? 0 128)]
         [b (if (slot-ref obj 'bass) 1 0)]
         [s (if (slot-ref obj 'snare) 2 0)]
         [t (if (slot-ref obj 'tom) 16 0)]
         [c (if (slot-ref obj 'cymbal) 4 0)]
         [h (if (slot-ref obj 'hihat) 8 0)]
         [i (if (slot-ref obj 'rimshot) 32 0)]
         [cur (%pmd-1byte-set! u8vec offset #xeb (+ sw b s t c h i) 255 1 "rhythm instrument selection")])
    (if on?
      (%pmd-rest-set! work u8vec cur (make <sxmml-mml-rest> :value #f :ticks (slot-ref obj 'ticks)))
      cur)))

(define %pmd-rhythm-instruments
  '((bass . 1) (snare . 2) (tom . 5) (cymbal . 3) (hihat . 4) (rimshot . 6)))

(define (%pmd-rhythm-volume-set! u8vec offset obj)
  (define (data-set! offset cmd value)
    (u8vector-set! u8vec offset cmd)
    (u8vector-set! u8vec (+ offset 1) value)
    (+ offset 2))
  (let1 value (slot-ref obj 'value)
    (when (and value (or (> value 63) (< value 0)))
      (errorf <sxmml-value-error> "invalid rhythm volume: ~s (expected an integer from 0 to 63)" value))
    (fold (^[instrument offset]
            (if-let1 value (slot-ref obj (car instrument))
              (begin
                (unless (<= 0 value 31)
                  (errorf <sxmml-value-error> "invalid rhythm instrument volume: ~s (expected an integer from 0 to 31)" value))
                (data-set! offset #xea (logior (ash (cdr instrument) 5) value)))
              offset))
          (if value (data-set! offset #xe8 value) offset) %pmd-rhythm-instruments)))

(define (%pmd-rhythm-volume-change-set! u8vec offset obj)
  (fold (^[instrument offset]
          (if-let1 value (slot-ref obj (car instrument))
            (begin
              (when (or (> value 31) (< value -31))
                (errorf <sxmml-value-error> "invalid relative rhythm volume: ~s (expected an integer from -31 to 31)" value))
              (u8vector-set! u8vec offset #xe5)
              (u8vector-set! u8vec (+ offset 1) (cdr instrument))
              (u8vector-set! u8vec (+ offset 2) (logand value #xff))
              (+ offset 3))
            offset))
        offset %pmd-rhythm-instruments))

(define (%pmd-rhythm-pan-set! u8vec offset obj)
  (fold (^[instrument offset]
          (if-let1 value (slot-ref obj (car instrument))
            (begin
              (unless (<= 1 value 3)
                (errorf <sxmml-value-error> "invalid rhythm pan: ~s (expected an integer from 1 to 3)" value))
              (u8vector-set! u8vec offset #xe9)
              (u8vector-set! u8vec (+ offset 1) (logior (ash (cdr instrument) 5) value))
              (+ offset 2))
            offset))
        offset %pmd-rhythm-instruments))


;;; 補助手続き

;; 生成物は 65535 バイトまでとする。先頭の 0x00 を除いたデータの長さ length は 65534 までとなる
(define (%size-check length)
  (when (> length 65534)
    (errorf <sxmml-error> "PMD data exceeds the size limit (65535 bytes)~a"
            (if-let1 section (%pmd-section) #" in ~section" ""))))

(define-inline (%pmd-single-set! u8vec offset cmd)
  (u8vector-set! u8vec offset cmd)
  (+ offset 1))

(define-inline (%pmd-1byte-set! u8vec offset cmd value max min kind)
  (when (or (> value max) (< value min))
    (errorf <sxmml-value-error> "invalid ~a: ~s (expected an integer from ~a to ~a)" kind value min max))
  (u8vector-set! u8vec offset cmd)
  (u8vector-set! u8vec (+ offset 1) (logand value #xff))
  (+ offset 2))

(define-inline (%pmd-2bytes-set! u8vec offset cmd value max min kind)
  (when (or (> value max) (< value min))
    (errorf <sxmml-value-error> "invalid ~a: ~s (expected an integer from ~a to ~a)" kind value min max))
  (receive (lb hb) (%short->le-bytes value)
    (u8vector-set! u8vec offset cmd)
    (u8vector-set! u8vec (+ offset 1) lb)
    (u8vector-set! u8vec (+ offset 2) hb)
    (+ offset 3)))

(define-inline (%short->le-bytes shortint)
  (values (logand #b11111111 shortint) (ash (logand #b1111111100000000 shortint) -8)))

;; 音高は 12 * オクターブ + 音名 (0～11) なので、負の音高も floor/ でオクターブと音名に分ける。
;; PMD の音高の 1 バイトは、上位 4 ビットがオクターブ - 1、下位 4 ビットが音名で、
;; o1c から o8b までを表す
(define-inline (%note-number->pmd-note note :optional (kind "note"))
  (unless (<= 12 note 107)
    (errorf <sxmml-value-error> "invalid ~a: ~a (expected o1c - o8b)" kind (%note-number->name note)))
  (receive (octave notenum) (floor/ note 12)
    (+ (ash (- octave 1) 4) notenum)))

;; エラーの表示用に、音高を sxmml.backend.pmd-source と同じ MML の表記にする
(define (%note-number->name note)
  (receive (octave notenum) (floor/ note 12)
    (format "o~a~a" octave (case notenum
                             [(0) "c"]
                             [(1) "c+"]
                             [(2) "d"]
                             [(3) "e-"]
                             [(4) "e"]
                             [(5) "f"]
                             [(6) "f+"]
                             [(7) "g"]
                             [(8) "a-"]
                             [(9) "a"]
                             [(10) "b-"]
                             [(11) "b"]))))

(define (%opn-voice-form->register-data form id)
  (define (check value name high :optional (openum #f))
    (unless (and (exact-integer? value) (<= 0 value high))
      (errorf <sxmml-value-error>
              "invalid voice @~a~a ~a: ~s (expected an integer from 0 to ~a)"
              id (if openum (format #f " operator(~a)" openum) "") name value high))
    value)
  (define (operator->register opform openum)
    (match opform
      [(ar dr sr rr sl tl ks ml dt dt2 seg am)
       (list (logior (ash (check dt 'DT 7 openum) 4) (check ml 'ML 15 openum))
             (check tl 'TL 127 openum)
             (logior (ash (check ks 'KS 3 openum) 6) (check ar 'AR 31 openum))
             (logior (ash (check am 'AM 1 openum) 7) (check dr 'DR 31 openum))
             (check sr 'SR 31 openum)
             (logior (ash (check sl 'SL 15 openum) 4) (check rr 'RR 15 openum)))]))
  (match form
    [((al fb) op1 op2 op3 op4)
     (sxmml-opmn-operator-zip (operator->register op1 1)
                              (operator->register op2 2)
                              (operator->register op3 3)
                              (operator->register op4 4)
                              (logior (ash (check fb 'FB 7) 3) (check al 'AL 7)))]))

(define (%shift-jis-u8vector-copy! u8vector str start base)
  (let* ([u8str (ces-convert-to <u8vector> str "*jp" "cp932")]
         [u8len (u8vector-length u8str)])
    (%size-check (+ base start u8len 1))
    (u8vector-copy! u8vector start u8str)
    (+ start u8len 1)))

(define (%ticks-update! work track)
  (when (> (slot-ref track 'total-ticks)
           (slot-ref work 'max-total-ticks))
    (slot-set! work 'max-total-ticks
               (slot-ref track 'total-ticks)))
  ;; L のないトラックの loop-ticks は合計 tick と同じ値なので、loop tick の最大には数えない
  (when (and (slot-ref track 'loop-exists)
             (> (slot-ref track 'loop-ticks)
                (slot-ref work 'max-loop-ticks)))
    (slot-set! work 'max-loop-ticks
               (slot-ref track 'loop-ticks))))

(sxmml-mode-register!
 (make <sxmml-mode> :name 'pmd-binary :aliases '(pmd4-binary)
       :setup sxmml-pmd-setup! :backend sxmml-pmd-binary-output
       :output-extension "m"))
(sxmml-mode-register!
 (make <sxmml-mode> :name 'pmd3-binary
       :setup sxmml-pmd-setup! :backend sxmml-pmd3-binary-output
       :output-extension "m"))
