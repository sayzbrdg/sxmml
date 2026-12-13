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

(define-module sxmml.backend.mucom88-source
  (use file.util)
  (use gauche.charconv)
  (use srfi.1)
  (use util.match)
  (use sxmml.classes)
  (use sxmml.environment)
  (use sxmml.voice)
  (use sxmml.backend.mucom88)
  (export sxmml-mucom88-source-output))
(select-module sxmml.backend.mucom88-source)

;; Open MUCOM88 の linebuf は 512 バイト固定のため、十分な余裕を持って折り返す。
(define %max-line-bytes 160)

(define (%integer label value low high)
  (unless (and (exact-integer? value) (<= low value high))
    (errorf <sxmml-value-error> "invalid ~a: ~s (expected an integer from ~a to ~a)" label value low high))
  value)

(define (%csv values)
  (string-join (map number->string values) ","))

(define (%lookup table id label)
  (or (and table (hash-table-get table id #f))
      (errorf <sxmml-reference-error> "undefined ~a: ~a" label id)))

(define (%with-track-context track thunk)
  (guard (e [(and (sxmml-error? e) (not (sxmml-track-context? e)))
             (raise (make-compound-condition
                     e (make-condition <sxmml-track-context> 'track-name (slot-ref track 'name))))])
    (thunk)))

(define (%note-number->octave+name n label)
  (%integer label n 12 107)
  (values (quotient n 12)
          (vector-ref '#("c" "c+" "d" "d+" "e" "f" "f+" "g" "g+" "a" "a+" "b") (modulo n 12))))

;; 1..255 ticks の範囲で最頻出の音長を選ぶ（同数時は最小tick）。
(define (%default-length-mode track)
  (let1 stats (slot-ref track 'ticks-statistics)
    (let ([best-ticks #f] [best-count 0])
      (hash-table-for-each
       stats
       (^[ticks count]
         (when (and (exact-integer? ticks) (<= 1 ticks 255) (positive? count))
           (when (or (> count best-count)
                     (and (= count best-count) (< ticks best-ticks)))
             (set! best-ticks ticks)
             (set! best-count count)))))
      best-ticks)))

;; MUCOM88 の FM 音色書式その1で出力する。
(define (%fm-voice-output number voice)
  (match (slot-ref voice 'value)
    [((al fb) op1 op2 op3 op4)
     (format #t "  @~d\r\n" number)
     (format #t "  ~d,~d\r\n" (%integer "FB" fb 0 7) (%integer "AL" al 0 7))
     (for-each
      (^[op]
        (match op
          [(ar dr sr rr sl tl ks ml dt . _)
           (let1 values (list ar dr sr rr sl tl ks ml dt)
             (for-each (^[v hi label] (%integer label v 0 hi))
                       values '(31 31 31 15 15 127 3 15 7)
                       '("AR" "DR" "SR" "RR" "SL" "TL" "KS" "ML" "DT"))
             (format #t "  ~a\r\n" (%csv values)))]
          [_ (errorf <sxmml-value-error> "invalid FM operator: ~s" op)]))
      (list op1 op2 op3 op4))]
    [other (errorf <sxmml-value-error> "invalid FM definition: ~s" other)]))

;; 1トラック分のトークンを 160 バイト目安で折り返しながら出力する。
(define (%make-line-writer part-name header)
  (let ([prefix (format #f "~a " part-name)]
        [col 0]
        [started? #f])
    (define (start-line!)
      (when started? (display "\r\n"))
      (display prefix)
      (set! col (string-size prefix))
      (set! started? #t))
    (define (put! token)
      (let1 len (string-size token)
        (when (and (> col (string-size prefix))
                   (> (+ col len) %max-line-bytes))
          (start-line!))
        (display token)
        (set! col (+ col len))))
    (start-line!)
    (display header)
    (set! col (+ col (string-size header)))
    (values put! (lambda () (display "\r\n")))))

(define (%rhythm-mask obj)
  (fold (^[entry acc]
          (if (slot-ref obj (car entry)) (+ acc (cdr entry)) acc))
        0
        '((bass . 1) (snare . 2) (cymbal . 4) (hihat . 8) (tom . 16) (rimshot . 32))))

(define (%rhythm-pan-tokens obj)
  (filter-map
   (^[entry]
     (and-let* ([pan (slot-ref obj (car entry))])
       (format #f "p~d" (+ (ash (%integer "rhythm pan" pan 0 3) 4) (cdr entry)))))
   '((bass . 0) (snare . 1) (cymbal . 2) (hihat . 3) (tom . 4) (rimshot . 5))))

(define (%track-output env part source track nodes voices clock)
  (let* ([mode (%default-length-mode track)]
         [header (if mode (format #f "C~d %~d " clock mode) (format #f "C~d " clock))]
         [octave #f]
         [rhythm-mask #f])
    (receive (put! finish!) (%make-line-writer part header)
      (define (reset-local-state!)
        (set! octave #f)
        (set! rhythm-mask #f))
      (define (octave-prefix target)
        (let1 text (cond [(not octave) (format #f "o~d" target)]
                         [(= target octave) ""]
                         [(= target (+ octave 1)) ">"]
                         [(= target (- octave 1)) "<"]
                         [else (format #f "o~d" target)])
          (set! octave target)
          text))
      (define (duration-suffix ticks)
        (if (and mode (= ticks mode)) "" (format #f "%~d" ticks)))
      (define (emit-rest ticks)
        (%integer "rest duration" ticks 1 16777215)
        (let loop ([rem ticks])
          (cond [(> rem 255) (put! "r%255") (loop (- rem 255))]
                [else (put! (string-append "r" (duration-suffix rem)))])))
      (define (emit-note obj)
        (receive (oct name) (%note-number->octave+name (slot-ref obj 'value) "note")
          (let ([ticks (%integer "note duration" (slot-ref obj 'ticks) 1 16777215)])
            (let loop ([rem ticks] [first? #t])
              (let1 pre (if first? (octave-prefix oct) "")
                (cond [(> rem 255)
                       (put! (format #f "~a~a%255&" pre name))
                       (loop (- rem 255) #f)]
                      [else
                       (put! (format #f "~a~a~a" pre name (duration-suffix rem)))]))))))
      (define (emit-portamento obj)
        (match (slot-ref obj 'value)
          [(a . b)
           (let1 ticks (%integer "portamento duration" (slot-ref obj 'ticks) 1 255)
             (receive (oct1 name1) (%note-number->octave+name a "portamento start note")
               (receive (oct2 name2) (%note-number->octave+name b "portamento end note")
                 (let1 diff (- oct2 oct1)
                   (unless (<= -1 diff 1)
                     (errorf <sxmml-value-error>
                             "invalid MUCOM88 portamento octave difference: ~d (expected -1, 0 or 1)" diff))
                   (let ([pre (octave-prefix oct1)]
                         [shift (case diff [(1) ">"] [(-1) "<"] [else ""])])
                     (set! octave oct2)
                     (put! (format #f "~a{~a%~d~a~a}" pre name1 ticks shift name2)))))))]
          [other (errorf <sxmml-value-error> "invalid portamento: ~s" other)]))
      (define (emit-rhythm-emit obj)
        (let ([mask (%rhythm-mask obj)]
              [ticks (%integer "rhythm duration" (slot-ref obj 'ticks) 1 16777215)])
          (unless (and rhythm-mask (= rhythm-mask mask))
            (put! (format #f "@~d" mask))
            (set! rhythm-mask mask))
          (cond [(> ticks 255)
                 (put! "c%255")
                 (emit-rest (- ticks 255))]
                [else
                 (put! (string-append "c" (duration-suffix ticks)))])))
      ;; ダンプ(!)は YM2608 Port 0 レジスタ $10 の bit7=1 (DUMP) を直接書き込む。
      ;; 16進リテラル($xx)は直後のc等(a-f/A-F)と結合しないよう空白で終端する。
      (define (emit-rhythm-dump obj)
        (let1 mask (%rhythm-mask obj)
          (%integer "rhythm dump mask" mask 1 63)
          (put! (format #f "y$10,$~2,'0X " (logior #x80 mask)))))
      (define (emit-relative-volume obj max)
        (let1 d (%integer "relative volume" (slot-ref obj 'value) (- max) max)
          (cond [(zero? d) #f]
                [(= d 1) (put! ")")]
                [(= d -1) (put! "(")]
                [(positive? d) (put! (format #f ")~d" d))]
                [else (put! (format #f "(~d" (- d)))])))
      (define (emit-lfo obj)
        (let1 vals (sxmml-mucom88-lfo-values (%lookup (slot-ref env 'lfo) (slot-ref obj 'value) "LFO"))
          (put! (format #f "M~a" (%csv vals)))
          (unless (slot-ref obj 'enabled) (put! "MF0"))))
      (define (emit node)
        (cond
         [(pair? node)
          (match node
            [('repeat _ front escape back end)
             (put! "[")
             (reset-local-state!)
             (for-each emit front)
             (when escape
               (put! "/")
               (reset-local-state!)
               (for-each emit back))
             (put! (format #f "]~d" (slot-ref end 'value)))
             (reset-local-state!)]
            [('ytl . pairs)
             (for-each (^[p] (put! (format #f "yTL,~d,~d" (car p) (cdr p)))) pairs)]
            ;; 16進リテラル($xx)は直後のa-f/A-F(音符やD/E等)と結合しないよう空白で終端する。
            [('hw-osc enable speed)
             (put! (if (= enable 1)
                     (format #f "y$22,$~2,'0X " (logior #x08 speed))
                     "y$22,$00 "))]
            [('hw-lfo speed pms ams)
             (put! (format #f "H~d,~d,~d" speed pms ams))]
            [('rhythm-volume . vals)
             (put! (format #f "v~a" (%csv vals)))])]
         [(is-a? node <sxmml-mml-loop>)
          (put! "L")
          (reset-local-state!)]
         [(is-a? node <sxmml-mml-rest>)
          (emit-rest (slot-ref node 'ticks))]
         [(is-a? node <sxmml-mml-tempo>)
          (put! (format #f "T~d" (%integer "BPM" (slot-ref node 'value) 1 255)))]
         [(is-a? node <sxmml-mml-tempo-absolute>)
          (put! (format #f "t~d" (%integer "Timer-B" (slot-ref node 'value) 0 255)))]
         ;; リズムトラック固有
         [(eq? source 'rhythm)
          (cond [(is-a? node <sxmml-rhythm-emit>) (emit-rhythm-emit node)]
                [(is-a? node <sxmml-rhythm-dump>) (emit-rhythm-dump node)]
                [(is-a? node <sxmml-rhythm-pan>) (for-each put! (%rhythm-pan-tokens node))]
                [else (errorf <sxmml-value-error> "unsupported MUCOM88 rhythm command: ~s" node)])]
         ;; 通常トラック（FM / SSG / ADPCM）
         [(is-a? node <sxmml-mml-portamento>) (emit-portamento node)]
         [(is-a? node <sxmml-mml-note>) (emit-note node)]
         [(is-a? node <sxmml-mml-tie>) (put! "&")]
         [(is-a? node <sxmml-mml-gate-time>)
          (put! (format #f "q~d" (%integer "gate time" (slot-ref node 'value) 0 255)))]
         [(is-a? node <sxmml-mml-pan>)
          (put! (format #f "p~d" (%integer "pan" (slot-ref node 'value) 0 3)))]
         [(is-a? node <sxmml-mml-detune>)
          (put! (format #f "D~d" (%integer "detune" (slot-ref node 'value) -32768 32767)))]
         [(is-a? node <sxmml-mucom88-lfo-set>)
          (emit-lfo node)]
         [(is-a? node <sxmml-mml-lfo-switch>)
          (put! (if (slot-ref node 'value) "MF1" "MF0"))]
         [(is-a? node <sxmml-mml-voice>)
          (case source
            [(opn) (put! (format #f "@~d" (sxmml-mucom88-fm-voice-number! voices (slot-ref node 'value))))]
            [(ssg)
             (let* ([id (slot-ref node 'value)]
                    [n (and (symbol? id) (string->number (symbol->string id)))])
               (unless (and n (exact-integer? n) (<= 0 n 15))
                 (errorf <sxmml-value-error> "invalid MUCOM88 SSG voice: ~a (expected an integer from 0 to 15)" id))
               (put! (format #f "@~d" n)))]
            [(pcm)
             (put! (format #f "@~d" (sxmml-mucom88-pcm-voice-number env (slot-ref node 'value))))])]
         [(and (eq? source 'ssg) (is-a? node <sxmml-mml-volume>))
          (put! (format #f "v~d" (%integer "SSG volume" (slot-ref node 'value) 0 15)))]
         [(and (eq? source 'ssg) (is-a? node <sxmml-mml-volume-change>))
          (emit-relative-volume node 15)]
         [(and (eq? source 'pcm) (is-a? node <sxmml-mml-volume>))
          (put! (format #f "v~d" (%integer "ADPCM volume" (slot-ref node 'value) 0 255)))]
         [(and (eq? source 'pcm) (is-a? node <sxmml-mml-volume-change>))
          (emit-relative-volume node 255)]
         [(and (eq? source 'ssg) (is-a? node <sxmml-mml-envelope>))
          (let1 vals (sxmml-mucom88-envelope-values (%lookup (slot-ref env 'envelope) (slot-ref node 'value) "envelope"))
            (put! (format #f "E~a" (%csv vals))))]
         [(and (eq? source 'ssg) (is-a? node <sxmml-mml-output-switch>))
          (put! (format #f "P~d" (%integer "output switch" (slot-ref node 'value) 0 3)))]
         [(and (eq? source 'ssg) (is-a? node <sxmml-mml-noise-frequency>))
          (put! (format #f "w~d" (%integer "noise frequency" (slot-ref node 'value) 0 31)))]
         [else (errorf <sxmml-value-error> "unsupported MUCOM88 ~a command: ~s" source node)]))
      (for-each emit nodes)
      (finish!))))

;; 出力環境 `env` から Open MUCOM88（v1.7 準拠）向け `.muc` ファイルを CP932（CRLF）で一時ファイル経由にて生成し、
;; `<sxmml-output-result>` を返す。出力先が `#f` または分解能（1～63）・メタデータ・音色数（最大 32）等の違反時は `<sxmml-value-error>`。
(define (sxmml-mucom88-source-output env)
  (let* ([path (slot-ref env 'output)]
         [resolution (%integer "resolution" (slot-ref env 'resolution) 1 63)]
         [clock (* 4 resolution)]
         [metadata (sxmml-mucom88-metadata-entries (slot-ref env 'metadata))]
         [tracks (sxmml-mucom88-tracks-select env 'mucom88-source)]
         [voices (make <sxmml-mucom88-fm-voices> :definitions (sxmml-voice-table-find env 'opn))])
    (unless path
      (error <sxmml-value-error> "output file is not specified"))
    (let* ([default-osc-speed (sxmml-mucom88-default-osc-speed env tracks)]
           [body
            (with-output-to-string
              (^[]
                (sxmml-mucom88-for-each-track-ir
                 (^[part source track ir]
                   (when (pair? ir)
                     (%with-track-context
                      track
                      (^[]
                        (let1 prepared (sxmml-mucom88-track-prepare env track source ir default-osc-speed)
                          (%track-output env part source track prepared voices clock))))))
                 tracks env)))])
      (call-with-temporary-file
       (^[port name]
         (with-output-conversion port
           (^[]
             (for-each (^[entry] (format #t "#~a ~a\r\n" (car entry) (cdr entry))) metadata)
             (sxmml-mucom88-for-each-fm-voice %fm-voice-output voices)
             (display body))
           :encoding "cp932")
         (close-port port)
         (sys-rename name path))
       :directory (sys-dirname path))
      (make <sxmml-output-result> :output path
            :track-names (map (^[row] (slot-ref (car row) 'name)) tracks)))))

(sxmml-mode-register!
 (make <sxmml-mode>
   :name 'mucom88 :setup sxmml-mucom88-setup!
   :backend sxmml-mucom88-source-output :output-extension "muc"))
