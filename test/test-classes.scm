;;;
;;; sxmml.classesの検査
;;;

(use gauche.test)

(test-start "sxmml.classes")
(use sxmml.classes)
(test-module 'sxmml.classes)

(test* "構文・値・参照を共通のエラーとして区別できる"
       '(#t #t #t #t #t #t #f)
       (list (sxmml-error? (make-condition <sxmml-mml-syntax-error> 'message "mml"))
             (sxmml-syntax-error? (make-condition <sxmml-mml-syntax-error> 'message "mml"))
             (sxmml-syntax-error? (make-condition <sxmml-form-syntax-error> 'message "form"))
             (sxmml-form-syntax-error? (make-condition <sxmml-form-syntax-error> 'message "form"))
             (sxmml-error? (make-condition <sxmml-value-error> 'message "value"))
             (sxmml-error? (make-condition <sxmml-reference-error> 'message "reference"))
             (sxmml-value-error? (make-condition <sxmml-reference-error> 'message "reference"))))
(test* "位置とトラックの文脈はエラーとは独立したconditionである"
       '(#t #f #t #f)
       (let ([source (make-condition <sxmml-source-context> 'source-location "a.sxl:3")]
             [track (make-condition <sxmml-track-context> 'track-name 'G)])
         (list (condition? source) (sxmml-error? source)
               (condition? track) (sxmml-error? track))))
(test* "廃止したフォームエラーの公開名は残さない"
       '()
       (filter (cut memq <> (module-exports (find-module 'sxmml.classes)))
               '(<sxmml-form-error> sxmml-form-error? sxmml-form-error-location sxmml-form-error-cause)))

(test* "未使用の旧クラスは公開名に残さない"
       '()
       (filter (cut memq <> (module-exports (find-module 'sxmml.classes)))
               '(<sxmml-mml-nop> <sxmml-mml-length> <sxmml-mml-octave>
                 <sxmml-optimize-environment> <sxmml-optimize-2nd-pass-context>)))

(test* "時間消費イベントと単音音符の継承関係"
       '(#t #t #t #t #f #f #f #f #t #t #f)
       (let ([note (make <sxmml-mml-note> :value 48 :ticks 12)]
             [rest (make <sxmml-mml-rest> :value #f :ticks 12)]
             [port (make <sxmml-mml-portamento> :value '(48 . 52) :ticks 12)]
             [emit (make <sxmml-rhythm-emit> :value #t :bass #t :ticks 12)]
             [dump (make <sxmml-rhythm-dump> :bass #t)])
         (list (is-a? note <sxmml-mml-timed>)
               (is-a? rest <sxmml-mml-timed>)
               (is-a? port <sxmml-mml-timed>)
               (is-a? emit <sxmml-mml-timed>)
               (is-a? rest <sxmml-mml-note>)
               (is-a? port <sxmml-mml-note>)
               (is-a? emit <sxmml-mml-note>)
               (is-a? dump <sxmml-mml-timed>)
               (is-a? dump <sxmml-mml-control>)
               (is-a? dump <sxmml-rhythm>)
               (is-a? dump <sxmml-rhythm-emit>))))

(test* "制御・LFO・設定スコープとリズムの継承関係"
       '(#t #t #t #t #f #t #t #t #t #t #t #t #t #t #t #f)
       (let ([tie (make <sxmml-mml-tie>)]
             [lfo (make <sxmml-mml-lfo> :value 'L1 :channel 'A)]
             [sw (make <sxmml-mml-lfo-switch> :value #t :channel 'A)]
             [tempo (make <sxmml-mml-tempo> :value 120)]
             [tempo-abs (make <sxmml-mml-tempo-absolute> :value 200)]
             [noise (make <sxmml-mml-noise-frequency> :value 8)]
             [hwlfo (make <sxmml-mml-hardware-lfo> :value 'osc1)]
             [voice (make <sxmml-mml-voice> :value 'v1)]
             [rvol (make <sxmml-rhythm-volume> :bass 10)]
             [rvolc (make <sxmml-rhythm-volume-change> :bass 1)]
             [rpan (make <sxmml-rhythm-pan> :bass 3)])
         (list (is-a? tie <sxmml-mml-control>)
               (is-a? lfo <sxmml-mml-lfo-command>)
               (is-a? sw <sxmml-mml-lfo-command>)
               (is-a? lfo <sxmml-mml-track-setting>)
               (is-a? sw <sxmml-mml-lfo>)
               (is-a? tempo <sxmml-mml-shared-setting>)
               (is-a? tempo-abs <sxmml-mml-shared-setting>)
               (is-a? noise <sxmml-mml-shared-setting>)
               (is-a? voice <sxmml-mml-track-setting>)
               (is-a? rvol <sxmml-mml-track-setting>)
               (is-a? rvolc <sxmml-mml-track-setting>)
               (is-a? rpan <sxmml-mml-track-setting>)
               (is-a? rvol <sxmml-mml>)
               (is-a? hwlfo <sxmml-mml-shared-setting>)
               (is-a? hwlfo <sxmml-mml-setting>)
               (is-a? hwlfo <sxmml-mml-track-setting>))))

(test-end :exit-on-failure #t)
