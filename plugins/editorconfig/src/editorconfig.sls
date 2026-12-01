#!tuna
(import (buffers) (files) (modes) (indentation) (views) (jobs) (commands) (hooks) (options))

(define %self (current-owner))

(hooks:define-hook converters
  "Called with a buffer, current, and its EditorConfig properties, a list of pairs of a key and a value, both strings; each entry returns a list of pairs of an option and a value, which editorconfig sets as file-local values in the buffer, a later pair for one option winning.")

(jobs:define-worker (%reader path emit)
  (import (editorconfig properties))
  (emit (guard (c [(error? c) (cons 'failed (error-text c))])
          (cons 'read (file-properties path)))))

;; Unloading this module stops its jobs without ending them, so it
;; resumes the tasks waiting for them itself.
(define %waiting '())

(define (%take-waiter! w)
  (and (memq w %waiting)
       (begin (set! %waiting (remq w %waiting)) #t)))

(define (%stop-waiting!)
  (let ([stopped %waiting])
    (set! %waiting '())
    (for-each (lambda (resume)
                (resume
                  (lambda ()
                    (raise (condition (make-error) (make-who-condition 'editorconfig:file-properties)
                                      (make-message-condition "the editorconfig plugin was unloaded"))))))
              stopped)))

(define (file-properties path)
  (unless (and (string? path) (fx> (string-length path) 0) (char=? (string-ref path 0) #\/))
    (assertion-violation 'editorconfig:file-properties "not an absolute path" path))
  (let ([result #f])
    (suspend
      (lambda (resume)
        (call-as-owner %self
          (lambda ()
            (jobs:start %reader path
              (lambda (v) (set! result v))
              (lambda (ended)
                (when (%take-waiter! resume)
                  (resume
                    (lambda ()
                      (cond
                        [(condition? ended) (raise ended)]
                        [ended (assertion-violation 'editorconfig:file-properties "the job was stopped")]
                        [(eq? (car result) 'failed)
                         (raise (condition (make-error) (make-who-condition 'editorconfig:file-properties)
                                           (make-message-condition (cdr result))))]
                        [else (cdr result)]))))))))
        (set! %waiting (cons resume %waiting))))))

(define %properties (make-weak-eq-hashtable))

(define %applied (make-weak-eq-hashtable))

(define (properties buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'editorconfig:properties "not a buffer" buffer))
  (hashtable-ref %properties buffer '()))

(define (%check-converter-arguments who buffer properties)
  (unless (buffers:buffer? buffer)
    (assertion-violation who "not a buffer" buffer))
  (unless (and (list? properties) (for-all (lambda (p) (and (pair? p) (string? (car p)) (string? (cdr p)))) properties))
    (assertion-violation who "not a list of pairs of a key and a value" properties)))

(define (%property properties key)
  (let ([p (assoc key properties)])
    (and p (cdr p))))

(define (%whole-number text)
  (and text
       (fx> (string-length text) 0)
       (for-all (lambda (c) (char<=? #\0 c #\9)) (string->list text))
       (let ([n (string->number text)])
         (and (fixnum? n) (fx> n 0) n))))

;; With no tab_width, only a tab style takes the tab width from
;; indent_size, as Emacs's does: the specification's default would
;; change how tabs already in a space-indented file are drawn.
(define (indentation-settings buffer properties)
  (%check-converter-arguments 'editorconfig:indentation-settings buffer properties)
  (let* ([size (%property properties "indent_size")]
         [tab-width (or (%whole-number (%property properties "tab_width"))
                        (and (equal? (%property properties "indent_style") "tab") (%whole-number size)))]
         [style (or (%property properties "indent_style") (and (equal? size "tab") "tab"))]
         [step (if (equal? size "tab")
                   (or tab-width (buffers:with-buffer buffer (views:tab-width)))
                   (%whole-number size))])
    (append (if tab-width (list (cons views:tab-width tab-width)) '())
            (cond
              [(equal? style "tab") (list (cons indentation:use-tabs? #t))]
              [(equal? style "space") (list (cons indentation:use-tabs? #f))]
              [else '()])
            (if step (list (cons indentation:step step)) '()))))

(define (%boolean-setting properties key option)
  (let ([value (%property properties key)])
    (cond
      [(equal? value "true") (list (cons option #t))]
      [(equal? value "false") (list (cons option #f))]
      [else '()])))

(define (final-newline-settings buffer properties)
  (%check-converter-arguments 'editorconfig:final-newline-settings buffer properties)
  (%boolean-setting properties "insert_final_newline" files:require-final-newline))

(define (trailing-whitespace-settings buffer properties)
  (%check-converter-arguments 'editorconfig:trailing-whitespace-settings buffer properties)
  (%boolean-setting properties "trim_trailing_whitespace" files:trim-trailing-whitespace?))

(define (%checked-pairs pairs)
  (unless (and (list? pairs) (for-all (lambda (p) (and (pair? p) (options:option? (car p)))) pairs))
    (assertion-violation 'editorconfig:converters "an entry returned no list of pairs of an option and a value" pairs))
  pairs)

;; Options set before and given no value now are taken back, so a key
;; deleted from the file stops counting. The values are this module's even
;; when editorconfig:reapply, a command, runs as the user, so its unload
;; takes them back.
(define (%apply! buffer)
  (let* ([properties (hashtable-ref %properties buffer '())]
         [pairs (buffers:with-buffer buffer
                  (apply append (map (lambda (entry) (%checked-pairs (entry buffer properties))) (hooks:entries converters))))]
         [options (fold-left (lambda (found p) (if (memq (car p) found) found (cons (car p) found))) '() pairs)]
         [dropped (remp (lambda (o) (memq o options)) (hashtable-ref %applied buffer '()))])
    (call-as-owner %self
      (lambda ()
        (buffers:with-buffer buffer
          (unless (null? dropped) (apply options:unset-file-local! dropped))
          (unless (null? pairs)
            (apply options:set-file-local! (fold-right (lambda (p rest) (cons* (car p) (cdr p) rest)) '() pairs))))))
    (hashtable-set! %applied buffer options)))

(define (%read! buffer)
  (let ([path (files:path buffer)])
    (when path
      (let ([read (file-properties path)])
        (when (and (buffers:live? buffer) (equal? (files:path buffer) path))
          (hashtable-set! %properties buffer read)
          (%apply! buffer))))))

(define (%read-later! buffer)
  (spawn-task (lambda (restore) (when (buffers:live? buffer) (%read! buffer)))))

(define (%reapply! buffer)
  (when (hashtable-contains? %properties buffer)
    (%apply! buffer)))

(define (%path-changed! buffer old new) (%read-later! buffer))

(commands:define-command (reapply [buffer (buffers:current)])
  "Reads the EditorConfig files of BUFFER's file again and sets its settings from them."
  (unless (buffers:buffer? buffer)
    (assertion-violation 'editorconfig:reapply "not a buffer" buffer))
  (%read! buffer))

(hooks:add! converters indentation-settings)
(hooks:add! converters final-newline-settings)
(hooks:add! converters trailing-whitespace-settings)
;; Before auto-mode sets the mode, so the change of mode finds the
;; properties read.
(hooks:add! files:after-visit %read! -60)
;; Ahead of other entries, so they see the file's settings, as Emacs sets
;; them before after-change-major-mode-hook.
(hooks:add! modes:major-mode-changed %reapply! -10)
(hooks:add! files:visited-path-changed %path-changed!)
;; A temporary visit, as a picker's preview makes, is read once it
;; becomes a visit, as Emacs's delayed mode hooks skip hack-local-variables.
(for-each (lambda (b) (unless (files:temporary? b) (%read-later! b))) (files:buffers))
(on-unload %stop-waiting!)
