#!tuna
(import (files) (buffers) (layout) (modes) (keys) (commands) (ask) (program-requests) (hooks) (options) (tables))

(define-record-type (%edit %make-edit %edit?)
  (sealed #t)
  (fields request path))

(define %edits (make-eq-hashtable))

(hooks:define-hook finish-checks
  "Called with the buffer before finishing; an entry that returns #f keeps the buffer open and the program waiting.")

(hooks:define-hook cancel-checks
  "Called with the buffer before canceling; an entry that returns #f keeps it open.")

(hooks:define-hook finished "Called with the file's path after finishing.")

(hooks:define-hook canceled "Called with the file's path after canceling.")

(tables:define-table keymap "Keys in a buffer a program waits for.")

(modes:define-minor-mode mode
  "Whether a program waits for this buffer: C-c C-c finishes the edit and C-c C-k cancels it."
  (keymap keymap))

(define (%resolved directory file)
  (if (and (fx> (string-length file) 0) (char=? (string-ref file 0) #\/))
      file
      (string-append directory (if (and (fx> (string-length directory) 0)
                                        (char=? (string-ref directory (fx- (string-length directory) 1)) #\/))
                                   "" "/")
                     file)))

(define (%take-edit! buffer)
  (let ([e (eq-hashtable-ref %edits buffer #f)])
    (eq-hashtable-delete! %edits buffer)
    e))

;; The message comes before the visit, so a message the visited
;; buffer's mode hooks say replaces it.
(define (%serve request)
  (let ([arguments (program-requests:request-arguments request)])
    (if (null? arguments)
        (program-requests:refuse! request)
        (let* ([path (%resolved (program-requests:request-directory request) (car arguments))]
               [stale (files:buffer-visiting path)])
          (when stale
            (guard (c [(i/o-error? c) (void)]) (files:revert-from-file stale)))
          (ask:message "Type C-c C-c to finish, C-c C-k to cancel")
          (let ([b (files:visit path)])
            (eq-hashtable-set! %edits b (%make-edit request (or (files:path b) path)))
            (buffers:with-buffer b (options:set-local! mode #t))
            (layout:switch-to-buffer b))))))

;; Git runs GIT_EDITOR through the shell, so the launcher's path is
;; quoted for it.
(define %kind (program-requests:define-kind "edit" '() (lambda (request) #f) %serve))

(define (environment variable)
  (unless (and (string? variable) (fx> (string-length variable) 0))
    (assertion-violation 'with-editor:environment "not a variable name" variable))
  (list (cons variable (program-requests:launcher-command %kind))))

(define %edit-procedures (make-eqv-hashtable))

(define %next-edit-procedure 0)

;; An environment names its procedure by a number, the only thing a
;; request carries back; the entry goes with the request it answers.
(define (%serve-procedure request)
  (let* ([arguments (program-requests:request-arguments request)]
         [id (string->number (or (program-requests:request-variable request "TUNA_EDIT_PROCEDURE") ""))]
         [edit (and id (hashtable-ref %edit-procedures id #f))])
    (when id (hashtable-delete! %edit-procedures id))
    (if (and edit (pair? arguments)
             (guard (c [(not (cancelled? c)) (report c) #f])
               (edit (%resolved (program-requests:request-directory request) (car arguments)))
               #t))
        (program-requests:answer! request "")
        (program-requests:refuse! request))))

(define %procedure-kind
  (program-requests:define-kind "edit-procedure" '("TUNA_EDIT_PROCEDURE") (lambda (request) #f) %serve-procedure))

(define (procedure-environment variable edit)
  (unless (and (string? variable) (fx> (string-length variable) 0))
    (assertion-violation 'with-editor:procedure-environment "not a variable name" variable))
  (unless (procedure? edit)
    (assertion-violation 'with-editor:procedure-environment "not a procedure" edit))
  (let ([id %next-edit-procedure])
    (set! %next-edit-procedure (+ id 1))
    (hashtable-set! %edit-procedures id edit)
    (list (cons variable (program-requests:launcher-command %procedure-kind))
          (cons "TUNA_EDIT_PROCEDURE" (number->string id)))))

(define (%waiting-buffer who)
  (let ([b (buffers:current)])
    (unless (and b (eq-hashtable-ref %edits b #f))
      (error who "no program waits for this buffer"))
    b))

(commands:define-command (finish [force (commands:prefix-argument)])
  "Saves the buffer and tells the program waiting for it to go on, then kills the buffer; with a prefix argument, without asking with-editor:finish-checks."
  (let ([b (%waiting-buffer 'with-editor:finish)])
    (when (or force (for-all (lambda (entry) (entry b)) (hooks:entries finish-checks)))
      (files:save-buffer b)
      (let ([e (eq-hashtable-ref %edits b #f)])
        (cond
          [(and (not (program-requests:closed? (%edit-request e))) (program-requests:answer! (%edit-request e) ""))
           (%take-edit! b)
           (buffers:kill! b)
           (finished (%edit-path e))]
          [else (ask:message "The program that asked for this file has ended")])))))

;; Unmarked before it is killed, so files does not ask about the edits
;; the cancel throws away.
(commands:define-command (cancel [force (commands:prefix-argument)])
  "Tells the program waiting for the buffer to give up, and kills the buffer without saving; with a prefix argument, without asking with-editor:cancel-checks."
  (let ([b (%waiting-buffer 'with-editor:cancel)])
    (when (or force (for-all (lambda (entry) (entry b)) (hooks:entries cancel-checks)))
      (let ([e (%take-edit! b)])
        (program-requests:cancel! (%edit-request e))
        (buffers:set-modified! b #f)
        (buffers:kill! b)
        (canceled (%edit-path e))))))

(define (%cancel-killed buffer)
  (let ([e (%take-edit! buffer)])
    (when e
      (program-requests:cancel! (%edit-request e))
      (canceled (%edit-path e)))))

(keys:bind! keymap "C-c C-c" finish)
(keys:bind! keymap "C-c C-k" cancel)
(hooks:add! buffers:killed %cancel-killed)
