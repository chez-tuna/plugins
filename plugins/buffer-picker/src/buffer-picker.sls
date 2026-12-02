#!tuna
(import (completion) (buffers) (commands) (editing) (keys) (views) (layout) (files) (ask) (hooks) (options) (saved))

(saved:define-saved buffer-history '() (lambda (v) (and (list? v) (for-all string? v))))

(define (%current-buffer)
  (let ([v (views:current)]) (and v (views:buffer v))))

(hooks:define-hook excluded
  "Called with a buffer by buffer-picker:buffers and buffer-picker:modified-buffers; an entry that returns true keeps it out, and buffer-picker:excluded-buffers lists it.")

(define (internal-buffer? buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'buffer-picker:internal-buffer? "not a buffer" buffer))
  (buffers:internal-name? (buffers:name buffer)))

(define (%excluded? buffer) (exists (lambda (entry) (entry buffer)) (hooks:entries excluded)))

;; The buffer used last that is not on screen comes first, so RET alone
;; returns to the buffer left last.
(define (%in-switch-order listed?)
  (let* ([current (%current-buffer)]
         [live (filter (lambda (b) (and (not (eq? b current)) (listed? b))) (buffers:all))]
         [on-screen (map views:buffer (layout:views))])
    (append (remp (lambda (b) (memq b on-screen)) live)
            (filter (lambda (b) (memq b on-screen)) live)
            (if (and current (listed? current)) (list current) '()))))

(define (%candidates listed) (list->vector (map (lambda (b) (cons (buffers:name b) b)) listed)))

(define (%check-display-view who display-view)
  (unless (or (not display-view) (procedure? display-view))
    (assertion-violation who "neither a procedure nor #f" display-view)))

(define (%preview display-view)
  (if display-view
      (let ([shown #f])
        (values (lambda (b)
                  (cond
                    [b (set! shown (display-view b)) (views:preview-buffer! shown b)]
                    [shown (views:end-preview! shown)]))
                (lambda (chosen) (when shown (views:end-preview! shown)))))
      (values #f #f)))

(define buffers
  (case-lambda
    [(display-view) (buffers display-view (buffers:all))]
    [(display-view offered)
     (%check-display-view 'buffer-picker:buffers display-view)
     (unless (and (list? offered) (for-all buffers:buffer? offered))
       (assertion-violation 'buffer-picker:buffers "not a list of buffers" offered))
     (let ([given (make-eq-hashtable)])
       (for-each (lambda (b) (eq-hashtable-set! given b #t)) offered)
       (let-values ([(show end) (%preview display-view)])
         (completion:source
           (candidates (%candidates (%in-switch-order (lambda (b) (and (eq-hashtable-contains? given b) (not (%excluded? b)))))))
           (in-order)
           (title "Buffers")
           (narrow #\b)
           (category completion:buffer-category)
           (preview show end))))]))

;; An internal buffer belongs to the plugin that made it, which may show
;; it in a part of its own, as the minibuffer shows its prompts; a preview
;; would show it in a second view.
(define (excluded-buffers display-view)
  (%check-display-view 'buffer-picker:excluded-buffers display-view)
  (completion:source
    (candidates (%candidates (%in-switch-order %excluded?)))
    (in-order)
    (title "Excluded buffers")
    (narrow #\space)
    (hidden)
    (category completion:buffer-category)))

(define (modified-buffers display-view)
  (%check-display-view 'buffer-picker:modified-buffers display-view)
  (let-values ([(show end) (%preview display-view)])
    (completion:source
      (candidates (%candidates (%in-switch-order (lambda (b) (and (buffers:modified? b) (files:path b) (not (%excluded? b)))))))
      (in-order)
      (title "Modified buffers")
      (narrow #\*)
      (hidden)
      (category completion:buffer-category)
      (preview show end))))

(options:define-option sources
  (list (lambda (display-view) (buffers #f)) excluded-buffers (lambda (display-view) (modified-buffers #f)))
  (lambda (v) (and (list? v) (for-all procedure? v)))
  "Procedures called by buffer-picker:switch-to-buffer, each returning a source, with the procedure layout:call-with-display-view gives, of a buffer, that returns the view the switch shows it in; buffer-picker:buffers and buffer-picker:modified-buffers given it preview there.")

(options:define-option new-buffer (lambda (name) (buffers:make name "")) procedure?
  "Called with a name that no buffer has by buffer-picker:switch-to-buffer; it returns the buffer to make and show, by default an empty one of that name.")

(define read-buffer
  (case-lambda
    [(question) (read-buffer question buffer-history #f)]
    [(question h) (read-buffer question h #f)]
    [(question h default)
     (unless (or (not default) (buffers:buffer? default))
       (assertion-violation 'buffer-picker:read-buffer "neither a buffer nor #f" default))
     (completion:read question (list (buffers #f) (excluded-buffers #f)) h (and default (buffers:name default)))]))

(define (%read-switch)
  (layout:call-with-display-view
    (lambda (display-view)
      (let ([v (completion:read-or-input "Switch to buffer: " (map (lambda (p) (p display-view)) (sources)) buffer-history)])
        (cond
          [(or (buffers:buffer? v) (pair? v)) v]
          [else (or (buffers:find v) ((new-buffer) v))])))))

(define (%location? v)
  (and (pair? v) (string? (car v)) (pair? (cdr v))
       (or (and (integer? (cadr v)) (exact? (cadr v)) (integer? (cddr v)) (exact? (cddr v)) (>= (cddr v) 0))
           (and (not (cadr v)) (not (cddr v))))))

(commands:define-command (switch-to-buffer [target (%read-switch)])
  "Shows TARGET in the selected view: a buffer, or a location, a path, a line number and a column, whose file it visits there; a line of #f leaves point where the visit put it."
  (cond
    [(buffers:buffer? target) (layout:switch-to-buffer target)]
    [(%location? target)
     (let ([b (files:visit (car target))])
       (layout:switch-to-buffer b)
       (when (cadr target)
         (views:set-point! (layout:selected-view) (editing:line-position b (cadr target) (cddr target)))))]
    [else (assertion-violation 'buffer-picker:switch-to-buffer "neither a buffer nor a location" target)]))

(commands:define-command (switch-to-buffer-other-view)
  "Reads a buffer or a location as buffer-picker:switch-to-buffer does, under layout:display-in-other-view as the overriding action, so the read previews in the view the choice then shows in, another view, which it selects."
  (layout:call-with-overriding-action layout:display-in-other-view (lambda () (switch-to-buffer (%read-switch)))))

(commands:define-command (kill-buffer [buffer (read-buffer "Kill buffer: " buffer-history (%current-buffer))])
  "Kills BUFFER."
  (buffers:kill! buffer)
  (void))

;; The buffer is read first, as Embark's embark-rename-buffer reads it,
;; so an action on a buffer chosen anywhere renames that buffer.
(define (%read-rename)
  (let ([b (read-buffer "Rename buffer: " buffer-history (%current-buffer))])
    (values b (ask:line (string-append "Rename " (buffers:name b) " to: ") (buffers:name b)))))

(commands:define-command (rename-buffer [(buffer name) (%read-rename)] [unique? (commands:prefix-argument)])
  "Gives BUFFER the name NAME, which no other buffer may have; with UNIQUE?, NAME or the first of NAME<2>, NAME<3> and so on not in use."
  (unless (buffers:buffer? buffer)
    (assertion-violation 'buffer-picker:rename-buffer "not a buffer" buffer))
  (unless (string? name)
    (assertion-violation 'buffer-picker:rename-buffer "not a string" name))
  (when (string=? name "")
    (error 'buffer-picker:rename-buffer "Empty string is invalid as a buffer name"))
  (let ([other (buffers:find name)])
    (cond
      [(or (not other) (eq? other buffer)) (buffers:rename! buffer name)]
      [unique? (buffers:rename! buffer (buffers:free-name name))]
      [else (error 'buffer-picker:rename-buffer (format "Buffer name ‘~a’ is in use" name))])))

(hooks:add! excluded internal-buffer?)
(keys:bind! keys:global "C-x b" switch-to-buffer)
(keys:bind! keys:global "C-x 4 b" switch-to-buffer-other-view)
(keys:bind! keys:global "C-x k" kill-buffer)
(keys:bind! completion:buffer-action-keymap "b" switch-to-buffer)
(keys:bind! completion:buffer-action-keymap "k" kill-buffer)
(keys:bind! completion:buffer-action-keymap "o" switch-to-buffer-other-view)
(keys:bind! completion:buffer-action-keymap "r" rename-buffer)
