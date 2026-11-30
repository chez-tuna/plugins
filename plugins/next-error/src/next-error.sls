#!tuna
(import (buffers) (views) (layout) (jump-history) (pulse) (ask) (commands) (keys) (options) (tables))

(define-enumeration from (point start) %froms)

(options:define-option function #f (lambda (v) (or (not v) (procedure? v)))
  "A procedure of a view showing a list, a count of loci and where to count from, (next-error:from point) or (next-error:from start), that moves that many loci in the list and visits the one reached with next-error:visit-locus; a list's mode sets it locally.")

(tables:define-table repeat-keymap "Keys that go on moving through the list after next-error:next-error or next-error:previous-error.")

(define %last #f)

(define (%list-buffer? b)
  (and (buffers:live? b) (buffers:with-buffer b (function)) #t))

(define (last-buffer)
  (and %last (buffers:live? %last) %last))

(commands:define-command (select-buffer [buffer (ask:choice "Select next-error buffer: "
                                                  (map (lambda (b) (cons (buffers:name b) b))
                                                       (filter %list-buffer? (buffers:all))))])
  "Makes BUFFER the list next-error:next-error moves in."
  (unless (and (buffers:buffer? buffer) (%list-buffer? buffer))
    (assertion-violation 'next-error:select-buffer "not a live buffer with a next-error:function" buffer))
  (set! %last buffer))

(define (find-buffer)
  (let ([current (buffers:current)])
    (cond
      [(and (last-buffer) (%list-buffer? %last)) %last]
      [(and current (%list-buffer? current)) current]
      [(find %list-buffer? (buffers:all))]
      [else (error 'next-error:find-buffer "No buffers contain error message locations")])))

(define (%tell buffer word)
  (ask:message (string-append word " locus from " (buffers:name buffer))))

(define (tell-locus buffer n)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'next-error:tell-locus "not a buffer" buffer))
  (unless (fixnum? n)
    (assertion-violation 'next-error:tell-locus "not a count" n))
  (%tell buffer (cond [(fx> n 0) "Next"] [(fx< n 0) "Previous"] [else "Current"])))

(define (%go! n start?)
  (let* ([b (find-buffer)] [view (or (layout:find-view b) (layout:display-buffer b))])
    ((buffers:with-buffer b (function)) view n (if start? (from start) (from point)))
    (set! %last b)
    (if start? (%tell b "First") (tell-locus b n))))

(define (%check-locus who list-buffer target position ranges)
  (unless (and (buffers:buffer? list-buffer) (%list-buffer? list-buffer))
    (assertion-violation who "not a live buffer with a next-error:function" list-buffer))
  (unless (and (buffers:buffer? target) (buffers:live? target))
    (assertion-violation who "not a live buffer" target))
  (unless (fixnum? position)
    (assertion-violation who "not a position" position))
  (unless (and (list? ranges) (for-all (lambda (r) (and (list? r) (fx= (length r) 2) (for-all fixnum? r))) ranges))
    (assertion-violation who "not a list of ranges" ranges)))

;; From the list, the place goes beside it so the list stays in view; from
;; elsewhere it takes the selected view, so the views the user is not in
;; are left as they were.
(define (visit-locus list-buffer target position ranges)
  (%check-locus 'next-error:visit-locus list-buffer target position ranges)
  (let* ([current (views:current)]
         [before (map (lambda (v) (cons v (and (views:buffer v) (cons (views:buffer v) (views:point v))))) (layout:views))]
         [view (cond
                 [(eq? (views:buffer current) list-buffer) (layout:display-buffer target layout:display-in-other-view)]
                 [(eq? (views:buffer current) target) current]
                 [else (layout:switch-to-buffer target) (layout:selected-view)])]
         [left (assq view before)])
    (set! %last list-buffer)
    (layout:select! view)
    (if (and left (cdr left))
        (jump-history:push! (cadr left) (cddr left))
        (jump-history:push! target (views:point view)))
    (views:set-point! view position)
    (parameterize ([jump-history:place-ranges ranges])
      (jump-history:after-jump view))
    view))

(define (show-locus list-buffer target position ranges)
  (%check-locus 'next-error:show-locus list-buffer target position ranges)
  (let ([view (layout:display-buffer target layout:display-in-other-view)])
    (set! %last list-buffer)
    (views:set-point! view position)
    (pulse:highlight! view ranges)
    view))

(commands:define-command (next-error [argument (commands:prefix-argument)])
  "Moves to the next locus of the last list used, and shows it; with a number, that many; with C-u alone, the first."
  (if (pair? argument)
      (%go! 1 #t)
      (%go! (commands:prefix-number) #f)))

(commands:define-command (previous-error [n (commands:prefix-number)])
  "Moves to the previous locus of the last list used, and shows it; with a number, that many back."
  (%go! (- n) #f))

(commands:define-command (first-error [n (commands:prefix-number)])
  "Moves to the Nth locus of the last list used, counting from its first, and shows it."
  (%go! n #t))

(keys:bind! keys:global "C-x `" next-error)
(keys:bind! keys:global "M-g n" next-error)
(keys:bind! keys:global "M-g M-n" next-error)
(keys:bind! keys:global "M-g p" previous-error)
(keys:bind! keys:global "M-g M-p" previous-error)
(keys:bind! repeat-keymap "n" next-error)
(keys:bind! repeat-keymap "M-n" next-error)
(keys:bind! repeat-keymap "p" previous-error)
(keys:bind! repeat-keymap "M-p" previous-error)
(tables:set! keys:repeat-keymaps repeat-keymap)
