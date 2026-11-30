#!tuna
(import (views) (buffers) (files) (modes) (commands) (ask) (hooks) (options) (saved) (plain-data))

(define (%default-category buffer)
  (let ([path (files:path buffer)] [name (buffers:name buffer)])
    (cond
      [path (list 'file path)]
      [(buffers:internal-name? name) #f]
      [else (list 'buffer name)])))

(options:define-option category %default-category procedure?
  "A procedure of a buffer that returns its category, plain data that buffers sharing a kept text scale share, or #f for a buffer whose scale is not kept.")

(options:define-option limit 100 (lambda (v) (or (not v) (and (fixnum? v) (fx>= v 0))))
  "How many categories' text scales persist-text-scale keeps, the most recently changed; #f keeps every one.")

(options:define-option fallback-to-previous? #t boolean?
  "Whether a buffer whose category has no kept text scale takes the last scale a text-scale command set, the first time it gets its major mode.")

(saved:define-saved scales '()
  (lambda (v)
    (and (list? v)
         (for-all (lambda (e) (and (pair? e) (plain-data:plain-data? (car e)) (or (not (cdr e)) (fixnum? (cdr e))))) v))))

(saved:define-saved last-scale #f (lambda (v) (or (not v) (fixnum? v))))

;; Local, as the package's own mark is, so a buffer whose major mode
;; changes is checked again and may take the fallback again.
(options:define-option %checked? #f boolean? #f)

(define (%category-of buffer)
  (let ([c ((category) buffer)])
    (unless (or (not c) (plain-data:plain-data? c))
      (assertion-violation 'persist-text-scale:category "not plain data or #f" c))
    c))

;; A reset is kept as #f, so the fallback does not undo it.
(define (%keep! c steps)
  (let* ([kept (cons (cons c steps) (remp (lambda (e) (equal? (car e) c)) (scales)))]
         [n (limit)])
    (let ([now (if (and n (> (length kept) n)) (list-head kept n) kept)])
      (unless (equal? now (scales))
        (saved:set! scales now)))))

(define (%own-scale buffer)
  (buffers:with-buffer buffer (and (options:local? views:text-scale) (views:text-scale))))

(define (%adjusted! buffer)
  (let ([c (%category-of buffer)] [steps (%own-scale buffer)])
    (saved:set! last-scale steps)
    (when c
      (%keep! c steps)
      (for-each (lambda (b)
                  (when (and (not (eq? b buffer)) (equal? (%category-of b) c))
                    (views:set-text-scale! b steps)))
                (buffers:all)))))

(define (%restore! buffer)
  (let* ([c (%category-of buffer)] [kept (and c (assoc c (scales)))]
         [first? (not (buffers:with-buffer buffer (%checked?)))])
    (buffers:with-buffer buffer (options:set-local! %checked? #t))
    (when c
      (cond
        [kept
         (unless (eqv? (cdr kept) (%own-scale buffer)) (views:set-text-scale! buffer (cdr kept)))
         ;; Restoring counts as a use, so a buffer opened often is not
         ;; pushed out by new ones the fallback adds.
         (%keep! c (cdr kept))]
        [(and first? (fallback-to-previous?) (last-scale))
         (views:set-text-scale! buffer (last-scale))
         (%keep! c (last-scale))]))))

(define (%path-changed! buffer old new)
  (let ([c (%category-of buffer)])
    (when c
      (%keep! c (%own-scale buffer)))))

(commands:define-command (reset [confirmed? (ask:y-or-n? "Forget the kept text scale of every buffer? ")])
  "Forgets the text scale kept for every category, after asking unless CONFIRMED? is given; the last scale a text-scale command set stays for the fallback."
  (when confirmed?
    (saved:set! scales '())
    (for-each (lambda (b) (buffers:with-buffer b (options:unset-local! %checked?))) (buffers:all))))

(hooks:add! views:text-scale-adjusted %adjusted!)
(hooks:add! modes:major-mode-changed %restore!)
(hooks:add! files:after-visit %restore!)
(hooks:add! files:after-temporary-visit %restore!)
(hooks:add! files:visited-path-changed %path-changed!)
