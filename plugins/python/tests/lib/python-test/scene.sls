#!tuna
(import (test-user) (layout) (views) (buffers) (document) (modes) (python))

;; Python's text holds | and @, so cursors and the mark are marked with
;; characters no case holds.
(define cursor-mark #\x2038)
(define mark-mark #\xA6)

;; A user reaches a new buffer by a command, which ends a run of commands
;; such as a repetition; C-g is one that changes nothing else.
(define (show! marked)
  (test-user:press! "C-g")
  (let loop ([cs (string->list marked)] [i 1] [acc '()] [points '()] [mark #f])
    (cond
      [(null? cs)
       (let ([b (buffers:make (buffers:free-name "case.py") (list->string (reverse acc)))]
             [v (layout:selected-view)]
             [points (reverse points)])
         (modes:set-major-mode python:mode b)
         (views:set-buffer! v b)
         (views:set-point! v (car points))
         (when mark (views:set-mark! v mark))
         (for-each (lambda (p) (views:add-cursor! v p)) (cdr points))
         (test-user:settle)
         b)]
      [(char=? (car cs) cursor-mark) (loop (cdr cs) i acc (cons i points) mark)]
      [(char=? (car cs) mark-mark) (loop (cdr cs) i acc points i)]
      [else (loop (cdr cs) (+ i 1) (cons (car cs) acc) points mark)])))

(define (shown)
  (let* ([v (layout:selected-view)] [doc (buffers:document (views:buffer v))]
         [points (map views:cursor-point (views:cursors v))])
    (let loop ([p 0] [acc '()])
      (if (= p (document:length doc))
          (apply string-append (reverse acc))
          (loop (+ p 1)
                (cons (string-append (if (memv p points) (string cursor-mark) "")
                                     (let ([t (document:token doc p)]) (if (char? t) (string t) "")))
                      acc))))))

(define (after marked keys)
  (show! marked)
  (test-user:press! keys)
  (shown))

(define (mark) (views:mark (layout:selected-view)))
