#!tuna
(import (tuna) (test-runner) (test-user) (proced) (system-processes) (processes) (sampler) (buffers) (document)
        (views) (layout) (hooks) (options))

;; The list shows only the processes a test starts, so its rows do not
;; depend on what else runs on the machine. A process's pid is known
;; once it has started.
(define %ours '())

(define (ours) (map processes:pid %ours))

(define (%ours? row) (and (memv (system-processes:row-pid row) (ours)) #t))

(define (ignore-output bytes end) (void))

(define (%started! p)
  (set! %ours (append %ours (list p)))
  (test-runner:wait-until (lambda () (processes:pid p)))
  p)

(define (start-sleep!) (%started! (processes:start "sleep" '("600") ignore-output)))

(define (start-busy!) (%started! (processes:start "sh" '("-c" "exec yes > /dev/null") ignore-output)))

(define (forget! p) (set! %ours (remq p %ours)))

(define (only-ours!)
  (options:set! proced:filters (cons (cons "ours" %ours?) (proced:filters)))
  (options:set! proced:filter %ours?))

(define %rewrites 0)

(define (%count-rewrite b) (set! %rewrites (+ %rewrites 1)))

(define (rewrites) %rewrites)

(define (buffer) (buffers:find "*Proced*"))

(define (view) (layout:selected-view))

(define (lines)
  (let* ([b (buffer)] [doc (buffers:document b)] [text (buffers:text-between doc 0 (document:length doc))])
    (let loop ([cs (string->list text)] [line '()] [acc '()])
      (cond
        [(null? cs) (reverse (if (null? line) acc (cons (list->string (reverse line)) acc)))]
        [(char=? (car cs) #\newline) (loop (cdr cs) '() (cons (list->string (reverse line)) acc))]
        [else (loop (cdr cs) (cons (car cs) line) acc)]))))

(define (pids)
  (map (lambda (row) (system-processes:row-pid row))
       (let ([b (buffer)])
         (let ([n (length (lines))])
           (let loop ([i 0] [acc '()])
             (if (= i n)
                 (reverse acc)
                 (let ([row (row-at-line (+ i 1))]) (loop (+ i 1) (if row (cons row acc) acc)))))))))

(define (row-at-line line)
  (let* ([b (buffer)] [doc (buffers:document b)]
         [start (if (= line 1) 1 (document:line-start doc line))]
         [spans (buffers:spans (buffers:layer b proced:cells) start (min (document:length doc) (+ start 1000)))])
    (let ([s (find (lambda (s) (= line (document:line doc (car s)))) spans)])
      (and s (system-processes:row (cdr (assq 'proced-pid (caddr s))))))))

(define (%cell line name)
  (let* ([b (buffer)] [doc (buffers:document b)]
         [start (if (= line 1) 1 (document:line-start doc line))]
         [spans (buffers:spans (buffers:layer b proced:cells) start (min (document:length doc) (+ start 1000)))])
    (find (lambda (s) (and (= line (document:line doc (car s))) (eq? name (cdr (assq 'proced-attribute (caddr s))))))
          spans)))

(define (cell-text line name)
  (let ([s (%cell line name)])
    (and s (buffers:text-between (buffers:document (buffer)) (car s) (cadr s)))))

(define (cell-position line name)
  (let ([s (%cell line name)]) (and s (car s))))

(define (cell-title line name)
  (let ([s (%cell line name)]) (and s (let ([t (assq 'title (caddr s))]) (and t (cdr t))))))

;; Commands set the list's options as the user, whose values rank above
;; a test module's, so a test sets them as the user too.
(define (set-local! option value)
  (call-as-owner '(repl) (lambda () (buffers:with-buffer (buffer) (options:set-local! option value)))))

(define (line-of-pid pid)
  (let loop ([i 1] [ls (lines)])
    (cond
      [(null? ls) #f]
      [(let ([row (row-at-line i)]) (and row (= pid (system-processes:row-pid row)))) i]
      [else (loop (+ i 1) (cdr ls))])))

(define (line-start line)
  (let ([doc (buffers:document (buffer))]) (if (= line 1) 1 (document:line-start doc line))))

(define (point-line-column)
  (let* ([doc (buffers:document (buffer))] [p (views:point (view))] [line (document:line doc p)])
    (list line (- p (line-start line)))))

(define (wait-for-rows n)
  (test-runner:wait-until (lambda () (and (buffer) (= n (length (pids))))))
  (test-user:settle))

;; The reading may come while the keys are handled, so the count is
;; taken before them.
(define (press-and-wait! keys)
  (let ([before %rewrites])
    (test-user:press! keys)
    (test-runner:wait-until (lambda () (> %rewrites before)))
    (test-user:settle)))

(define (wait-for-rewrite)
  (let ([before %rewrites])
    (test-runner:wait-until (lambda () (> %rewrites before)))
    (test-user:settle)))

(define (wait-for-reading)
  (let ([before (sampler:last-time system-processes:source)])
    (test-runner:wait-until (lambda () (not (eqv? before (sampler:last-time system-processes:source)))))
    (test-user:settle)))

(define (open!)
  (test-user:press! "M-x")
  (test-user:type! "proced:show")
  (test-user:press! "RET")
  (test-user:settle))

(define (header-text)
  (test-user:settle)
  (let ([lines (test-user:elements (test-user:screen) "header-line")])
    (and (pair? lines) (test-user:element-text (car lines)))))

(define (message)
  (test-user:settle)
  (let ([m (test-user:elements (test-user:screen) "echo-area-message")])
    (and (pair? m) (test-user:element-text (car m)))))

(hooks:add! proced:updated %count-rewrite)
