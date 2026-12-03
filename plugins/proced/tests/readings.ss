(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (system-processes) (sampler) (processes)
        (buffers) (document) (views) (layout) (modes) (options) (hooks) (echo-area) (minibuffer) (completion)
        (command-picker))

(define sleeps (map (lambda (i) (proced-test:start-sleep!)) (iota 4)))

(proced-test:only-ours!)

(options:set! proced:sort (list proced:pid) proced:descending? #f)

(define (local option) (buffers:with-buffer (proced-test:buffer) (option)))

(define (iota-from from n) (map (lambda (i) (+ from i)) (iota n)))

(define (string-index s part)
  (let loop ([i 0])
    (cond
      [(> (+ i (string-length part)) (string-length s)) #f]
      [(string=? part (substring s i (+ i (string-length part)))) i]
      [else (loop (+ i 1))])))

(test "the first reading after the source starts gives no row a %CPU, shown as ?; the next gives each one"
  (proced-test:open!)
  (proced-test:wait-for-rows 4)
  (check (for-all (lambda (line) (not (proced-test:cell-text line 'proced:cpu))) '(1 2 3 4)))
  (let* ([header (proced-test:header-text)] [end (+ (string-index header "%CPU") 4)])
    (check (for-all (lambda (line) (string=? "   ?" (substring line (- end 4) end))) (proced-test:lines))))
  (proced-test:wait-for-rewrite)
  (check (for-all (lambda (line) (equal? "0.0" (proced-test:cell-text line 'proced:cpu))) '(1 2 3 4))))

(test "a reading taken with no region active re-sorts; point stays on its pid, attribute and offset in the cell"
  (let* ([line 2] [pid (system-processes:row-pid (proced-test:row-at-line line))])
    (views:set-point! (proced-test:view) (+ (proced-test:cell-position line 'proced:pid) 2))
    (proced-test:set-local! proced:descending? #t)
    (proced-test:wait-for-rewrite)
    (let ([now (proced-test:line-of-pid pid)])
      (check-equal? 3 now)
      (check-equal? (+ (proced-test:cell-position now 'proced:pid) 2) (views:point (proced-test:view))))
    (proced-test:set-local! proced:descending? #f)
    (proced-test:wait-for-rewrite)))

(test "a row whose process ends leaves its place to the row now on its line"
  (let* ([gone (cadr sleeps)] [line (proced-test:line-of-pid (processes:pid gone))])
    (views:set-point! (proced-test:view) (+ (proced-test:cell-position line 'proced:pid) 1))
    (processes:stop! gone)
    (test-runner:wait-until (lambda () (not (memv (processes:pid gone) (proced-test:pids)))))
    (test-user:settle)
    (check-equal? line (car (proced-test:point-line-column)))
    (proced-test:forget! gone)))

(test "while a region is active, readings update the cells but keep the rows' order and add none; after C-g the next sorts and adds"
  (let ([order (proced-test:pids)] [fresh (proced-test:start-sleep!)])
    (views:set-mark! (proced-test:view) (proced-test:line-start 1))
    (views:set-point! (proced-test:view) (+ (proced-test:line-start 3) 2))
    (proced-test:set-local! proced:descending? #t)
    (proced-test:wait-for-rewrite)
    (proced-test:wait-for-rewrite)
    (check-equal? order (proced-test:pids))
    (check-equal? (proced-test:line-start 1) (views:mark (proced-test:view)))
    (test-user:press! "C-g")
    (proced-test:wait-for-rewrite)
    (check-equal? (list-sort > (cons (processes:pid fresh) order)) (proced-test:pids))
    (proced-test:set-local! proced:descending? #f)
    (proced-test:wait-for-rewrite)))

(test "a reading a command asks for, as g's, rebuilds the list in the sort order and ends the region"
  (views:set-mark! (proced-test:view) (proced-test:line-start 1))
  (views:set-point! (proced-test:view) (+ (proced-test:line-start 2) 2))
  (proced-test:press-and-wait! "g")
  (check-equal? #f (views:mark (proced-test:view)))
  (check-equal? (list-sort < (proced-test:pids)) (proced-test:pids)))

(test "proced:toggle-auto-update turns it off and says so: the list holds still while readings go on; g takes one"
  (test-user:press! "M-x")
  (test-user:type! "proced:toggle-auto-update")
  (test-user:press! "RET")
  (check-equal? "Proced auto update disabled" (proced-test:message))
  (let ([rewrites (proced-test:rewrites)] [fresh (proced-test:start-sleep!)])
    (proced-test:wait-for-reading)
    (proced-test:wait-for-reading)
    (check-equal? rewrites (proced-test:rewrites))
    (check (not (memv (processes:pid fresh) (proced-test:pids))))
    (check (pair? (sampler:wants system-processes:source)))
    (proced-test:press-and-wait! "g")
    (test-runner:wait-until (lambda () (memv (processes:pid fresh) (proced-test:pids))))
    (check (for-all (lambda (line) (proced-test:cell-text line 'proced:cpu)) (iota-from 1 (length (proced-test:pids)))))))

(test "with a prefix, a positive number turns it on, any other off"
  (test-user:press! "C-u 1 M-x")
  (test-user:type! "proced:toggle-auto-update")
  (test-user:press! "RET")
  (check-equal? "Proced auto update enabled" (proced-test:message))
  (check (local proced:auto-update?))
  (test-user:press! "C-u - M-x")
  (test-user:type! "proced:toggle-auto-update")
  (test-user:press! "RET")
  (check-equal? "Proced auto update disabled" (proced-test:message)))

(define taken-times '())

(define (note-taken b) (set! taken-times (cons (sampler:last-time system-processes:source) taken-times)))

(hooks:add! proced:updated note-taken)

(test "a reading under way when g is pressed is not taken for it: the list takes the one after"
  (test-runner:wait-until (lambda () (not (sampler:reading? system-processes:source))))
  (let ([before (sampler:last-time system-processes:source)])
    (sampler:read-now! system-processes:source)
    (set! taken-times '())
    (views:with-view (proced-test:view) (proced:refresh))
    (test-runner:wait-until (lambda () (not (eqv? before (sampler:last-time system-processes:source)))))
    (let ([under-way (sampler:last-time system-processes:source)])
      (test-runner:wait-until (lambda () (exists (lambda (t) (and t (> t under-way))) taken-times)))
      (check (not (memv under-way taken-times))))))

(test "g run as a reading arrives, after its rows were read, is not given that reading: the list takes the one after"
  (let ([delivered #f])
    (define (refresh-at-delivery)
      (hooks:remove! system-processes:updated refresh-at-delivery)
      (set! delivered (sampler:last-time system-processes:source))
      (views:with-view (proced-test:view) (proced:refresh)))
    (test-runner:wait-until (lambda () (not (sampler:reading? system-processes:source))))
    (set! taken-times '())
    (hooks:add! system-processes:updated refresh-at-delivery 1)
    (sampler:read-now! system-processes:source)
    (test-runner:wait-until (lambda () (pair? taken-times)))
    (check (> (car taken-times) delivered))))

(test "a list hidden and shown again keeps its rates through the job's first reading, which has none, and takes the next"
  (test-user:press! "q")
  (test-runner:wait-until (lambda () (null? (sampler:wants system-processes:source))))
  (let ([text (proced-test:lines)])
    (set! taken-times '())
    (proced-test:open!)
    (proced-test:wait-for-reading)
    (check-equal? text (proced-test:lines))
    (proced-test:wait-for-rewrite)
    (check (for-all (lambda (line) (proced-test:cell-text line 'proced:cpu)) (iota-from 1 (length (proced-test:pids)))))))
