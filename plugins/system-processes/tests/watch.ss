(import (tuna) (test) (test-runner) (hooks) (options) (sampler) (metrics) (system-processes) (sampler-test))

(define (fixture name)
  (string-append (test-runner:plugins-folder) "/system-processes/tests/lib/system-processes-test/fixtures/"
                 name))

(define link (string-append (getenv "HOME") "/proc"))

(sampler-test:point! link (fixture "proc-a"))
(options:set! system-processes:proc-root link)

(define (labels-of pid) (let ([r (system-processes:row pid)]) (list pid (system-processes:row-boot-start r))))

(define (points m labels) (map cdr (metrics:points m labels)))

(define viewer '(viewer system-processes-test))

(define (as-viewer thunk) (call-as-owner viewer thunk))

(test "a watch records nothing and reads nothing by itself"
  (check-equal? #f (sampler:interval system-processes:source))
  (check-raises assertion-violation? (system-processes:watch 'row))
  (check-equal? '() (metrics:label-sets system-processes:rss)))

(test "a watched process's metrics take a point at each reading with it, labelled by its pid and boot start"
  (sampler-test:wanting system-processes:source 3600
    (lambda ()
      (as-viewer (lambda () (system-processes:watch (system-processes:row 4242))))
      (sampler-test:point! link (fixture "proc-b"))
      (sampler-test:reading! system-processes:source)
      (let ([labels (labels-of 4242)])
        (check-equal? '(pid boot-start) (metrics:label-names system-processes:rss))
        (check-equal? (list labels) (metrics:label-sets system-processes:rss))
        (check-equal? (list (inexact (* 452 4096))) (points system-processes:rss labels))
        (check-equal? 1 (length (points system-processes:cpu-usage labels)))
        (check-equal? '(0.0) (points system-processes:io-read-rate labels))
        (check-equal? 1 (length (points system-processes:io-write-rate labels)))
        (check (not (exists (lambda (l) (equal? (car l) 1483)) (metrics:label-sets system-processes:rss))))))))

(test "a process absent from a reading gets one break in each series, and no point"
  (let ([tree (sampler-test:scratch "proc-without-4242")] [labels #f])
    (sampler-test:copy-tree! (fixture "proc-b") tree)
    (for-each (lambda (f) (delete-file (string-append tree "/4242/" f))) '("stat" "status" "cmdline" "cgroup" "io"))
    (delete-directory (string-append tree "/4242"))
    (sampler-test:point! link (fixture "proc-b"))
    (sampler-test:wanting system-processes:source 3600
      (lambda ()
        (set! labels (labels-of 4242))
        (let ([before (length (metrics:points system-processes:rss labels))]
              [breaks (lambda () (length (metrics:breaks system-processes:rss labels -inf.0 +inf.0)))])
          (let ([broken (breaks)])
            (sampler-test:point! link tree)
            (sampler-test:reading! system-processes:source)
            (sampler-test:reading! system-processes:source)
            (check-equal? before (length (metrics:points system-processes:rss labels)))
            (check-equal? (+ broken 1) (breaks))))))))

(test "two watches of one process record one point a reading; the process stops being recorded when the last is withdrawn"
  (sampler-test:point! link (fixture "proc-b"))
  (sampler-test:wanting system-processes:source 3600
    (lambda ()
      (let* ([row (system-processes:row 4242)] [labels (labels-of 4242)] [count (lambda () (length (points system-processes:rss labels)))])
        (call-as-owner '(other system-processes-test) (lambda () (system-processes:watch row)))
        (as-viewer (lambda () (system-processes:watch row) (system-processes:watch row)))
        (let ([before (count)])
          (sampler-test:reading! system-processes:source)
          (check-equal? (+ before 1) (count)))
        (as-viewer (lambda () (system-processes:unwatch row)))
        (let ([before (count)])
          (sampler-test:reading! system-processes:source)
          (check-equal? (+ before 1) (count)))
        (call-as-owner '(other system-processes-test) (lambda () (system-processes:unwatch row) (system-processes:unwatch row)))
        (let ([before (count)])
          (sampler-test:reading! system-processes:source)
          (check-equal? before (count)))))))

(test "watch and unwatch take a row, on the main thread"
  (check-raises assertion-violation? (system-processes:unwatch 4242))
  (let ([raised #f])
    (sampler-test:wanting system-processes:source 3600
      (lambda ()
        (let ([row (system-processes:row 4242)])
          (join-task
            (fork-task
              (lambda (restore) (guard (c [(message-condition? c) (set! raised (condition-message c))]) (system-processes:watch row))))))))
    (check-equal? "not on the main thread" raised)))

(options:unset! system-processes:proc-root)
