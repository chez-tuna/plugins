(import (tuna) (test) (test-runner) (downloads-test))

(define home (getenv "HOME"))
(define log (string-append home "/curl.log"))

(downloads-test:make-tool-archive!)

;; A download that takes three seconds, so the second Tuna's fetch would
;; start while the first's runs.
(downloads-test:logging-curl! (string-append home "/slow-curl") log 3)

(test "two Tunas fetching one artifact at once download it once, under the version's fill lock, and both get its file"
  (let ([homes (map (lambda (name) (string-append home "/children/" name)) '("one" "two"))])
    (check-equal? '((0 "") (0 ""))
      (map test-runner:join
           (map (lambda (child)
                  (spawn-task (lambda (restore) (call-with-values (lambda () (test-runner:run-file "together/fetcher.ss" child)) list))))
                homes)))
    (check-equal? "start\nend\n" (downloads-test:read-file log))
    (for-each
      (lambda (child)
        (check-equal? (string-append (downloads-test:version-folder 'test:tool "1") "/bin/tool")
          (call-with-input-file (string-append child "/result") read)))
      homes)))
