(import (tuna) (test) (timers) (projects) (projects-test trees) (projects-test fake-git))

(projects-test/trees:make!)
(projects-test/fake-git:use! "git version 2.34.1")

(test "stopping a listing while git's version is asked stops it all"
  (let ([deliveries 0])
    ((projects:list-files (projects:find (projects-test/trees:path "src/lib")) (lambda (files) (set! deliveries (+ deliveries 1)))))
    (timers:sleep 0.5)
    (check-equal? 0 deliveries)
    (check-equal? '() (remove "version" (projects-test/fake-git:calls)))))
