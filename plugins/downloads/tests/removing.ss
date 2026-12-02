(import (tuna) (test) (test-runner) (options) (tables) (downloads) (downloads-test))

(define home (getenv "HOME"))
(define held (string-append home "/held"))
(define stop (string-append home "/stop"))

(define model (downloads-test:fixture "model.bin"))
(downloads-test:write-file! model "the model")

(define (define-model! version)
  (tables:set! downloads:artifacts 'test:model
    (downloads:artifact "the test model" version [any (downloads-test:file-entry model "model.bin")])))

(define-model! "1")

(test "a version another Tuna uses is neither removed nor removed as unused, until that Tuna exits"
  (let ([folder (downloads-test:version-folder 'test:model "1")])
    (downloads-test:write-file! (string-append folder "/model.bin") "the model")
    (downloads-test:write-file! (string-append folder ".built") "")
    (let ([holder (spawn-task (lambda (restore)
                                (call-with-values (lambda () (test-runner:run-file "removing/holder.ss" (string-append home "/children/holder"))) list)))])
      (test-runner:wait-until (lambda () (file-exists? held)))
      (downloads:remove 'test:model)
      (check-equal? '("The test model 1 is in use by a running Tuna") (downloads-test:take-told!))
      (define-model! "2")
      (downloads:remove-unused)
      (check-equal? '("Removed 0 unused downloads, 0 MB") (downloads-test:take-told!))
      (check (file-exists? folder))
      (downloads-test:write-file! stop "")
      (check-equal? '(0 "") (test-runner:join holder))
      (downloads:remove-unused)
      (check-equal? '("Removed 1 unused download, 0 MB") (downloads-test:take-told!))
      (check-equal? #f (file-exists? folder)))))
