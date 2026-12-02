(import (tuna) (test-runner) (options) (downloads) (downloads-test))

(downloads-test:launched!)
(downloads-test:define-tool! "1")
(options:set! downloads:when-missing (downloads:missing always))
(putenv "PATH" (string-append (downloads-test:base) "/stalling-curl:" (getenv "PATH")))

(spawn-task (lambda (restore) (downloads:fetch! 'test:tool)))

(define part (string-append (downloads-test:version-folder 'test:tool "1") ".part"))

;; The file's end quits Tuna, with curl still running.
(test-runner:wait-until (lambda () (and (file-exists? part) (string=? "partial" (downloads-test:read-file part)))))
