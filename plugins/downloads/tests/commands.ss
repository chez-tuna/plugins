(import (tuna) (test) (test-runner) (options) (tables) (commands) (ask) (downloads) (downloads-test))

(define home (getenv "HOME"))

(downloads-test:make-tool-archive!)
(downloads-test:define-tool! "1")

(define model (downloads-test:fixture "model.bin"))
(downloads-test:write-file! model "the model")
(tables:set! downloads:artifacts 'test:model
  (downloads:artifact "the test model" "1" [any (downloads-test:file-entry model "model.bin")]))

(options:set! downloads:when-missing (downloads:missing never))

(define offered #f)
(define picked #f)

(options:set! ask:choice-reader
  (lambda (question choices)
    (set! offered (list question (map (lambda (c) (list (vector-ref c 0) (vector-ref c 2))) choices)))
    picked))

(define (version-on-disk! name version files)
  (for-each (lambda (file) (downloads-test:write-file! (string-append (downloads-test:version-folder name version) "/" (car file)) (cdr file)))
            files)
  (downloads-test:write-file! (string-append (downloads-test:version-folder name version) ".built") ""))

(test "interactively, fetch asks among every artifact, annotated with its version and what it would fetch, and fetches without asking, whatever when-missing says"
  (set! picked 'test:model)
  (commands:run downloads:fetch)
  (check-equal? '("Download the artifact: " (("test:tool" "1, 0 MB to fetch") ("test:model" "1, 0 MB to fetch"))) offered)
  (check-equal? '() (downloads-test:take-asked!))
  (check-equal? '("Downloading the test model 1…" "Downloaded the test model 1") (downloads-test:take-told!))
  (check (file-exists? (string-append (downloads-test:version-folder 'test:model "1") "/model.bin"))))

(test "fetch with the version on disk tells so and fetches nothing, and its choice is annotated on disk"
  (downloads:fetch 'test:model #f)
  (check-equal? '("The test model 1 is downloaded") (downloads-test:take-told!))
  (set! picked 'test:model)
  (commands:run downloads:fetch)
  (check-equal? '("Download the artifact: " (("test:tool" "1, 0 MB to fetch") ("test:model" "1, on disk"))) offered)
  (downloads-test:take-told!))

(test "fetch with a prefix argument removes the version and fetches it again, unless a running Tuna uses it"
  (version-on-disk! 'test:tool "1" '(("bin/tool" . "damaged")))
  (downloads:fetch 'test:tool '(4))
  (check-equal? '("Downloading the test tool 1…" "Downloaded the test tool 1") (downloads-test:take-told!))
  (check-equal? "#!/bin/sh\necho tool\n" (downloads-test:read-file (string-append (downloads-test:version-folder 'test:tool "1") "/bin/tool")))
  (downloads:fetch 'test:tool '(4))
  (check-equal? '("The test tool 1 is in use by a running Tuna") (downloads-test:take-told!)))

(tables:set! downloads:artifacts 'test:other
  (downloads:artifact "the other test model" "1" [any (downloads-test:file-entry model "model.bin")]))

(test "remove deletes a version no running Tuna uses, and says when one is in use or not downloaded; interactively it asks among the artifacts on disk"
  (version-on-disk! 'test:other "1" '(("model.bin" . "the model")))
  (set! picked 'test:other)
  (commands:run downloads:remove)
  (check-equal? '("Remove the artifact: " (("test:tool" "1, on disk") ("test:model" "1, on disk") ("test:other" "1, on disk"))) offered)
  (check-equal? '("Removed the other test model 1") (downloads-test:take-told!))
  (check-equal? #f (file-exists? (downloads-test:version-folder 'test:other "1")))
  (downloads:remove 'test:other)
  (check-equal? '("The other test model 1 is not downloaded") (downloads-test:take-told!))
  (downloads:remove 'test:model)
  (check-equal? '("The test model 1 is in use by a running Tuna") (downloads-test:take-told!))
  (check (file-exists? (downloads-test:version-folder 'test:model "1"))))

(test "remove-unused deletes every version no artifact names and no running Tuna uses, with its partial, and tells how many and how big"
  (version-on-disk! 'test:gone "1" (list (cons "big" (make-string 2000000 #\a))))
  (version-on-disk! 'test:other "0" '(("model.bin" . "old")))
  (downloads-test:write-file! (string-append (downloads-test:version-folder 'test:model "9") ".part") (make-string 1000000 #\a))
  (tables:set! downloads:artifacts 'test:tool
    (downloads:artifact "the test tool" "2" [any (downloads-test:file-entry model "tool")]))
  (downloads:remove-unused)
  (check-equal? '("Removed 3 unused downloads, 3 MB") (downloads-test:take-told!))
  (check-equal? #f (file-exists? (downloads-test:version-folder 'test:gone "1")))
  (check-equal? #f (file-exists? (downloads-test:version-folder 'test:other "0")))
  (check-equal? #f (file-exists? (string-append (downloads-test:version-folder 'test:model "9") ".part")))
  (check (file-exists? (downloads-test:version-folder 'test:model "1")))
  (check (file-exists? (string-append (downloads-test:version-folder 'test:tool "1") "/bin/tool")))
  (downloads:remove-unused)
  (check-equal? '("Removed 0 unused downloads, 0 MB") (downloads-test:take-told!)))

(test "fetch tells a failure as a sentence, starting with a capital"
  (tables:set! downloads:artifacts 'test:elsewhere
    (downloads:artifact "the test program" "1"
      [linux-aarch64 (downloads-test:file-entry model "x")]))
  (tables:set! downloads:artifacts 'test:here
    (downloads:artifact "the test program" "1" [linux-x86_64 (downloads-test:file-entry model "x")]))
  (downloads:fetch (if (eq? (downloads:platform) 'linux-x86_64) 'test:elsewhere 'test:here) #f)
  (check-equal? (list (format "The test program has no download for ~a" (downloads:platform))) (downloads-test:take-told!)))
