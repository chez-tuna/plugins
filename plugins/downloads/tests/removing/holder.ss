(import (tuna) (test-runner) (tables) (downloads) (downloads-test))

(downloads-test:launched!)
(tables:set! downloads:artifacts 'test:model
  (downloads:artifact "the test model" "1" [any (downloads-test:file-entry (downloads-test:fixture "model.bin") "model.bin")]))

(unless (downloads:path 'test:model)
  (error 'holder "the test model is not on disk"))

(downloads-test:write-file! (string-append (downloads-test:base) "/held") "")

(test-runner:wait-until (lambda () (file-exists? (string-append (downloads-test:base) "/stop"))))
