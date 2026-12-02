(import (tuna) (test) (test-runner) (options) (tables) (downloads) (downloads-test))

(define home (getenv "HOME"))

(define (prefix? p text) (and (fx>= (string-length text) (string-length p)) (string=? p (substring text 0 (string-length p)))))

(define (executable? path) (not (fx= 0 (fxand (get-mode path) #o100))))
(define shown-folder "~/.cache/tuna/downloads/")

(downloads-test:make-tool-archive!)
(downloads-test:define-tool! "1")

(define tool-file (string-append (downloads-test:version-folder 'test:tool "1") "/bin/tool"))
(define tool-question
  (format "Download the test tool 1 from ~a (0 MB, 0 MB on disk) into ~a? " (downloads-test:address (downloads-test:tool-archive)) shown-folder))

(test "an archive not on disk is asked about, fetched, checked and unpacked; fetch! returns the file inside it, and the archive is deleted"
  (check-equal? #f (downloads:path 'test:tool))
  (downloads-test:answer! #t)
  (check-equal? tool-file (downloads-test:fetch 'test:tool))
  (check-equal? (list tool-question) (downloads-test:take-asked!))
  (check-equal? '("Downloading the test tool 1…" "Downloaded the test tool 1") (downloads-test:take-told!))
  (check-equal? "#!/bin/sh\necho tool\n" (downloads-test:read-file tool-file))
  (check-equal? "notes\n" (downloads-test:read-file (string-append (downloads-test:version-folder 'test:tool "1") "/share/notes.txt")))
  (check-equal? #f (file-exists? (string-append (downloads-test:version-folder 'test:tool "1") ".part")))
  (check (file-exists? (string-append (downloads-test:version-folder 'test:tool "1") ".built"))))

(test "a version on disk is returned by path and fetch!, asking and telling nothing"
  (check-equal? tool-file (downloads:path 'test:tool))
  (check-equal? tool-file (downloads-test:fetch 'test:tool))
  (check-equal? '(() ()) (list (downloads-test:take-asked!) (downloads-test:take-told!))))

(define model (downloads-test:fixture "model.bin"))
(downloads-test:write-file! model "the model")

(define (define-model! version path)
  (tables:set! downloads:artifacts 'test:model
    (downloads:artifact "the test model" version [any (downloads-test:file-entry path "model.bin")])))

(define-model! "1" model)

(define model-folder (downloads-test:version-folder 'test:model "1"))
(define model-file (string-append model-folder "/model.bin"))
(define model-part (string-append model-folder ".part"))
(define model-question
  (format "Download the test model 1 from ~a (0 MB) into ~a? " (downloads-test:address model) shown-folder))

(test "a no raises refused, and the next fetch! asks again"
  (downloads-test:answer! #f)
  (check-equal? (list (downloads:reason refused) "the test model was not downloaded") (downloads-test:fetch 'test:model))
  (check-equal? (list (downloads:reason refused) "the test model was not downloaded") (downloads-test:fetch 'test:model))
  (check-equal? (list model-question model-question) (downloads-test:take-asked!))
  (check-equal? '() (downloads-test:take-told!))
  (check-equal? #f (file-exists? model-folder)))

(test "a quit at the question declines the download, as a no does"
  (downloads-test:answer! 'quit)
  (check-equal? (list (downloads:reason refused) "the test model was not downloaded") (downloads-test:fetch 'test:model))
  (check-equal? (list model-question) (downloads-test:take-asked!))
  (downloads-test:answer! #f))

(test "with when-missing never, fetch! raises never and asks nothing"
  (options:set! downloads:when-missing (downloads:missing never))
  (check-equal? (list (downloads:reason never) "the test model is not downloaded; downloads:fetch fetches it")
    (downloads-test:fetch 'test:model))
  (check-equal? '(() ()) (list (downloads-test:take-asked!) (downloads-test:take-told!)))
  (options:unset! downloads:when-missing))

(test "without curl, sha256sum, or tar for an archive, on the PATH, fetch! raises no-tool, naming the program, and asks nothing"
  (let ([curl-only (downloads-test:path-of! "curl-only" '("curl"))]
        [no-tar (downloads-test:path-of! "no-tar" '("curl" "sha256sum"))])
    (check-equal? (list (downloads:reason no-tool) "Downloading the test model needs curl, which is not on the PATH")
      (downloads-test:with-path (string-append home "/nowhere") (lambda () (downloads-test:fetch 'test:model))))
    (check-equal? (list (downloads:reason no-tool) "Downloading the test model needs sha256sum, which is not on the PATH")
      (downloads-test:with-path curl-only (lambda () (downloads-test:fetch 'test:model))))
    (downloads-test:define-tool! "2")
    (check-equal? (list (downloads:reason no-tool) "Downloading the test tool needs tar, which is not on the PATH")
      (downloads-test:with-path no-tar (lambda () (downloads-test:fetch 'test:tool))))
    (downloads-test:define-tool! "1")
    (check-equal? '(() ()) (list (downloads-test:take-asked!) (downloads-test:take-told!)))))

(test "a download whose SHA-256 is wrong deletes its partial and raises wrong-hash, naming the log, which shows the check"
  (tables:set! downloads:artifacts 'test:model
    (downloads:artifact "the test model" "1"
      [any (downloads:file (downloads-test:address model) (make-string 64 #\0) (downloads-test:size model) "model.bin")]))
  (options:set! downloads:when-missing (downloads:missing always))
  (check-equal? (list (downloads:reason wrong-hash) "The download of the test model has the wrong SHA-256; see ~/.cache/tuna/downloads/test:model.log")
    (downloads-test:fetch 'test:model))
  (check-equal? #f (file-exists? model-part))
  (check-equal? #f (file-exists? model-folder))
  (check (let ([log (downloads-test:read-file (string-append (downloads-test:downloads-folder) "/test:model.log"))])
           (and (string? log) (fx> (string-length log) 0))))
  (downloads-test:take-told!))

(test "a failed download raises failed with the last line of curl's error, and keeps its partial"
  (define-model! "1" model)
  (tables:set! downloads:artifacts 'test:model
    (downloads:artifact "the test model" "1"
      [any (downloads:file (downloads-test:address (string-append home "/nothing")) (downloads-test:sha256 model) 9 "model.bin")]))
  (downloads-test:write-file! model-part "the mo")
  (let ([outcome (downloads-test:fetch 'test:model)])
    (check-equal? (downloads:reason failed) (car outcome))
    (check (prefix? "Downloading the test model failed: curl: (37) " (cadr outcome))))
  (check-equal? "the mo" (downloads-test:read-file model-part))
  (downloads-test:take-told!))

(test "the next fetch resumes a partial download, taking only the rest"
  (let ([source (downloads-test:fixture "resumed.bin")])
    (downloads-test:write-file! source "XXXXXXdel")
    (tables:set! downloads:artifacts 'test:model
      (downloads:artifact "the test model" "1"
        [any (downloads:file (downloads-test:address source)
               (let ([whole (downloads-test:fixture "whole.bin")])
                 (downloads-test:write-file! whole "the model")
                 (downloads-test:sha256 whole))
               9 "model.bin")]))
    (check-equal? model-file (downloads-test:fetch 'test:model))
    (check-equal? "the model" (downloads-test:read-file model-file))
    (check-equal? #f (file-exists? model-part))
    (check-equal? '("Downloading the test model 1…" "Downloaded the test model 1") (downloads-test:take-told!))))

(test "a partial download already whole is taken as done"
  (define-model! "2" model)
  (downloads-test:write-file! (string-append (downloads-test:version-folder 'test:model "2") ".part") "the model")
  (check-equal? (string-append (downloads-test:version-folder 'test:model "2") "/model.bin") (downloads-test:fetch 'test:model))
  (check-equal? "the model" (downloads-test:read-file (string-append (downloads-test:version-folder 'test:model "2") "/model.bin")))
  (downloads-test:take-told!))

(test "a fetch deletes the artifact's other versions and their partials, but not those this Tuna holds"
  (define-model! "3" model)
  (downloads-test:write-file! (string-append (downloads-test:version-folder 'test:model "0") "/model.bin") "old model")
  (downloads-test:write-file! (string-append (downloads-test:version-folder 'test:model "0") ".built") "")
  (downloads-test:write-file! (string-append (downloads-test:version-folder 'test:model "old") ".part") "partial")
  (downloads-test:fetch 'test:model)
  (check-equal? '("1" "1.built" "2" "2.built" "3" "3.built")
    (list-sort string<? (remp (lambda (entry) (string=? (path-extension entry) "lock")) (directory-list (path-parent model-folder)))))
  (downloads-test:take-told!)
  (downloads-test:define-tool! "2")
  (options:unset! downloads:when-missing)
  (downloads-test:answer! #t)
  (downloads-test:fetch 'test:tool)
  (check-equal? (list (format "Update the test tool to 2 from ~a (0 MB, 0 MB on disk) into ~a? "
                        (downloads-test:address (downloads-test:tool-archive)) shown-folder))
    (downloads-test:take-asked!))
  (check (file-exists? tool-file))
  (downloads-test:take-told!))

(test "two callers in this Tuna share one question and one download, telling nothing more while the question is open, and a cancel of one ends only its own wait"
  (define-model! "4" model)
  (downloads-test:answer! 'wait)
  (let* ([first (spawn-task (lambda (restore) (downloads-test:fetch 'test:model)))]
         [second (spawn-task (lambda (restore) (downloads-test:fetch 'test:model)))]
         [third (spawn-task (lambda (restore) (downloads-test:fetch 'test:model)))])
    (downloads-test:wait-asked 1)
    (test-runner:wait-for-batch)
    (cancel-task second 'stopped-session)
    (let-values ([(how detail) (join-task second)])
      (check-equal? '(cancelled stopped-session) (list how detail)))
    (downloads-test:resume-asked! #t)
    (let ([file (string-append (downloads-test:version-folder 'test:model "4") "/model.bin")])
      (check-equal? (list file file) (map test-runner:join (list first third))))
    (check-equal? 1 (length (downloads-test:take-asked!)))
    (check-equal? '("Downloading the test model 4…" "Downloaded the test model 4") (downloads-test:take-told!))
    (downloads-test:answer! #t)))

(test "a caller that joins a download past its question is told that it is still downloading"
  (define-model! "5" model)
  (let* ([gate (string-append home "/gate")] [log (string-append home "/gated.log")]
         [bin (downloads-test:gated-curl! (string-append home "/gated-curl") gate log)]
         [before (getenv "PATH")])
    (putenv "PATH" (string-append bin ":" before))
    (let ([first (spawn-task (lambda (restore) (downloads-test:fetch 'test:model)))])
      (test-runner:wait-until (lambda () (file-exists? log)))
      (let ([second (spawn-task (lambda (restore) (downloads-test:fetch 'test:model)))])
        (test-runner:wait-for-batch)
        (check-equal? '("Downloading the test model 5…" "The test model 5 is still downloading") (downloads-test:take-told!))
        (downloads-test:write-file! gate "")
        (let ([file (string-append (downloads-test:version-folder 'test:model "5") "/model.bin")])
          (check-equal? (list file file) (map test-runner:join (list first second))))))
    (putenv "PATH" before)
    (check-equal? '("Downloaded the test model 5") (downloads-test:take-told!))
    (check-equal? "start\n" (downloads-test:read-file log))
    (check-equal? 1 (length (downloads-test:take-asked!)))))

(test "an artifact whose program is on the PATH gives that program, asking, fetching and holding nothing; path never looks at the PATH"
  (let ([bin (string-append home "/programs")])
    (downloads-test:write-file! (string-append bin "/test-program") "#!/bin/sh\n")
    (chmod (string-append bin "/test-program") #o755)
    (tables:set! downloads:artifacts 'test:program
      (downloads:artifact "the test program" "1" [program "test-program"] [any (downloads-test:file-entry model "test-program")]))
    (check-equal? (string-append bin "/test-program")
      (downloads-test:with-path (string-append bin ":" (getenv "PATH")) (lambda () (downloads-test:fetch 'test:program))))
    (check-equal? #f (downloads-test:with-path (string-append bin ":" (getenv "PATH")) (lambda () (downloads:path 'test:program))))
    (check-equal? '(() ()) (list (downloads-test:take-asked!) (downloads-test:take-told!)))))

(test "a file kept for an artifact with a program clause is executable"
  (let ([file (downloads-test:fetch 'test:program)])
    (check-equal? (string-append (downloads-test:version-folder 'test:program "1") "/test-program") file)
    (check-equal? "the model" (downloads-test:read-file file))
    (check (executable? file)))
  (check-equal? #f (executable? model-file))
  (downloads-test:take-asked!)
  (downloads-test:take-told!))

(test "an artifact with no entry for this machine's platform raises no-platform, asking nothing"
  (tables:set! downloads:artifacts 'test:elsewhere
    (downloads:artifact "the test program" "1"
      [linux-aarch64 (downloads-test:file-entry model "x")]))
  (tables:set! downloads:artifacts 'test:here
    (downloads:artifact "the test program" "1" [linux-x86_64 (downloads-test:file-entry model "x")]))
  (let ([other (if (eq? (downloads:platform) 'linux-x86_64) 'test:elsewhere 'test:here)])
    (check-equal? (list (downloads:reason no-platform) (format "the test program has no download for ~a" (downloads:platform)))
      (downloads-test:fetch other))
    (check-equal? #f (downloads:path other)))
  (check-equal? '() (downloads-test:take-asked!)))

(define (syntax-error? message)
  (lambda (c) (and (syntax-violation? c) (string=? message (condition-message c)))))

(test "an unknown clause or a clause given twice is a syntax error"
  (check-raises (syntax-error? "unknown clause") (load-module! '(downloads-test bad-platform)))
  (check-raises (syntax-error? "clause given twice") (load-module! '(downloads-test platform-twice))))

(test "a version or a name that is empty, holds a /, or starts with a . is refused"
  (for-each
    (lambda (version)
      (check-raises (test-runner:raised-with 'downloads:artifact "not a version: empty, holding a /, or starting with .")
        (downloads:artifact "the test model" version [any (downloads-test:file-entry model "model.bin")])))
    '("" ".." "." "a/b" ".hidden"))
  (for-each
    (lambda (name)
      (tables:set! downloads:artifacts name (downloads:artifact "the test model" "1" [any (downloads-test:file-entry model "model.bin")]))
      (check-raises (test-runner:raised-with 'downloads:fetch! "not an artifact's name in downloads:artifacts")
        (downloads:fetch! name))
      (check-raises (test-runner:raised-with 'downloads:path "not an artifact's name in downloads:artifacts")
        (downloads:path name)))
    '(.. |a/b| |.hidden|))
  (check-raises (test-runner:raised-with 'downloads:file "not a file name") (downloads-test:file-entry model "../x")))

(test "the title, version and program of an artifact are read by name"
  (check-equal? '("the test program" "1" "test-program")
    (list (downloads:artifact-title 'test:program) (downloads:artifact-version 'test:program) (downloads:artifact-program 'test:program)))
  (check-equal? #f (downloads:artifact-program 'test:model))
  (check-raises (test-runner:raised-with 'downloads:artifact-title "not an artifact's name in downloads:artifacts")
    (downloads:artifact-title 'test:none)))
