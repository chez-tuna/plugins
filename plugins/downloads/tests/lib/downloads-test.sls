#!tuna
(import (options) (tables) (ask) (processes) (test-runner) (downloads))

;; A test file another test launches has a home of its own two folders
;; below the launching test's, and shares its fixtures and downloads.
(define %base (getenv "HOME"))

(define (base) %base)

(define (launched!)
  (set! %base (path-parent (path-parent (getenv "HOME"))))
  (putenv "XDG_CACHE_HOME" (string-append %base "/.cache")))

(define (downloads-folder) (string-append (base) "/.cache/tuna/downloads"))

(define (version-folder name version) (format "~a/~a/~a" (downloads-folder) name version))

(define (run! program . arguments)
  (let-values ([(status output errors) (processes:run program arguments)])
    (unless (eqv? status 0) (errorf 'downloads-test:run! "~a ~s: ~a" program arguments (utf8->string output)))
    (utf8->string output)))

(define (write-file! path text)
  (let make ([folder (path-parent path)])
    (unless (or (string=? folder "") (file-directory? folder))
      (make (path-parent folder))
      (mkdir folder)))
  (call-with-output-file path (lambda (p) (put-string p text)) 'replace))

(define (read-file path)
  (let ([text (call-with-input-file path get-string-all)])
    (if (eof-object? text) "" text)))

(define (sha256 path) (substring (run! "sha256sum" path) 0 64))

(define (size path) (call-with-port (open-file-input-port path) port-length))

(define (address path) (string-append "file://" path))

(define (fixture name) (string-append (base) "/fixtures/" name))

(define (archive! name files)
  (let ([folder (fixture (string-append name ".d"))] [path (fixture name)])
    (for-each (lambda (file) (write-file! (string-append folder "/" (car file)) (cdr file))) files)
    (apply run! "tar" "-czf" path "-C" folder (map car files))
    path))

(define (unpacked-size files) (apply + (map (lambda (file) (string-length (cdr file))) files)))

(define (file-entry path name) (downloads:file (address path) (sha256 path) (size path) name))

(define tool-files '(("bin/tool" . "#!/bin/sh\necho tool\n") ("share/notes.txt" . "notes\n")))

(define (tool-archive) (fixture "tool.tar.gz"))

(define (make-tool-archive!) (archive! "tool.tar.gz" tool-files))

(define (define-tool! version)
  (tables:set! downloads:artifacts 'test:tool
    (downloads:artifact "the test tool" version
      [linux-x86_64 (downloads:archive (address (tool-archive)) (sha256 (tool-archive)) (size (tool-archive))
                      (unpacked-size tool-files) "bin/tool")]
      [linux-aarch64 (downloads:archive (address (tool-archive)) (sha256 (tool-archive)) (size (tool-archive))
                       (unpacked-size tool-files) "bin/tool")]
      [macos-x86_64 (downloads:archive (address (tool-archive)) (sha256 (tool-archive)) (size (tool-archive))
                      (unpacked-size tool-files) "bin/tool")]
      [macos-aarch64 (downloads:archive (address (tool-archive)) (sha256 (tool-archive)) (size (tool-archive))
                       (unpacked-size tool-files) "bin/tool")])))

(define (path-of! name programs)
  (let ([folder (string-append (getenv "HOME") "/" name)])
    (unless (file-directory? folder) (mkdir folder))
    (for-each (lambda (program)
                (let ([link (string-append folder "/" program)])
                  (unless (file-exists? link)
                    (run! "ln" "-s" (processes:program-path program) link))))
              programs)
    folder))

(define (with-path path thunk)
  (let ([before (getenv "PATH")])
    (putenv "PATH" path)
    (let ([result (guard (c [#t (putenv "PATH" before) (raise c)]) (thunk))])
      (putenv "PATH" before)
      result)))

(define (logging-curl! folder log seconds)
  (let ([real (processes:program-path "curl")])
    (write-file! (string-append folder "/curl")
      (format "#!/bin/sh\necho start >> '~a'\nsleep ~a\n'~a' \"$@\"\nstatus=$?\necho end >> '~a'\nexit $status\n"
        log seconds real log))
    (chmod (string-append folder "/curl") #o755)
    folder))

(define (gated-curl! folder gate log)
  (let ([real (processes:program-path "curl")])
    (write-file! (string-append folder "/curl")
      (format "#!/bin/sh\necho start >> '~a'\nwhile [ ! -e '~a' ]; do sleep 0.02; done\nexec '~a' \"$@\"\n" log gate real))
    (chmod (string-append folder "/curl") #o755)
    folder))

(define %asked '())
(define %told '())
(define %answer #t)
(define %waiting '())

(define (answer! v) (set! %answer v))

(define (take-asked!) (let ([a %asked]) (set! %asked '()) a))

(define (take-told!) (let ([t %told]) (set! %told '()) t))

(define (wait-asked n) (test-runner:wait-until (lambda () (fx>= (length %asked) n))))

(define (resume-asked! v)
  (let ([waiting %waiting])
    (set! %waiting '())
    (for-each (lambda (resume) (resume (lambda () v))) waiting)))

(define (outcome thunk)
  (guard (c [(downloads:not-fetched? c) (list (downloads:not-fetched-reason c) (condition-message c))])
    (thunk)))

(define (fetch name) (outcome (lambda () (downloads:fetch! name))))

(options:set! ask:y-or-n-reader
  (lambda (question)
    (set! %asked (append %asked (list question)))
    (case %answer
      [(wait) (suspend (lambda (resume) (set! %waiting (append %waiting (list resume)))))]
      [(quit) (raise (make-cancelled 'quit))]
      [else %answer])))

(options:set! ask:message-writer (lambda (text) (set! %told (append %told (list text)))))
