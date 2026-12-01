(import (tuna) (test) (test-runner))

(test "a shell's terminal outlasts a restart, and only its screen is kept, in a file only the user can read"
  (let ([home (string-append (getenv "HOME") "/restarted")])
    (test-runner:make-home! home "restart/init.ss")
    (for-each
      (lambda (file)
        (let-values ([(status errors) (test-runner:run-file file home)])
          (check-equal? 0 status)
          (check-equal? "" errors)))
      '("restart/first.ss" "restart/second.ss"))
    (let* ([root (string-append home "/.local/share/tuna/terminal")] [folders (directory-list root)])
      (check-equal? 1 (length folders))
      (let ([files (directory-list (string-append root "/" (car folders)))])
        (check-equal? 1 (length files))
        (check-equal? #o600 (fxlogand #o777 (get-mode (string-append root "/" (car folders) "/" (car files)))))))))
