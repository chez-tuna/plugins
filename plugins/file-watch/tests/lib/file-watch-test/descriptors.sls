#!tuna
(define %fcntl (begin (load-shared-object #f) (foreign-procedure (__varargs_after 2) "fcntl" (int int int) int)))

;; F_GETFD is 1 on every system Tuna runs on.
(define (%open? fd) (>= (%fcntl fd 1 0) 0))

;; Listing /dev/fd opens a descriptor of its own, which is closed again by
;; the time each number is checked.
(define (open-descriptors)
  (filter %open? (map string->number (directory-list "/dev/fd"))))

;; Taken when the test file first imports this library, before any watch.
(define %baseline (open-descriptors))

(define (watch-descriptors) (remp (lambda (fd) (memv fd %baseline)) (open-descriptors)))

(define (%readlink path)
  (let* ([bytes (make-bytevector 256)]
         [n ((foreign-procedure "readlink" (string u8* size_t) ssize_t) path bytes 256)])
    (and (> n 0) (utf8->string (bytevector-truncate! bytes n)))))

(define (%lines-starting text prefix)
  (let ([p (open-string-input-port text)])
    (let loop ([n 0])
      (let ([line (get-line p)])
        (cond
          [(eof-object? line) n]
          [(and (>= (string-length line) (string-length prefix))
                (string=? prefix (substring line 0 (string-length prefix))))
           (loop (+ n 1))]
          [else (loop n)])))))

(define (inotify-counted?) (file-directory? "/proc/self/fdinfo"))

;; The number of folders each inotify instance watches, from Linux's own
;; table; a closed instance has no watches.
(define (inotify-watch-counts)
  (let loop ([fds (filter (lambda (fd) (equal? "anon_inode:inotify" (%readlink (format "/proc/self/fd/~a" fd))))
                          (open-descriptors))]
             [counts '()])
    (if (null? fds)
        (list-sort < counts)
        (let ([info (guard (c [(i/o-error? c) #f])
                      (call-with-input-file (format "/proc/self/fdinfo/~a" (car fds)) get-string-all))])
          (loop (cdr fds) (if info (cons (%lines-starting info "inotify wd:") counts) counts))))))
