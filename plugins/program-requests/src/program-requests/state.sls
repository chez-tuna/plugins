(library (program-requests state)
  (export request-token tuna-pid make-request request? request-kind request-folder request-directory request-arguments
          request-variables request-wrapper request-closed? request-closed?-set! request-task request-task-set!
          canceled-wrappers open-requests)
  (import (chezscheme))

  ;; Chez loads a library once per process, so a reload of the plugin
  ;; keeps the token a waiting program's request carries, the requests a
  ;; kind's plugin holds, which are open, and which programs the user
  ;; refused.
  (define request-token
    (let ([bytes (call-with-port (open-file-input-port "/dev/urandom") (lambda (p) (get-bytevector-n p 16)))])
      (apply string-append (map (lambda (b) (format "~(~2,'0x~)" b)) (bytevector->u8-list bytes)))))

  (define tuna-pid (get-process-id))

  (define-record-type request
    (sealed #t)
    (fields kind folder directory arguments variables wrapper (mutable closed?) (mutable task)))

  (define canceled-wrappers (make-weak-eq-hashtable))

  (define open-requests (make-eq-hashtable)))
