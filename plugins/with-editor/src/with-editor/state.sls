(library (with-editor state)
  (export make-edit edit-request edit-path edits)
  (import (chezscheme))

  ;; Chez loads a library once per process, so a reload of with-editor
  ;; keeps which buffer each waiting program is answered from.
  (define-record-type edit (fields request path))

  (define edits (make-eq-hashtable)))
