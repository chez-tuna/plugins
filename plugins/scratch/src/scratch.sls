#!tuna
(import (buffers) (document) (modes) (views) (layout) (files) (undo) (undo-log disk) (undo-log writer)
        (commands) (options) (saved) (tables) (hooks))

(define %self (current-owner))

(options:define-option mode modes:fundamental (lambda (v) (and (symbol? v) (modes:name v) #t))
  "The major mode of a new scratch buffer.")

(options:define-option initial-text "" string?
  "The text a new scratch buffer starts with, unmodified.")

(options:define-option keep? #t boolean?
  "Whether each scratch buffer's name, mode, modified flag, text and undo history outlast a restart. While false nothing is written, and exit deletes what was kept.")

(saved:define-saved %folder "" string?)

(saved:define-saved %scratches '()
  (lambda (v)
    (and (list? v)
         (for-all (lambda (e)
                    (and (vector? e) (fx= (vector-length e) 5)
                         (string? (vector-ref e 0)) (string? (vector-ref e 1)) (symbol? (vector-ref e 2))
                         (boolean? (vector-ref e 3)) (or (not (vector-ref e 4)) (fixnum? (vector-ref e 4)))))
                  v))))

(module %internals
  (scratch-of make-scratch! note-killed! forget! flush-all! keep-all! restore! fill-emptied! start-writer!
   ensure-folder!)

  (define (warn message . irritants)
    (report (condition (make-warning) (make-who-condition 'scratch) (make-format-condition)
                       (make-message-condition message) (make-irritants-condition irritants))))

  (define (without-cancels thunk)
    (let ([result #f])
      (dynamic-wind (lambda () (set! result (thunk))) void void)
      result))

  (define-record-type scratch
    (sealed #t)
    (fields buffer id (mutable whole?) (mutable modified?) (mutable saved-id)))

  (define scratches (make-weak-eq-hashtable))

  (define (scratch-of b) (eq-hashtable-ref scratches b #f))

  (define (live) (filter values (map scratch-of (buffers:all))))

  ;; Entries not made again, as yet or for good, are kept, so their files
  ;; are never deleted unread.
  (define unrestored '())

  (define (file-of id extension) (string-append (%folder) "/" id extension))
  (define (log-file s) (file-of (scratch-id s) ".log"))
  (define (text-file s) (file-of (scratch-id s) ".txt"))

  (define (ensure-folder!)
    (when (string=? (%folder) "")
      (let ([t (current-time 'time-utc)])
        (saved:set! %folder
          (format "~a/.local/share/tuna/scratch/~a" (getenv "HOME")
                  (+ (* (time-second t) 1000000000) (time-nanosecond t)))))))

  (define (new-id)
    (let loop ([n (let ([t (current-time 'time-utc)]) (+ (* (time-second t) 1000000000) (time-nanosecond t)))])
      (let ([id (number->string n)])
        (if (or (exists (lambda (s) (string=? id (scratch-id s))) (vector->list (hashtable-values scratches)))
                (exists (lambda (e) (string=? id (vector-ref e 1))) unrestored)
                (file-exists? (file-of id ".txt")))
            (loop (+ n 1))
            id))))

  (define (index-entry s)
    (let ([b (scratch-buffer s)])
      (vector (buffers:name b) (scratch-id s) (modes:major-mode b) (buffers:modified? b) (scratch-saved-id s))))

  (define (save-index!)
    (when (keep?)
      (let ([now (append (map index-entry (live)) unrestored)])
        (unless (equal? now (%scratches))
          (saved:set! %scratches now)))))

  (define writer #f)

  (define (send! items) (undo-log/writer:send! writer items))

  (define (write-text! file id doc)
    (replace-log! file (records->bytes (list (list 'text id (document:datums doc))))))

  (define (send-text! s id)
    (let ([file (text-file s)] [doc (buffers:document (scratch-buffer s))])
      (send! (list (vector 'run (lambda () (write-text! file id doc)) #f (list file))))))

  (define (add! b id whole?)
    (let ([s (make-scratch b id whole? (buffers:modified? b) #f)])
      (eq-hashtable-set! scratches b s)
      s))

  (define (make-scratch! name m)
    (let ([b (buffers:make (buffers:free-name name) (initial-text))])
      (modes:set-major-mode m b)
      (let ([s (add! b (new-id) #f)])
        (when (keep?)
          (send-text! s #f)
          (save-index!)))
      b))

  (define (forget! b)
    (let ([s (scratch-of b)])
      (when s
        (without-cancels
          (lambda ()
            (eq-hashtable-delete! scratches b)
            (send! (list (vector 'delete (log-file s)) (vector 'delete (text-file s))))))
        (save-index!))))

  ;; Filled as the batch ends, once views has given each view whatever
  ;; else it can show.
  (define emptied '())

  (define (note-killed! b)
    (set! emptied (append (views:showing b) emptied))
    (forget! b))

  (define (fills? v)
    (and (memq v (layout:views))
         (not (views:buffer v))
         (let ([node (layout:view-node v)])
           (and node (not (layout:locked? node))
                (let ([r (layout:region-of v)]) (not (and r (layout:dedicated? r))))))))

  (define (fill-emptied!)
    (unless (null? emptied)
      (let ([empty (filter fills? emptied)])
        (set! emptied '())
        (unless (null? empty)
          (let ([b (or (buffers:find "*scratch*") (make-scratch! "*scratch*" (mode)))])
            (for-each (lambda (v) (views:set-buffer! v b)) empty))))))

  (define (whole-records? records)
    (and (pair? records) (eq? (caar records) 'undo-history)))

  ;; A trim can drop the state the text file was written at, so the text
  ;; is written again with the whole history.
  (define (drops-state? r) (memq (car r) '(root prune)))

  (define (take! b whole?)
    (let ([records (if whole? (undo:take-all-records! b) (undo:take-records! b))])
      (if (and records (not (whole-records? records)) (exists drops-state? records))
          (undo:take-all-records! b)
          records)))

  (define (note-saved-id! s)
    (let ([b (scratch-buffer s)])
      (scratch-modified?-set! s (buffers:modified? b))
      (scratch-saved-id-set! s (cadr (undo:history b)))))

  ;; The text goes before the log, so a crash between the two leaves
  ;; the newest text, and a restore that finds the log short of it keeps
  ;; the text and gives up the history.
  (define (flush! s)
    (let* ([b (scratch-buffer s)] [records (take! b (scratch-whole? s))])
      (scratch-whole?-set! s #f)
      (when records
        (when (or (whole-records? records) (not (eq? (buffers:modified? b) (scratch-modified? s))))
          (note-saved-id! s))
        (cond
          [(whole-records? records)
           (send-text! s (cadr (car (last-pair records))))
           (send! (list (vector 'replace (log-file s) records)))]
          [(pair? records) (send! (list (vector 'append (log-file s) records)))]))
      records))

  (define (flush-all!)
    (without-cancels
      (lambda ()
        (cond
          [(keep?)
           (for-each flush! (live))
           (save-index!)]
          [else (for-each (lambda (s) (scratch-whole?-set! s #t)) (live))]))))

  (define (clear! folder)
    (when (file-directory? folder)
      (for-each (lambda (name) (delete-log! (string-append folder "/" name))) (directory-list folder))))

  (define writer-wait 2)

  (define (keep-all!)
    (without-cancels
      (lambda ()
        (cond
          [(keep?)
           (for-each
             (lambda (s)
               (let ([records (flush! s)])
                 (when records (note-saved-id! s))
                 (send-text! s (and records (car (undo:history (scratch-buffer s)))))))
             (live))
           (save-index!)]
          [else
           (let ([folder (%folder)])
             (send! (list (vector 'run (lambda () (clear! folder)) #f #t))))
           (saved:set! %scratches '())])))
    (unless (undo-log/writer:stop! writer writer-wait)
      (warn "the scratch writer did not finish within ~a seconds; what it had not written is not kept" writer-wait)))

  (define (compact! file)
    (let ([s (find (lambda (s) (string=? (log-file s) file)) (live))])
      (when s (scratch-whole?-set! s #t))))

  (define (start-writer!) (set! writer (undo-log/writer:make compact!)))

  (define (read-text file)
    (and (file-exists? file)
         (call-with-port
           (open-file-input-port file (file-options) (buffer-mode block)
             (make-transcoder (utf-8-codec) (eol-style none)))
           (lambda (p)
             (let ([d (get-datum p)])
               (and (list? d) (fx= (length d) 3) (eq? (car d) 'text)
                    (or (not (cadr d)) (fixnum? (cadr d))) (list? (caddr d))
                    (cons (cadr d) (apply document:from-datum (caddr d)))))))))

  ;; Read on the writer's thread, so the main thread never waits on the
  ;; disk, and after any write to the same files still queued.
  (define (read-kept id)
    (let ([text-file (file-of id ".txt")] [log-file (file-of id ".log")])
      (suspend
        (lambda (resume)
          (send!
            (list (vector 'run
                    (lambda ()
                      (resume
                        (guard (c [#t (lambda () (raise c))])
                          (let ([text (read-text text-file)])
                            (let-values ([(records torn?) (if (and text (car text)) (read-log log-file) (values '() #f))])
                              (lambda () (values text records torn?)))))))
                    (lambda ()
                      (resume (lambda () (error 'scratch "the kept files were not read before exit"))))
                    (list text-file log-file))))))))

  (define (restored-mode m)
    (cond
      [(and (modes:name m) (not (tables:ref modes:plugin-only m #f))) m]
      [else
       (warn "the mode ~a of a kept scratch buffer is not one it can be in, so it is in ~a" m (mode))
       (mode)]))

  ;; Undo marks the buffer unmodified again only at undo's own saved
  ;; state, never at the text last written. Whether the buffer is modified
  ;; is read from its history, since the saved data that records the flag
  ;; may land after the log.
  (define (restore-entry! e)
    (let ([name (vector-ref e 0)] [id (vector-ref e 1)] [modified? (vector-ref e 3)] [saved-id (vector-ref e 4)])
      (let*-values ([(text records torn?) (read-kept id)]
                    [(state) (and text (car text))]
                    [(h fits?) (if (pair? records) (undo:records->history records) (values #f #t))])
        (let* ([shown (and h (undo:current-document h state (cdr text)))]
               [b (buffers:make (buffers:free-name name) (or shown (if text (cdr text) (initial-text))))])
          (buffers:set-modified! b (and (or shown modified?) #t))
          (let ([installed? (and shown (undo:install! b h (buffers:version b) saved-id))])
            (when (and installed? (eqv? (car (undo:history b)) saved-id))
              (buffers:set-modified! b #f))
            (when (and state (not installed?))
              (warn "the undo history of ~a could not be read back, so it keeps its text and starts a new history" name))
            (let ([s (add! b id (not (and installed? fits? (not torn?))))])
              (scratch-saved-id-set! s (and installed? saved-id))
              (set! unrestored (remq e unrestored))))
          (modes:set-major-mode (restored-mode (vector-ref e 2)) b)))))

  ;; The options a restore reads are the configuration's, which reach a
  ;; module after its body has run.
  (define (restore!)
    (let ([entries (%scratches)])
      (set! unrestored entries)
      (spawn-task
        (lambda (restore)
          (when (keep?)
            (for-each
              (lambda (e)
                (guard (c [(not (cancelled? c)) (report c)])
                  (restore-entry! e)))
              entries))
          (unless (buffers:find "*scratch*")
            (make-scratch! "*scratch*" (mode)))
          (save-index!))))))

(import %internals)

(define (scratch? v)
  (and (buffers:buffer? v) (buffers:live? v) (scratch-of v) #t))

(define make
  (case-lambda
    [() (make "*scratch*" (mode))]
    [(name) (make name (mode))]
    [(name m)
     (unless (string? name)
       (assertion-violation 'scratch:make "not a string" name))
     (unless (and (symbol? m) (modes:name m))
       (assertion-violation 'scratch:make "not a major mode" m))
     (make-scratch! name m)]))

(commands:define-command (open [prefix (commands:prefix-argument)])
  "Shows the scratch buffer used last, or a new *scratch* when there is none. With C-u or -, shows a new scratch buffer; with a number N, shows the scratch buffer named *scratch*<N>, or *scratch* for 1, made when there is none."
  (layout:switch-to-buffer
    (cond
      [(not prefix) (or (find scratch? (buffers:all)) (make))]
      [(integer? prefix)
       (let ([name (if (= prefix 1) "*scratch*" (format "*scratch*<~a>" prefix))])
         (or (find (lambda (b) (and (scratch? b) (string=? (buffers:name b) name))) (buffers:all))
             (make name)))]
      [else (make (buffers:free-name "*scratch*"))])))

(define (%region-text v)
  (let ([doc (buffers:document (views:buffer v))])
    (apply string-append (map (lambda (r) (document:text doc (car r) (cdr r))) (views:region-bounds v)))))

(commands:define-command (new-like-current)
  "Shows a new scratch buffer in the current buffer's major mode, or in scratch:mode when only its plugin sets that mode, holding the region's text when there is a region."
  (let* ([v (views:current)] [b (and v (views:buffer v))]
         [current (and b (modes:major-mode b))]
         [s (make "*scratch*" (if (and current (not (tables:ref modes:plugin-only current #f))) current (mode)))]
         [text (if b (%region-text v) "")])
    (unless (string=? text "")
      (buffers:replace! s 1 (fx- (document:length (buffers:document s)) 1) text))
    (layout:switch-to-buffer s)))

(ensure-folder!)
(start-writer!)
;; Ahead of views' entry, after which the killed buffer's views show it
;; no longer.
(hooks:add! buffers:killed note-killed! -100)
(hooks:add! files:visited-path-changed (lambda (b old new) (forget! b)))
(advice-add! batch-ended
  (lambda (ended)
    (call-as-owner %self (lambda () (guard (c [(not (cancelled? c)) (report c)]) (fill-emptied!))))
    (ended)
    (call-as-owner %self (lambda () (guard (c [(not (cancelled? c)) (report c)]) (flush-all!))))))
(on-exit keep-all!)
(restore!)
