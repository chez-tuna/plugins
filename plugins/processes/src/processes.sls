#!tuna
(import (buffers) (hooks) (options) (prefix (process) native-))

(define %self (current-owner))

;; The threads here are Chez's own, which no task runs: they wait in reads
;; and in waits for programs, where no stop reaches them, so exit must not
;; wait for them, and they act for no module.
(module %running
  (make-options options? options-directory options-environment options-terminal options-separate-stderr
   options-full-log options-with-separate-stderr
   process? process-id process-pid process-command-line process-kind process-owner
   process-status process-terminal process-buffer process-buffer-set! process-input-ended?
   process-query-on-exit? process-query-on-exit?-set!
   output-end error-output foreground-group on-main-thread?
   start! start-run! attach! send! close-input! resize! stop! signal!
   all-processes set-log-limit! set-cancel-holder! set-poster!
   watched-groups wait-for-spawns!)
  (import (only (chezscheme) fork-thread with-mutex condition-wait sleep with-interrupts-disabled))

  ;; Threads forked here act for no owner, so what they post goes through
  ;; the plugin's module, which hands over its poster as it loads.
  (define poster #f)

  (define (set-poster! post) (set! poster post))

  (define main-thread (get-thread-id))

  (define (on-main-thread?) (eqv? (get-thread-id) main-thread))

  (define read-size 65536)

  ;; Small reads are joined into one chunk, so a program that writes a
  ;; byte at a time does not make the log a list of a million bytevectors.
  (define small-chunk 4096)

  (define one-second (make-time 'time-duration 0 1))

  (define one-millisecond (make-time 'time-duration 1000000 0))

  (define end-of-file-character (bytevector 4))

  ;; Ids are kept in modules' saved data, which outlives this run of Tuna,
  ;; so they hold the time processes loaded and Tuna's process id.
  (define loaded-at (time-second (current-time 'time-utc)))
  (define tuna-pid ((foreign-procedure "getpid" () int)))
  (define count 0)

  (define limit 1048576)

  (define-record-type options
    (sealed #t)
    (fields directory environment terminal separate-stderr full-log))

  (define (options-with-separate-stderr o)
    (make-options (options-directory o) (options-environment o) (options-terminal o) #t (options-full-log o)))

  ;; A chunk handed to a module is never changed; the log replaces it
  ;; instead.
  (define-record-type byte-log
    (sealed #t)
    (fields (mutable chunks) (mutable last) (mutable start) (mutable end))
    (protocol (lambda (new) (lambda () (new '() #f 0 0)))))

  (define (bytevector-part bv start end)
    (let ([part (make-bytevector (fx- end start))])
      (bytevector-copy! bv start part 0 (fx- end start))
      part))

  (define (join chunks)
    (let ([joined (make-bytevector (fold-left (lambda (n chunk) (fx+ n (bytevector-length chunk))) 0 chunks))])
      (fold-left
        (lambda (at chunk)
          (bytevector-copy! chunk 0 joined at (bytevector-length chunk))
          (fx+ at (bytevector-length chunk)))
        0 chunks)
      joined))

  (define (byte-log-append! log bv)
    (let ([last (byte-log-last log)])
      (cond
        [(not last)
         (let ([cell (list bv)])
           (byte-log-chunks-set! log cell)
           (byte-log-last-set! log cell))]
        [(fx< (fx+ (bytevector-length (car last)) (bytevector-length bv)) small-chunk)
         (set-car! last (join (list (car last) bv)))]
        [else
         (let ([cell (list bv)])
           (set-cdr! last cell)
           (byte-log-last-set! log cell))]))
    (byte-log-end-set! log (+ (byte-log-end log) (bytevector-length bv))))

  ;; A dropped cell's cdr is cleared: once the collector has moved the
  ;; cell to an older generation, it would keep every later chunk alive
  ;; until that generation is collected, gigabytes under a flood.
  (define (byte-log-drop-before! log offset)
    (when (> offset (byte-log-start log))
      (let loop ([cell (byte-log-chunks log)] [start (byte-log-start log)])
        (cond
          [(null? cell)
           (byte-log-chunks-set! log '())
           (byte-log-last-set! log #f)
           (byte-log-start-set! log start)]
          [(<= (+ start (bytevector-length (car cell))) offset)
           (let ([next (cdr cell)] [chunk-end (+ start (bytevector-length (car cell)))])
             (set-cdr! cell '())
             (loop next chunk-end))]
          [else
           (let ([chunk (car cell)])
             (when (< start offset)
               (set-car! cell (bytevector-part chunk (- offset start) (bytevector-length chunk)))))
           (byte-log-chunks-set! log cell)
           (byte-log-start-set! log (max start offset))]))))

  ;; A range of whole chunks becomes one chunk, so later readers of the
  ;; range share it.
  (define (byte-log-bytes! log from to)
    (let loop ([cell (byte-log-chunks log)] [start (byte-log-start log)])
      (cond
        [(or (null? cell) (>= from to)) (make-bytevector 0)]
        [(<= (+ start (bytevector-length (car cell))) from)
         (loop (cdr cell) (+ start (bytevector-length (car cell))))]
        [else (byte-log-take! log cell start from to)])))

  (define (byte-log-take! log first first-start from to)
    (let take ([cell first] [start first-start] [parts '()])
      (let* ([chunk (car cell)] [chunk-end (+ start (bytevector-length chunk))]
             [part (if (and (<= from start) (<= chunk-end to))
                       chunk
                       (bytevector-part chunk (max 0 (- from start)) (- (min chunk-end to) start)))])
        (cond
          [(< chunk-end to) (take (cdr cell) chunk-end (cons part parts))]
          [(null? parts) part]
          [else
           (let ([joined (join (reverse (cons part parts)))])
             (when (and (= from first-start) (= chunk-end to))
               (set-car! first joined)
               (set-cdr! first (cdr cell))
               (set-cdr! cell '())
               (when (eq? cell (byte-log-last log))
                 (byte-log-last-set! log first)))
             joined)]))))

  (define-record-type attachment
    (sealed #t)
    (fields owner on-output on-exit (mutable next) (mutable eof-sent?) (mutable exit-sent?))
    (protocol
      (lambda (new)
        (lambda (owner on-output on-exit)
          (new owner on-output on-exit 0 #f #f)))))

  ;; The fields from native to watched? are shared with the process's
  ;; threads and change only with its mutex held; attachments, buffer,
  ;; input-ended?, exit-delivered? and query-on-exit? belong to the main
  ;; thread.
  (define-record-type process
    (sealed #t)
    (fields id number command-line kind owner terminal full-log mutex room input-ready output errors
            (mutable native) (mutable pid) (mutable pty) (mutable size) (mutable signals)
            (mutable status) (mutable readers) (mutable eof?) (mutable failure)
            (mutable taken) (mutable followers)
            (mutable inputs) (mutable closing?) (mutable writer?) (mutable input-closed?) (mutable input-released?)
            (mutable stopped?) (mutable posted) (mutable watched?)
            (mutable attachments) (mutable buffer) (mutable input-ended?) (mutable exit-delivered?)
            (mutable start-reported?) (mutable query-on-exit?)
            (mutable on-errors) (mutable errors-next) (mutable errors-eof?) (mutable errors-eof-sent?))
    (protocol
      (lambda (new)
        (lambda (id number command-line kind owner terminal separate-stderr full-log)
          (new id number command-line kind owner terminal full-log
               (make-mutex) (make-condition) (make-condition) (make-byte-log)
               (and separate-stderr (make-byte-log))
               #f #f #f terminal '()
               #f 0 #f #f
               0 0
               '() #f #f #f #f
               #f #f #f
               '() #f #f #f
               #f (eq? kind 'user)
               #f 0 #f #f)))))

  (define busy (list 'busy))

  ;; A cancel can land anywhere in code on the main thread, so the main
  ;; thread holds a process's mutex only with interrupts disabled. A
  ;; blocked acquire with interrupts disabled would keep a collection
  ;; waiting for the main thread, so it only tries the mutex, which the
  ;; process's threads hold for a few instructions at a time. The body
  ;; must neither raise nor wait.
  (define-syntax with-process-mutex
    (syntax-rules ()
      [(_ p e1 e2 ...)
       (let ([m (process-mutex p)])
         (cond
           [(on-main-thread?)
            (let retry ()
              (let ([v (with-interrupts-disabled
                         (cond
                           [(mutex-acquire m #f)
                            (let ([v (begin e1 e2 ...)])
                              (mutex-release m)
                              v)]
                           [else busy]))])
                (if (eq? v busy) (retry) v)))]
           [else (with-mutex m e1 e2 ...)]))]))

  ;; A program on pipes leads a group of its own, which no signal to Tuna
  ;; reaches, so a watcher outside Tuna ends the groups it holds when Tuna
  ;; ends, however it ends. A group is held until it is empty, not until
  ;; its leader ends, since the leader's children may stay in it.
  (define watcher-script
    (let-values ([(source object found?)
                  (default-library-search-handler 'processes '(processes)
                    (library-directories) (library-extensions))])
      (and source (string-append (path-parent source) "/processes/watcher.sh"))))

  ;; Advice on report may change what only the main thread may change, so
  ;; another thread's warning is posted there.
  (define (warn! message)
    (let ([c (condition (make-warning) (make-who-condition 'processes) (make-message-condition message))])
      (if (on-main-thread?)
          (report c)
          (when poster (poster (lambda () (report c)))))))

  (define (watcher-failed!)
    (warn! "cannot start the watcher; programs on pipes outlive Tuna")
    #f)

  (define (start-watcher)
    (or (and watcher-script
             (file-regular? watcher-script)
             (guard (c [(native-system-error? c) #f])
               (native-process-stdin
                 (native-spawn-process "sh" (list watcher-script)
                   (native-process-options [stdin 'pipe] [stdout 'null] [stderr 'null] [process-group 'new])))))
        (watcher-failed!)))

  ;; Held for as long as Tuna runs, since the watcher's input closes when
  ;; its port is collected.
  (define watcher-input (start-watcher))

  ;; Taken before a process's mutex, never while one is held. The list is
  ;; replaced, never changed, so it can be read without the mutex.
  (define watch-mutex (make-mutex))
  (define watched '())

  (define (watched-groups) (map process-pid watched))

  (define (sent? port text)
    (guard (c [(i/o-error? c)
               (guard (e [(i/o-error? e) (void)])
                 (clear-output-port port)
                 (close-port port))
               #f])
      (put-bytevector port (string->utf8 text))
      (flush-output-port port)
      #t))

  ;; Called with watch-mutex held, after watched has taken the change the
  ;; line tells, so a watcher started in place of a dead one is told every
  ;; group held.
  (define (tell-watcher! line)
    (when (and watcher-input (not (sent? watcher-input line)))
      (set! watcher-input (start-watcher))
      (when (and watcher-input
                 (not (sent? watcher-input
                        (apply string-append (map (lambda (p) (format "+~a\n" (process-pid p))) watched)))))
        (set! watcher-input (watcher-failed!)))))

  (define (watch! p)
    (with-mutex watch-mutex
      (set! watched (cons p watched))
      (with-mutex (process-mutex p) (process-watched?-set! p #t))
      (tell-watcher! (format "+~a\n" (process-pid p)))))

  ;; A raise would end the thread that asks, the probe's for good; a group
  ;; taken to be alive stays held, the safe side.
  (define (group-alive? p)
    (guard (c [(native-system-error? c) #t])
      (native-process-group-alive? (process-native p))))

  ;; An empty group's id may be given to a program Tuna did not start, so
  ;; the group is let go as soon as a probe finds it empty.
  (define (let-go-if-empty! p)
    (with-mutex watch-mutex
      (when (and (memq p watched) (not (group-alive? p)))
        (set! watched (remq p watched))
        (with-mutex (process-mutex p) (process-watched?-set! p #f))
        (tell-watcher! (format "-~a\n" (process-pid p))))))

  (define probe-interval (make-time 'time-duration 0 10))

  ;; A group whose leader has ended is probed here, not through the
  ;; registry, since stop! forgets an ended user process whose group may
  ;; still have members.
  (define (probe-leaderless-groups!)
    (sleep probe-interval)
    (for-each let-go-if-empty!
      (with-mutex watch-mutex
        (filter (lambda (p) (with-mutex (process-mutex p) (process-status p))) watched)))
    (probe-leaderless-groups!))

  ;; Called with the mutex held.
  (define (spawning? p)
    (not (or (process-terminal p) (process-status p) (process-watched? p))))

  ;; Tuna can end between a program's spawn and the watcher's hold on its
  ;; group, and a program started or stopped just before a quit would then
  ;; run on. A spawn that has not ended within a second, such as one
  ;; searching a hung network folder, is not waited for.
  (define (wait-for-spawns!)
    (let wait ([tries 1000])
      (when (exists (lambda (p) (with-process-mutex p (spawning? p))) registry)
        (cond
          [(fx> tries 0) (sleep one-millisecond) (wait (fx- tries 1))]
          [else (warn! "a program still starting may outlive Tuna")]))))

  (define (group-held? p)
    (and (with-mutex (process-mutex p) (process-watched? p))
         (group-alive? p)))

  (define registry '())

  (define (all-processes) (reverse registry))

  (define (forget-process! p)
    (set! registry (remq p registry)))

  (define (resolve-environment changes)
    (and changes
         (let loop ([changes changes] [seen '()] [added '()])
           (cond
             [(null? changes)
              (append (remp (lambda (binding) (member (car binding) seen)) (native-environment-variables))
                      (reverse added))]
             [(member (caar changes) seen) (loop (cdr changes) seen added)]
             [else
              (loop (cdr changes) (cons (caar changes) seen)
                (if (cdar changes) (cons (car changes) added) added))]))))

  (define (next-id!)
    (set! count (+ count 1))
    (format "~a-~a-~a" loaded-at tuna-pid count))

  (define-ftype passwd
    (struct [name uptr] [password uptr] [uid unsigned-32] [gid unsigned-32] [gecos uptr] [home uptr] [shell uptr]))

  (define (c-string address)
    (let ([n (let loop ([i 0]) (if (fx= (foreign-ref 'unsigned-8 address i) 0) i (loop (fx+ i 1))))])
      (let ([bytes (make-bytevector n)])
        (do ([i 0 (fx+ i 1)]) ((fx= i n) (utf8->string bytes))
          (bytevector-u8-set! bytes i (foreign-ref 'unsigned-8 address i))))))

  (define (foreign-string s)
    (let* ([bytes (string->utf8 s)] [n (bytevector-length bytes)] [address (foreign-alloc (fx+ n 1))])
      (do ([i 0 (fx+ i 1)]) ((fx= i n) (foreign-set! 'unsigned-8 address n 0) address)
        (foreign-set! 'unsigned-8 address i (bytevector-u8-ref bytes i)))))

  ;; The lookup can wait on a network directory, so it runs on a spawning
  ;; thread with collection allowed; getpwnam and getpwuid return one
  ;; static entry that two spawning threads would share.
  (define user-entry (foreign-procedure __collect_safe "getpwnam_r" (uptr uptr uptr size_t uptr) int))
  (define own-entry (foreign-procedure __collect_safe "getpwuid_r" (unsigned-32 uptr uptr size_t uptr) int))
  (define user-id (foreign-procedure "getuid" () unsigned-32))
  (define erange 34)

  (define (passwd-home lookup)
    (let ([entry (foreign-alloc (ftype-sizeof passwd))] [found (foreign-alloc (foreign-sizeof 'uptr))])
      (let retry ([size 1024])
        (let* ([buffer (foreign-alloc size)]
               [error (lookup entry buffer size found)]
               [home (and (fx= error 0) (not (fx= (foreign-ref 'uptr found 0) 0))
                          (c-string (ftype-ref passwd (home) (make-ftype-pointer passwd entry))))])
          (foreign-free buffer)
          (cond
            [(fx= error erange) (retry (fx* size 2))]
            [else
             (foreign-free entry)
             (foreign-free found)
             home])))))

  ;; Chez expands a leading ~ or ~user in every file name it opens, so
  ;; Tuna's paths keep the ~ as typed; the system does not expand a
  ;; program's directory.
  (define (expand-home directory)
    (if (and directory (fx> (string-length directory) 0) (char=? (string-ref directory 0) #\~))
        (let* ([n (string-length directory)]
               [end (let loop ([i 1]) (if (or (fx= i n) (char=? (string-ref directory i) #\/)) i (loop (fx+ i 1))))]
               [home (if (fx= end 1)
                         (or (getenv "HOME")
                             (passwd-home (lambda (entry buffer size found) (own-entry (user-id) entry buffer size found))))
                         (let* ([name (foreign-string (substring directory 1 end))]
                                [home (passwd-home (lambda (entry buffer size found) (user-entry name entry buffer size found)))])
                           (foreign-free name)
                           home))])
          (if home (string-append home (substring directory end n)) directory))
        directory))

  (define (start! kind program arguments options owner on-output on-exit on-errors)
    (let* ([id (next-id!)]
           [p (make-process id count (cons program arguments) kind owner
                (options-terminal options) (options-separate-stderr options)
                (or (options-full-log options) 'drop))]
           [directory (options-directory options)]
           [environment (resolve-environment (options-environment options))])
      (when owner
        (process-attachments-set! p (list (make-attachment owner on-output on-exit)))
        (process-on-errors-set! p on-errors)
        (process-followers-set! p 1))
      (set! registry (cons p registry))
      (fork-thread (lambda () (run-child! p program arguments directory environment)))
      p))

  (define (start-run! program arguments input options owner resume)
    (let* ([id (next-id!)]
           [p (make-process id count (cons program arguments) 'run owner #f #f 'drop)]
           [directory (options-directory options)]
           [environment (resolve-environment (options-environment options))])
      (set! registry (cons p registry))
      (fork-thread
        (lambda ()
          (run-to-end! p program arguments directory environment (options-separate-stderr options) input resume)))
      p))

  (define (status-of exit)
    (or (native-exit-status-code exit) (- (native-exit-status-signal exit))))

  (define (ended? p) (and (process-status p) (fx= (process-readers p) 0)))

  (define (unfollowed-drop? p)
    (and (eq? (process-kind p) 'user) (eq? (process-full-log p) 'drop) (fx= (process-followers p) 0)))

  ;; Called with the mutex held.
  (define (claim-delivery! p)
    (and (not (process-posted p))
         (or (fx> (process-followers p) 0) (ended? p))
         (begin (process-posted-set! p 'waiting) #t)))

  ;; The plugin's module hands over its mask as it loads, so a cancel
  ;; cannot split a change to a process.
  (define without-cancels #f)

  (define (set-cancel-holder! hold) (set! without-cancels hold))

  (define (post-delivery! p)
    (if poster
        (poster (lambda () (without-cancels (lambda () (deliver! p)))))
        (with-process-mutex p (process-posted-set! p #f))))

  ;; A cancel can land in a posted delivery before it holds cancels off, and
  ;; nothing would then post the process's delivery again. One still
  ;; waiting a whole round later is posted again; a delivery that runs
  ;; twice delivers nothing twice.
  (define (post-late-deliveries!)
    (sleep one-second)
    (for-each
      (lambda (p)
        (when (with-mutex (process-mutex p)
                (case (process-posted p)
                  [(waiting) (process-posted-set! p 'late) #f]
                  [(late) (process-posted-set! p 'waiting) #t]
                  [else #f]))
          (post-delivery! p)))
      registry)
    (post-late-deliveries!))

  (define (set-log-limit! size)
    (set! limit size)
    (for-each (lambda (p) (with-process-mutex p (condition-broadcast (process-room p)))) registry))

  (define (spawn-child p program arguments directory environment)
    (let ([size (with-mutex (process-mutex p) (process-size p))] [directory (expand-home directory)])
      (cond
        [size
         (let ([pty (native-open-pty (car size) (cdr size))])
           (guard (c [#t (native-pty-close! pty) (raise c)])
             (list (native-spawn-process program arguments
                     (native-process-options [directory directory] [environment environment] [pty pty]))
                   pty size)))]
        [else
         (list (native-spawn-process program arguments
                 (native-process-options [directory directory] [environment environment]
                   [stderr (if (process-errors p) 'pipe 'stdout)] [process-group 'new]))
               #f #f)])))

  (define (run-child! p program arguments directory environment)
    (let ([spawned (guard (c [#t (end-unstarted! p c) #f])
                     (spawn-child p program arguments directory environment))])
      (when spawned
        (let-values ([(native pty opened-size) (apply values spawned)])
          ;; Only the wait reaps the program and ends the process, so a
          ;; raise before it is reported instead of ending this thread.
          (guard (c [#t (with-mutex (process-mutex p) (process-failure-set! p c))])
            (started! p native pty opened-size))
          (unless pty (watch! p))
          (let ([status (status-of (native-process-wait native))])
            (unless pty (let-go-if-empty! p))
            (when (with-mutex (process-mutex p)
                    (process-status-set! p status)
                    (claim-delivery! p))
              (post-delivery! p))
            (release-input! p))))))

  (define (started! p native pty opened-size)
    (let ([state (with-mutex (process-mutex p)
                   (process-native-set! p native)
                   (process-pid-set! p (native-process-id native))
                   (process-pty-set! p pty)
                   (process-readers-set! p (if (process-errors p) 2 1))
                   (let ([writer? (and (not (process-stopped? p))
                                       (or (pair? (process-inputs p)) (process-closing? p)))])
                     (when writer? (process-writer?-set! p #t))
                     (list (process-stopped? p) writer? (reverse (process-signals p))
                           (process-size p))))])
      (let-values ([(stopped? writer? signals size) (apply values state)])
        (fork-thread
          (lambda ()
            (read-stream! p (if pty (native-pty-input-port pty) (native-process-stdout native)) #t)))
        (when (process-errors p)
          (fork-thread (lambda () (read-stream! p (native-process-stderr native) #f))))
        (when writer? (fork-thread (lambda () (write-input! p))))
        (for-each (lambda (name) (native-process-group-signal! native name)) signals)
        (when (and pty (not (equal? size opened-size)))
          (guard (c [(native-system-error? c) (void)])
            (native-pty-resize! pty (car size) (cdr size))))
        (when stopped? (hang-up! p)))))

  (define (end-unstarted! p c)
    (when (with-mutex (process-mutex p)
            (process-status-set! p c)
            (process-eof?-set! p #t)
            (claim-delivery! p))
      (post-delivery! p)))

  (define (run-to-end! p program arguments directory environment separate-stderr input resume)
    (let ([result
           (guard (c [#t (with-mutex (process-mutex p)
                           (process-status-set! p c)
                           (process-eof?-set! p #t))
                         (lambda () (raise c))])
             (let ([native (native-spawn-process program arguments
                             (native-process-options [directory (expand-home directory)] [environment environment]
                               [stderr (if separate-stderr 'pipe 'stdout)] [process-group 'new]))])
               (when (with-mutex (process-mutex p)
                       (process-native-set! p native)
                       (process-pid-set! p (native-process-id native))
                       (process-stopped? p))
                 (hang-up! p))
               (watch! p)
               (let* ([r (native-process-communicate native input)]
                      [status (status-of (native-process-result-status r))]
                      [out (native-process-result-stdout r)]
                      [err (or (native-process-result-stderr r) (bytevector))])
                 (let-go-if-empty! p)
                 (with-mutex (process-mutex p)
                   (process-status-set! p status)
                   (process-eof?-set! p #t))
                 (lambda () (values status out err)))))])
      ;; The delivery, which takes the process out of the list, is posted
      ;; first, so it runs before the caller resumes.
      (when (with-mutex (process-mutex p) (claim-delivery! p))
        (post-delivery! p))
      (resume result)))

  ;; Called with the mutex held.
  (define (room p)
    (if (or (process-stopped? p) (unfollowed-drop? p))
        read-size
        (max 0 (min read-size (- limit (- (byte-log-end (process-output p)) (process-taken p)))))))

  (define (read-stream! p port output?)
    (let ([buffer (make-bytevector read-size)])
      (let loop ()
        (let* ([wanted (if output?
                          (with-mutex (process-mutex p)
                            (let wait ()
                              (let ([n (room p)])
                                (cond
                                  [(fx> n 0) n]
                                  [else (condition-wait (process-room p) (process-mutex p)) (wait)]))))
                          read-size)]
               [n (guard (c [#t (with-mutex (process-mutex p)
                                  (unless (process-stopped? p) (process-failure-set! p c)))
                                (eof-object)])
                    (get-bytevector-some! port buffer 0 wanted))])
          (cond
            [(eof-object? n)
             (close-port port)
             (reader-ended! p output?)]
            [output? (add-output! p (bytevector-part buffer 0 n)) (loop)]
            [else (add-errors! p (bytevector-part buffer 0 n)) (loop)])))))

  (define (add-output! p bytes)
    (when (with-mutex (process-mutex p)
            (and (not (process-stopped? p))
                 (let ([output (process-output p)])
                   (byte-log-append! output bytes)
                   (when (unfollowed-drop? p)
                     (byte-log-drop-before! output (- (byte-log-end output) limit)))
                   (claim-delivery! p))))
      (post-delivery! p)))

  (define (add-errors! p bytes)
    (when (with-mutex (process-mutex p)
            (let ([errors (process-errors p)])
              (byte-log-append! errors bytes)
              (byte-log-drop-before! errors (- (byte-log-end errors) limit))
              (and (process-on-errors p) (not (process-stopped? p)) (claim-delivery! p))))
      (post-delivery! p)))

  (define (reader-ended! p output?)
    (when (with-mutex (process-mutex p)
            (process-readers-set! p (fx- (process-readers p) 1))
            (if output? (process-eof?-set! p #t) (process-errors-eof?-set! p #t))
            (claim-delivery! p))
      (post-delivery! p)))

  ;; Standard error is not held back for a slow reader, as output is,
  ;; since a program that blocks writing it would stop; past the log's
  ;; size, the oldest is lost.
  (define (deliver-errors! p)
    (let ([on-errors (process-on-errors p)])
      (when (and on-errors (not (process-stopped? p)))
        (let-values ([(bytes end eof?)
                      (apply values
                        (with-process-mutex p
                          (let* ([errors (process-errors p)]
                                 [end (byte-log-end errors)]
                                 [from (max (process-errors-next p) (byte-log-start errors))])
                            (process-errors-next-set! p end)
                            (list (and (< from end) (byte-log-bytes! errors from end)) end
                                  (process-errors-eof? p)))))])
          (when bytes (call-as-owner (process-owner p) (lambda () (on-errors bytes end))))
          (when (and eof? (not (process-errors-eof-sent? p)))
            (process-errors-eof-sent?-set! p #t)
            (call-as-owner (process-owner p) (lambda () (on-errors (eof-object) end))))))))

  (define (input-port p)
    (let ([pty (process-pty p)])
      (if pty (native-pty-output-port pty) (native-process-stdin (process-native p)))))

  ;; Only the thread that writes the input closes it, since closing a port
  ;; first writes what it holds, which could wait on a program that does
  ;; not read.
  (define (release-input! p)
    (when (with-process-mutex p
            (process-input-released?-set! p #t)
            (cond
              [(process-input-closed? p) #f]
              [(process-writer? p) (condition-broadcast (process-input-ready p)) #f]
              [else (process-input-closed?-set! p #t) #t]))
      (close-port (input-port p))))

  (define (write-input! p)
    (let ([port (input-port p)])
      (define (write-all inputs)
        (guard (c [(i/o-error? c) #f])
          (for-each (lambda (bv) (put-bytevector port bv)) inputs)
          (flush-output-port port)
          #t))
      (define (close!)
        (with-mutex (process-mutex p) (process-input-closed?-set! p #t))
        (guard (c [(i/o-error? c) (void)])
          (clear-output-port port)
          (close-port port)))
      (let loop ()
        (let ([next (with-mutex (process-mutex p)
                      (let wait ()
                        (cond
                          [(process-input-released? p) 'close]
                          ;; A stop hangs up the program before it releases the
                          ;; input, so one that ends at the end of its input
                          ;; still ends by the signal.
                          [(or (process-stopped? p) (process-status p))
                           (condition-wait (process-input-ready p) (process-mutex p))
                           (wait)]
                          [(pair? (process-inputs p))
                           (let ([inputs (reverse (process-inputs p))])
                             (process-inputs-set! p '())
                             inputs)]
                          [(process-closing? p) (process-closing?-set! p #f) 'end]
                          [else (condition-wait (process-input-ready p) (process-mutex p)) (wait)])))])
          (cond
            [(pair? next) (if (write-all next) (loop) (close!))]
            [(and (eq? next 'end) (process-pty p))
             (if (write-all (list end-of-file-character)) (loop) (close!))]
            [else (close!)])))))

  ;; Called with the mutex held.
  (define (start-writer? p)
    (and (process-native p)
         (not (process-writer? p))
         (begin (process-writer?-set! p #t) #t)))

  (define (send! p bytes)
    (when (with-process-mutex p
            (and (not (process-stopped? p))
                 (not (process-status p))
                 (not (process-input-closed? p))
                 (begin
                   (process-inputs-set! p (cons bytes (process-inputs p)))
                   (condition-signal (process-input-ready p))
                   (start-writer? p))))
      (fork-thread (lambda () (write-input! p)))))

  (define (close-input! p)
    (process-input-ended?-set! p #t)
    (when (with-process-mutex p
            (and (not (process-input-closed? p))
                 (begin
                   (process-closing?-set! p #t)
                   (condition-signal (process-input-ready p))
                   (start-writer? p))))
      (fork-thread (lambda () (write-input! p)))))

  (define (resize! p rows columns)
    (let ([pty (with-process-mutex p
                 (process-size-set! p (cons rows columns))
                 (and (not (process-stopped? p)) (not (process-status p)) (process-pty p)))])
      (when pty
        (guard (c [(native-system-error? c) (void)])
          (native-pty-resize! pty rows columns)))))

  (define (signal! p name)
    (let ([native (with-process-mutex p
                    (cond
                      [(and (process-status p) (not (process-watched? p))) #f]
                      [(process-native p)]
                      [else (process-signals-set! p (cons name (process-signals p))) #f]))])
      (when native (native-process-group-signal! native name))))

  ;; A shell's foreground job is in a group of its own, which the group's
  ;; signal misses; closing the terminal's master makes the kernel hang up
  ;; the session, which ends it.
  (define (hang-up! p)
    (let ([native (process-native p)] [pty (process-pty p)])
      (when (with-process-mutex p (or (not (process-status p)) (process-watched? p)))
        (native-process-group-signal! native 'hup)
        (fork-thread
          (lambda ()
            (when (cond
                    [pty (not (native-process-wait native one-second))]
                    [else (sleep one-second) (group-held? p)])
              (guard (c [(native-system-error? c) (void)])
                (native-process-group-signal! native 'kill))))))
      (if pty
          (close-port (native-pty-input-port pty))
          (for-each (lambda (port) (when port (close-port port)))
            (list (native-process-stdout native) (native-process-stderr native))))
      (release-input! p)))

  (define (stop! p)
    (when (with-process-mutex p
            (and (not (process-stopped? p))
                 (begin
                   (process-stopped?-set! p #t)
                   (condition-broadcast (process-room p))
                   (and (process-native p) #t))))
      (hang-up! p))
    (when (and (eq? (process-kind p) 'user) (process-status p) (null? (process-attachments p)))
      (forget-process! p)))

  (define (foreground-group p)
    (let ([pty (process-pty p)])
      (and pty (not (process-status p)) (not (process-stopped? p))
           (guard (c [(native-system-error? c) #f])
             (native-pty-foreground-process-group pty)))))

  (define (output-end p) (byte-log-end (process-output p)))

  (define (error-output p)
    (let ([errors (process-errors p)])
      (and errors
           (with-process-mutex p (byte-log-bytes! errors (byte-log-start errors) (byte-log-end errors))))))

  ;; Called with the mutex held, after the attachments changed or took
  ;; output: a process nobody follows keeps the mark its last attachment
  ;; reached, so one that pauses holds what it has not delivered.
  (define (followers-changed! p attachments)
    (process-followers-set! p (length attachments))
    (unless (null? attachments)
      (process-taken-set! p (apply min (map attachment-next attachments))))
    (let* ([output (process-output p)] [end (byte-log-end output)])
      (byte-log-drop-before! output
        (cond
          [(not (eq? (process-kind p) 'user)) (process-taken p)]
          [(unfollowed-drop? p) (- end limit)]
          [else (min (process-taken p) (- end limit))])))
    (condition-broadcast (process-room p)))

  (define (attach! p owner on-output on-exit)
    (let* ([a (make-attachment owner on-output on-exit)]
           [attachments (append (remp (lambda (b) (equal? (attachment-owner b) owner))
                                  (process-attachments p))
                                (list a))])
      (with-process-mutex p
        (attachment-next-set! a (byte-log-start (process-output p)))
        (followers-changed! p attachments))
      (process-attachments-set! p attachments)
      (when (with-process-mutex p (claim-delivery! p))
        (post-delivery! p))))

  (define (call-back a procedure . arguments)
    (call-as-owner (attachment-owner a) (lambda () (apply procedure arguments))))

  (define (deliver! p)
    (let ([state (with-process-mutex p
                   (process-posted-set! p #f)
                   (let ([failure (process-failure p)])
                     (process-failure-set! p #f)
                     (list failure (byte-log-end (process-output p)) (process-eof? p)
                           (and (ended? p) (process-status p)))))])
      (let-values ([(failure end eof? status) (apply values state)])
        (when failure (report failure))
        (deliver-errors! p)
        (when (and status (not (integer? status)) (not (eq? (process-kind p) 'run))
                   (not (process-stopped? p)) (not (process-start-reported? p)))
          (process-start-reported?-set! p #t)
          (if (process-owner p)
              (call-as-owner (process-owner p) (lambda () (report status)))
              (report status)))
        (let ([attachments (process-attachments p)] [shared '()])
          (define (attached? a) (memq a (process-attachments p)))
          (define (bytes-from from)
            (cond
              [(assv from shared) => cdr]
              [else
               (let ([bytes (with-process-mutex p (byte-log-bytes! (process-output p) from end))])
                 (set! shared (cons (cons from bytes) shared))
                 bytes)]))
          (for-each
            (lambda (a)
              (when (and (attached? a) (< (attachment-next a) end))
                (let ([from (attachment-next a)])
                  (attachment-next-set! a end)
                  (unless (process-stopped? p)
                    (call-back a (attachment-on-output a) (bytes-from from) end))))
              (when (and eof? (attached? a) (not (attachment-eof-sent? a)))
                (attachment-eof-sent?-set! a #t)
                (unless (process-stopped? p)
                  (call-back a (attachment-on-output a) (eof-object) end)))
              (when (and status (attached? a) (not (attachment-exit-sent? a)))
                (attachment-exit-sent?-set! a #t)
                (process-exit-delivered?-set! p #t)
                (call-back a (attachment-on-exit a) status)))
            attachments)
          (let ([attachments (process-attachments p)])
            (with-process-mutex p (followers-changed! p attachments))))
        (when (and status (or (not (eq? (process-kind p) 'user)) (process-exit-delivered? p)))
          (forget-process! p)))))

  (record-writer (record-type-descriptor options)
    (lambda (o port write) (display "#<processes:options>" port)))

  (record-writer (record-type-descriptor process)
    (lambda (p port write)
      (fprintf port "#<process ~a ~a>" (process-number p) (car (process-command-line p)))))

  (fork-thread post-late-deliveries!)
  (fork-thread probe-leaderless-groups!))

(import (prefix %running running:))

(options:define-option log-size 1048576 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "How many bytes of output Tuna holds per process."
  running:set-log-limit!)

(define-enumeration full-log (pause drop) %full-log-actions)

(define-enumeration signal (hup int quit kill term cont stop tstp usr1 usr2) %signals)

(module %internals
  (check-main-thread check-process check-procedure input-bytes environment-changes? make-checked-options no-options
   ignore-exit without-cancels start-own start-user run-program attach-to offset? first-line)

  (define (check-main-thread who)
    (unless (running:on-main-thread?)
      (assertion-violation who "not on the main thread")))

  (define (check-process who v)
    (unless (running:process? v)
      (assertion-violation who "not a process" v)))

  (define (c-string? s)
    (and (string? s)
         (let loop ([i 0])
           (or (fx= i (string-length s))
               (and (not (char=? (string-ref s i) #\nul)) (loop (fx+ i 1)))))))

  (define (check-command who program arguments)
    (unless (c-string? program)
      (assertion-violation who "not a string free of NUL characters" program))
    (unless (and (list? arguments) (for-all c-string? arguments))
      (assertion-violation who "not a list of strings free of NUL characters" arguments)))

  (define (offset? v) (and (integer? v) (exact? v) (>= v 0)))

  (define (check-procedure who v)
    (unless (procedure? v)
      (assertion-violation who "not a procedure" v)))

  (define (check-options who v)
    (unless (running:options? v)
      (assertion-violation who "not processes:options" v)))

  (define (input-bytes who input)
    (cond
      [(string? input) (string->utf8 input)]
      [(bytevector? input) input]
      [else (assertion-violation who "not a string or bytevector" input)]))

  (define (environment-change? change)
    (and (pair? change)
         (c-string? (car change))
         (fx> (string-length (car change)) 0)
         (not (memv #\= (string->list (car change))))
         (or (not (cdr change)) (c-string? (cdr change)))))

  (define (environment-changes? v)
    (and (list? v) (for-all environment-change? v)))

  (define (dimension? v) (and (fixnum? v) (fx<= 0 v 65535)))

  (define (make-checked-options directory environment terminal separate-stderr full-log)
    (define who 'processes:options)
    (unless (or (not directory) (c-string? directory))
      (assertion-violation who "not a directory string or #f" directory))
    (unless (or (not environment) (environment-changes? environment))
      (assertion-violation who "not an association list of variable names and values" environment))
    (unless (or (not terminal) (and (pair? terminal) (dimension? (car terminal)) (dimension? (cdr terminal))))
      (assertion-violation who "not a pair of rows and columns from 0 to 65535, or #f" terminal))
    (unless (boolean? separate-stderr)
      (assertion-violation who "not a boolean" separate-stderr))
    (unless (or (not full-log) (memq full-log (enum-set->list (enum-set-universe (%full-log-actions)))))
      (assertion-violation who "not a processes:full-log action or #f" full-log))
    (when (and terminal separate-stderr)
      (assertion-violation who "a terminal joins standard error to the output" terminal))
    (running:make-options directory environment terminal separate-stderr full-log))

  (define no-options (running:make-options #f #f #f #f #f))

  (define (ignore-exit status) (void))

  ;; A cancel landing between the steps of a change to a process would
  ;; leave it half made, such as input queued that no thread writes, and
  ;; one landing in a delivery would lose output its modules never see
  ;; again.
  (define (without-cancels thunk)
    (call-with-cancellation-masked (lambda (restore) (thunk))))

  ;; A raise is reported, as a hook reports an entry's, so the other
  ;; modules following the process still get theirs.
  (define (reporting procedure)
    (lambda arguments
      (call/cc
        (lambda (k)
          (with-exception-handler
            (lambda (c)
              (report c)
              (unless (and (warning? c) (not (serious-condition? c)))
                (k (void))))
            (lambda () (apply procedure arguments)))))))

  (define (start-own program arguments on-output on-exit options on-error-output)
    (check-main-thread 'processes:start)
    (check-command 'processes:start program arguments)
    (check-procedure 'processes:start on-output)
    (check-procedure 'processes:start on-exit)
    (check-options 'processes:start options)
    (when on-error-output
      (check-procedure 'processes:start on-error-output)
      (when (running:options-terminal options)
        (assertion-violation 'processes:start "a terminal joins standard error to the output" options)))
    (without-cancels
      (lambda ()
        (running:start! 'own program arguments
          (if on-error-output (running:options-with-separate-stderr options) options)
          (current-owner)
          (reporting on-output) (reporting on-exit) (and on-error-output (reporting on-error-output))))))

  (define (start-user program arguments options)
    (check-main-thread 'processes:start-for-user)
    (check-command 'processes:start-for-user program arguments)
    (check-options 'processes:start-for-user options)
    (without-cancels (lambda () (running:start! 'user program arguments options #f #f #f #f))))

  ;; A cancel, stop or raise that ends the task, such as the stop exit
  ;; sends, reaches the task where it paused, and stops the program on its
  ;; way.
  (define (run-program program arguments input options)
    (check-command 'processes:run program arguments)
    (check-options 'processes:run options)
    (when (running:options-terminal options)
      (assertion-violation 'processes:run "a program run to its end has no terminal" options))
    (let ([bytes (and input (input-bytes 'processes:run input))] [process #f])
      (with-exception-handler
        (lambda (c)
          (when process (running:stop! process))
          (raise-continuable c))
        (lambda ()
          (suspend
            (lambda (resume)
              (without-cancels
                (lambda ()
                  (set! process
                    (running:start-run! program arguments bytes options (current-owner) resume))))))))))

  (define (first-line bytes)
    (let ([text (utf8->string bytes)])
      (let loop ([i 0])
        (cond
          [(fx= i (string-length text)) text]
          [(char=? (string-ref text i) #\newline) (substring text 0 i)]
          [else (loop (fx+ i 1))]))))

  (define (attach-to process on-output on-exit)
    (check-main-thread 'processes:attach!)
    (check-process 'processes:attach! process)
    (unless (eq? (running:process-kind process) 'user)
      (assertion-violation 'processes:attach! "not a user process" process))
    (check-procedure 'processes:attach! on-output)
    (check-procedure 'processes:attach! on-exit)
    (without-cancels
      (lambda () (running:attach! process (current-owner) (reporting on-output) (reporting on-exit))))))

(import %internals)

(define-syntax options
  (lambda (x)
    (define names '(directory environment terminal separate-stderr full-log))
    (define (check-names given)
      (let loop ([given given] [seen '()])
        (unless (null? given)
          (let ([name (syntax->datum (car given))])
            (unless (memq name names)
              (syntax-violation 'processes:options "unknown clause" x (car given)))
            (when (memq name seen)
              (syntax-violation 'processes:options "clause given twice" x (car given)))
            (loop (cdr given) (cons name seen))))))
    (syntax-case x ()
      [(_ [name value] ...)
       (for-all identifier? #'(name ...))
       (begin
         (check-names #'(name ...))
         (with-syntax ([(temporary ...) (generate-temporaries #'(name ...))])
           (with-syntax ([(argument ...)
                          (let ([given (map cons (syntax->datum #'(name ...)) #'(temporary ...))])
                            (map (lambda (name) (cond [(assq name given) => cdr] [else #'#f])) names))])
             #'(let* ([temporary value] ...) (make-checked-options argument ...)))))]
      [_ (syntax-violation 'processes:options "expected (processes:options [name value] ...)" x)])))

(define (options? v) (running:options? v))

(define (environment? v) (environment-changes? v))

(define (options-directory options)
  (unless (running:options? options)
    (assertion-violation 'processes:options-directory "not processes:options" options))
  (running:options-directory options))

(define (options-environment options)
  (unless (running:options? options)
    (assertion-violation 'processes:options-environment "not processes:options" options))
  (running:options-environment options))

(define (options-terminal options)
  (unless (running:options? options)
    (assertion-violation 'processes:options-terminal "not processes:options" options))
  (running:options-terminal options))

(define (options-separate-stderr options)
  (unless (running:options? options)
    (assertion-violation 'processes:options-separate-stderr "not processes:options" options))
  (running:options-separate-stderr options))

(define (options-full-log options)
  (unless (running:options? options)
    (assertion-violation 'processes:options-full-log "not processes:options" options))
  (running:options-full-log options))

(define start
  (case-lambda
    [(program arguments on-output) (start-own program arguments on-output ignore-exit no-options #f)]
    [(program arguments on-output on-exit)
     (start-own program arguments on-output on-exit no-options #f)]
    [(program arguments on-output on-exit options)
     (start-own program arguments on-output on-exit options #f)]
    [(program arguments on-output on-exit options on-error-output)
     (start-own program arguments on-output on-exit options on-error-output)]))

(define start-for-user
  (case-lambda
    [(program arguments) (start-user program arguments no-options)]
    [(program arguments options) (start-user program arguments options)]))

(define run
  (case-lambda
    [(program arguments) (run-program program arguments #f no-options)]
    [(program arguments input) (run-program program arguments input no-options)]
    [(program arguments input options) (run-program program arguments input options)]))

(define attach!
  (case-lambda
    [(process on-output) (attach-to process on-output ignore-exit)]
    [(process on-output on-exit) (attach-to process on-output on-exit)]))

;; Lines are decoded only once whole, since a chunk can end inside a
;; character.
(define line-receiver
  (case-lambda
    [(from on-line) (line-receiver from on-line 10)]
    [(from on-line separator)
     (unless (offset? from)
       (assertion-violation 'processes:line-receiver "not an output offset" from))
     (check-procedure 'processes:line-receiver on-line)
     (unless (and (fixnum? separator) (fx<= 0 separator 255))
       (assertion-violation 'processes:line-receiver "not a byte" separator))
     (let ([held '()] [skipping? #f] [last-end from] [trim? (fx= separator 10)])
       (define (line-text parts)
         (let* ([bytes (cond
                         [(null? (cdr parts)) (car parts)]
                         [else
                          (let ([joined (make-bytevector
                                          (fold-left (lambda (n part) (+ n (bytevector-length part))) 0 parts))])
                            (fold-left
                              (lambda (at part)
                                (bytevector-copy! part 0 joined at (bytevector-length part))
                                (+ at (bytevector-length part)))
                              0 parts)
                            joined)])]
                [n (bytevector-length bytes)])
           (utf8->string
             (cond
               [(and trim? (fx> n 0) (fx= (bytevector-u8-ref bytes (fx- n 1)) 13))
                (let ([trimmed (make-bytevector (fx- n 1))])
                  (bytevector-copy! bytes 0 trimmed 0 (fx- n 1))
                  trimmed)]
               [else bytes]))))
       (define (part bytes start end)
         (let ([p (make-bytevector (fx- end start))])
           (bytevector-copy! bytes start p 0 (fx- end start))
           p))
       (lambda (bytes end)
         (cond
           [(eof-object? bytes)
            (unless (or skipping? (null? held))
              (on-line (line-text (reverse held)) end))
            (set! held '())
            (on-line bytes end)]
           [else
            (let ([start (- end (bytevector-length bytes))] [n (bytevector-length bytes)])
              (when (> start last-end)
                (set! held '())
                (set! skipping? #t))
              (set! last-end end)
              (let loop ([i 0])
                (let scan ([j i])
                  (cond
                    [(fx= j n)
                     (unless (or skipping? (fx= i n))
                       (set! held (cons (part bytes i n) held)))]
                    [(fx= (bytevector-u8-ref bytes j) separator)
                     (cond
                       [skipping? (set! skipping? #f)]
                       [else
                        (let ([line (line-text (reverse (cons (part bytes i j) held)))])
                          (set! held '())
                          (on-line line (+ start j 1)))])
                     (loop (fx+ j 1))]
                    [else (scan (fx+ j 1))]))))])))]))

(define (text-receiver from on-text)
  (unless (offset? from)
    (assertion-violation 'processes:text-receiver "not an output offset" from))
  (check-procedure 'processes:text-receiver on-text)
  (let ([held #vu8()] [last-end from])
    (define (continuation? b) (fx= (fxand b #xC0) #x80))
    (define (sequence-length lead)
      (cond [(fx>= lead #xF0) 4] [(fx>= lead #xE0) 3] [(fx>= lead #xC0) 2] [else 1]))
    (define (cut-at bytes)
      (let ([n (bytevector-length bytes)])
        (let loop ([i (fx- n 1)])
          (cond
            [(or (fx< i 0) (fx< i (fx- n 3))) n]
            [(continuation? (bytevector-u8-ref bytes i)) (loop (fx- i 1))]
            [(fx< (fx- n i) (sequence-length (bytevector-u8-ref bytes i))) i]
            [else n]))))
    (define (skip-cut-start bytes)
      (let ([n (bytevector-length bytes)])
        (let loop ([i 0])
          (if (and (fx< i n) (continuation? (bytevector-u8-ref bytes i)))
              (loop (fx+ i 1))
              i))))
    (define (slice bytes start end)
      (let ([part (make-bytevector (fx- end start))])
        (bytevector-copy! bytes start part 0 (fx- end start))
        part))
    (lambda (bytes end)
      (cond
        [(eof-object? bytes)
         (when (fx> (bytevector-length held) 0)
           (let ([rest held])
             (set! held #vu8())
             (on-text (utf8->string rest) end)))
         (on-text bytes end)]
        [else
         (let* ([gap? (> (- end (bytevector-length bytes)) last-end)]
                [skip (cond [gap? (set! held #vu8()) (skip-cut-start bytes)] [else 0])]
                [joined (if (and (fx= skip 0) (fx= (bytevector-length held) 0))
                            bytes
                            (let* ([n (fx- (bytevector-length bytes) skip)]
                                   [h (bytevector-length held)]
                                   [all (make-bytevector (fx+ h n))])
                              (bytevector-copy! held 0 all 0 h)
                              (bytevector-copy! bytes skip all h n)
                              all))]
                [cut (cut-at joined)])
           (set! last-end end)
           (set! held (slice joined cut (bytevector-length joined)))
           (when (fx> cut 0)
             (on-text (utf8->string (if (fx= cut (bytevector-length joined)) joined (slice joined 0 cut)))
                      (- end (bytevector-length held)))))]))))

(define (send! process input)
  (check-main-thread 'processes:send!)
  (check-process 'processes:send! process)
  (let ([bytes (input-bytes 'processes:send! input)])
    (when (running:process-input-ended? process)
      (assertion-violation 'processes:send! "the input was closed" process))
    (without-cancels (lambda () (running:send! process bytes)))
    (void)))

(define (close-input! process)
  (check-main-thread 'processes:close-input!)
  (check-process 'processes:close-input! process)
  (without-cancels (lambda () (running:close-input! process)))
  (void))

(define (resize! process rows columns)
  (check-main-thread 'processes:resize!)
  (check-process 'processes:resize! process)
  (unless (running:process-terminal process)
    (assertion-violation 'processes:resize! "not a process with a terminal" process))
  (unless (and (fixnum? rows) (fx<= 0 rows 65535))
    (assertion-violation 'processes:resize! "not a number of rows from 0 to 65535" rows))
  (unless (and (fixnum? columns) (fx<= 0 columns 65535))
    (assertion-violation 'processes:resize! "not a number of columns from 0 to 65535" columns))
  (running:resize! process rows columns)
  (void))

(define (stop! process)
  (check-main-thread 'processes:stop!)
  (check-process 'processes:stop! process)
  (without-cancels (lambda () (running:stop! process)))
  (void))

(define (signal! process name)
  (check-main-thread 'processes:signal!)
  (check-process 'processes:signal! process)
  (unless (and (symbol? name) (memq name (enum-set->list (enum-set-universe (%signals)))))
    (assertion-violation 'processes:signal! "not a processes:signal name" name))
  (running:signal! process name)
  (void))

(define (%path-folders path)
  (let loop ([i 0] [start 0] [folders '()])
    (cond
      [(fx= i (string-length path)) (reverse (cons (substring path start i) folders))]
      [(char=? (string-ref path i) #\:) (loop (fx+ i 1) (fx+ i 1) (cons (substring path start i) folders))]
      [else (loop (fx+ i 1) start folders)])))

(define (program-path program)
  (unless (and (string? program) (fx> (string-length program) 0))
    (assertion-violation 'processes:program-path "not a program's name" program))
  (if (memv #\/ (string->list program))
      (and (file-regular? program) program)
      (exists (lambda (folder)
                (and (fx> (string-length folder) 0)
                     (let ([path (string-append folder "/" program)])
                       (and (file-regular? path) path))))
              (%path-folders (or (getenv "PATH") "")))))

(define (all) (running:all-processes))

(define (id process)
  (check-process 'processes:id process)
  (running:process-id process))

(define (pid process)
  (check-process 'processes:pid process)
  (running:process-pid process))

(define (command-line process)
  (check-process 'processes:command-line process)
  (running:process-command-line process))

(define (owner process)
  (check-process 'processes:owner process)
  (running:process-owner process))

(define (status process)
  (check-process 'processes:status process)
  (running:process-status process))

(define (status-text status)
  (cond
    [(eqv? status 0) "finished"]
    [(and (fixnum? status) (fx> status 0)) (format "exited with code ~a" status)]
    [(fixnum? status) (format "ended by signal ~a" (fx- 0 status))]
    [(condition? status) "could not start"]
    [else (assertion-violation 'processes:status-text "not an exit status" status)]))

(define (foreground-group process)
  (check-process 'processes:foreground-group process)
  (running:foreground-group process))

(define (output-end process)
  (check-process 'processes:output-end process)
  (running:output-end process))

(define (error-output process)
  (check-process 'processes:error-output process)
  (running:error-output process))

(define (report-error-output process who)
  (check-process 'processes:report-error-output process)
  (unless (or (symbol? who) (string? who))
    (assertion-violation 'processes:report-error-output "not a symbol or string" who))
  (let ([errors (running:error-output process)])
    (when (and errors (fx> (bytevector-length errors) 0))
      (report (condition (make-warning) (make-who-condition who) (make-message-condition (first-line errors)))))))

(define (set-buffer! process buffer)
  (check-main-thread 'processes:set-buffer!)
  (check-process 'processes:set-buffer! process)
  (unless (or (not buffer) (buffers:buffer? buffer))
    (assertion-violation 'processes:set-buffer! "not a buffer or #f" buffer))
  (running:process-buffer-set! process buffer)
  (void))

(define (buffer process)
  (check-process 'processes:buffer process)
  (let ([b (running:process-buffer process)])
    (and b (buffers:live? b) b)))

(define (query-on-exit? process)
  (check-process 'processes:query-on-exit? process)
  (running:process-query-on-exit? process))

(define (set-query-on-exit! process query?)
  (check-main-thread 'processes:set-query-on-exit!)
  (check-process 'processes:set-query-on-exit! process)
  (unless (boolean? query?)
    (assertion-violation 'processes:set-query-on-exit! "not a boolean" query?))
  (running:process-query-on-exit?-set! process query?)
  (void))

(define (process? v) (running:process? v))

(define (%stop-buffer-processes killed)
  (for-each
    (lambda (process)
      (when (eq? (running:process-buffer process) killed)
        (stop! process)))
    (all)))

(hooks:add! buffers:killed %stop-buffer-processes)

(running:set-cancel-holder! without-cancels)
(running:set-poster! (lambda (thunk) (call-as-owner %self (lambda () (spawn-task (lambda (restore) (thunk)))))))
(running:set-log-limit! (log-size))
(on-exit running:wait-for-spawns!)
