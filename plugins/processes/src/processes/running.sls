;; The threads here are Chez's own, which no task runs: they wait in reads
;; and in waits for programs, where no stop reaches them, so exit must not
;; wait for them, and they act for no module. A holder loads this library
;; without Tuna, so what it needs of Tuna, a way to the main thread and a
;; reporter, is handed over through setters.
(library (processes running)
  (export make-options options? options-directory options-environment options-terminal options-separate-stderr
   options-query-on-exit options-held options-with-separate-stderr
   process? process-id process-pid process-command-line process-starter process-holder-pid
   process-status process-terminal process-buffer process-buffer-set! process-input-ended?
   process-query-on-exit? process-query-on-exit?-set! process-held? process-held-seen
   output-end error-output foreground-group on-main-thread?
   start! start-run! send! close-input! resize! stop! signal! deliver!
   all-processes set-log-limit! set-poster! set-reporter!
   watched-groups wait-for-spawns! flush-held!
   new-id make-place start-held! connect-held reattach! close-connection! stop-connection!
   holder-info? holder-info-id holder-info-version holder-info-pid holder-info-command-line holder-info-directory
   holder-info-starter holder-info-started holder-info-status
   protocol-version holder-script safe-folder? path-limit hold!)
  (import (rnrs)
          (only (chezscheme) add-duration bytevector chmod clear-output-port condition-broadcast condition-signal
                condition-wait console-error-port current-directory current-time default-library-search-handler
                define-ftype delete-directory display-condition file-regular? foreign-alloc foreign-free
                foreign-procedure foreign-ref foreign-set! foreign-sizeof fork-thread format fprintf ftype-ref
                ftype-sizeof fx< fx= fx> fxlogand get-bytevector-some! get-thread-id getenv library-directories
                library-extensions make-condition make-ftype-pointer make-mutex make-time mutex-acquire
                mutex-release get-process-id path-parent record-writer rename-file set-car! set-cdr! sleep time-second time>=? void
                with-interrupts-disabled with-mutex)
          (prefix (process) native-) (unix-socket) (only (host) host-path-owner-and-mode host-path-missing?))

  (define poster #f)

  (define (set-poster! post) (set! poster post))

  ;; The watcher starts as the library loads, before a reporter is handed
  ;; over, so what is reported until then waits for it.
  (define early-reports '())

  (define reporter (lambda (c) (set! early-reports (cons c early-reports))))

  (define (set-reporter! report)
    (set! reporter report)
    (let ([early (reverse early-reports)])
      (set! early-reports '())
      (for-each report early)))

  (define main-thread (get-thread-id))

  (define (on-main-thread?) (eqv? (get-thread-id) main-thread))

  (define read-size 65536)

  ;; Small reads are joined into one chunk, so a program that writes a
  ;; byte at a time does not make the log a list of a million bytevectors.
  (define small-chunk 4096)

  (define one-second (make-time 'time-duration 0 1))

  (define one-millisecond (make-time 'time-duration 1000000 0))

  (define end-of-file-character (bytevector 4))

  (define limit 1048576)

  (define-record-type options
    (sealed #t)
    (fields directory environment terminal separate-stderr query-on-exit held))

  (define (options-with-separate-stderr o)
    (make-options (options-directory o) (options-environment o) (options-terminal o) #t (options-query-on-exit o)
      (options-held o)))

  ;; A chunk handed to a module is never changed; the log replaces it
  ;; instead.
  (define-record-type byte-log
    (sealed #t)
    (fields (mutable chunks) (mutable last) (mutable start) (mutable end))
    (protocol (lambda (new) (lambda (from) (new '() #f from from)))))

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
           (byte-log-start-set! log (max start offset))
           (byte-log-end-set! log (max (byte-log-end log) offset))]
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

  ;; The fields from native to watched? are shared with the process's
  ;; threads and change only with its mutex held; next, eof-sent?,
  ;; exit-sent?, buffer, input-ended? and query-on-exit? belong to the
  ;; main thread. A program processes:run runs has no receivers, since
  ;; its output is handed back whole. A held program's process has a link
  ;; to its holder in place of a native process; in the holder itself,
  ;; seen is the output offset Tuna has processed.
  (define-record-type process
    (sealed #t)
    (fields id number command-line run? call-back starter terminal on-output on-exit on-errors
            mutex room input-ready output errors link
            (mutable native) (mutable pid) (mutable pty) (mutable size) (mutable signals)
            (mutable status) (mutable readers) (mutable eof?) (mutable failure)
            (mutable inputs) (mutable closing?) (mutable writer?) (mutable input-closed?) (mutable input-released?)
            (mutable stopped?) (mutable posted) (mutable watched?)
            (mutable next) (mutable eof-sent?) (mutable exit-sent?)
            (mutable buffer) (mutable input-ended?)
            (mutable start-reported?) (mutable query-on-exit?)
            (mutable errors-next) (mutable errors-eof?) (mutable errors-eof-sent?)
            (mutable seen) (mutable dropping?))
    (protocol
      (lambda (new)
        (lambda (id number command-line run? call-back starter terminal separate-stderr query-on-exit? on-output on-exit
                 on-errors link from errors-from)
          (new id number command-line run? call-back starter terminal on-output on-exit on-errors
               (make-mutex) (make-condition) (make-condition) (make-byte-log from)
               (and separate-stderr (make-byte-log errors-from)) link
               #f #f #f terminal '()
               #f 0 #f #f
               '() #f #f #f #f
               #f #f #f
               from #f #f
               #f #f
               #f query-on-exit?
               errors-from #f #f
               #f #f)))))

  ;; Frames are written by a thread of their own, since a holder that is
  ;; stopped would otherwise make the main thread wait.
  (define-record-type link
    (sealed #t)
    (fields starter mode
            (mutable socket) (mutable frames) (mutable ready?) (mutable writing?) (mutable finishing?)
            (mutable closed?) (mutable waiters) (mutable seen-sent) (mutable held-seen) (mutable holder-pid))
    (protocol
      (lambda (new)
        (lambda (starter mode)
          (new starter mode #f '() #f #f #f #f '() #f #f #f)))))

  (define (process-held? p) (and (process-link p) #t))

  (define (process-holder-pid p)
    (let ([link (process-link p)]) (and link (link-holder-pid link))))

  (define (process-held-seen p)
    (let ([link (process-link p)]) (and link (link-held-seen link))))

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

  (define (library-file name)
    (let-values ([(source object found?)
                  (default-library-search-handler 'processes '(processes running)
                    (library-directories) (library-extensions))])
      (and source (string-append (path-parent source) "/" name))))

  ;; A program on pipes leads a group of its own, which no signal to Tuna
  ;; reaches, so a watcher outside Tuna ends the groups it holds when Tuna
  ;; ends, however it ends. A group is held until it is empty, not until
  ;; its leader ends, since the leader's children may stay in it.
  (define watcher-script (library-file "watcher.sh"))

  (define holder-script (library-file "holder.ss"))

  (define (warn! message)
    (reporter (condition (make-warning) (make-who-condition 'processes) (make-message-condition message))))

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
  ;; registry, since a process is forgotten once its exit is delivered,
  ;; while its group may still have members.
  (define (probe-leaderless-groups!)
    (sleep probe-interval)
    (for-each let-go-if-empty!
      (with-mutex watch-mutex
        (filter (lambda (p) (with-mutex (process-mutex p) (process-status p))) watched)))
    (probe-leaderless-groups!))

  ;; Called with the mutex held. A holder that is still starting needs no
  ;; wait, since the next Tuna finds it.
  (define (spawning? p)
    (not (or (process-terminal p) (process-link p) (process-status p) (process-watched? p))))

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

  (define count 0)

  ;; Ids are kept in modules' saved data, which outlives this run of Tuna,
  ;; and name a held program's socket, so they are random.
  (define (new-id)
    (let ([bytes (call-with-port (open-file-input-port "/dev/urandom") (lambda (p) (get-bytevector-n p 8)))])
      (apply string-append
        (map (lambda (b) (let ([s (string-downcase (number->string b 16))]) (if (fx< b 16) (string-append "0" s) s)))
             (bytevector->u8-list bytes)))))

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

  (define (next-number!)
    (set! count (+ count 1))
    count)

  (define (start! program arguments options call-back starter on-output on-exit on-errors)
    (start-with-environment! program arguments options (resolve-environment (options-environment options))
      call-back starter on-output on-exit on-errors))

  (define (start-with-environment! program arguments options environment call-back starter on-output on-exit on-errors)
    (let ([p (make-process (new-id) (next-number!) (cons program arguments) #f call-back starter
               (options-terminal options) (options-separate-stderr options) (options-query-on-exit options)
               on-output on-exit on-errors #f 0 0)])
      (set! registry (cons p registry))
      (fork-thread (lambda () (run-child! p program arguments (options-directory options) environment)))
      p))

  (define (start-run! program arguments input options call-back starter resume)
    (let* ([p (make-process (new-id) (next-number!) (cons program arguments) #t call-back starter #f #f #f #f #f #f #f 0 0)]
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

  ;; Called with the mutex held.
  (define (claim-delivery! p)
    (and (not (process-posted p))
         (begin (process-posted-set! p 'waiting) #t)))

  (define (post-delivery! p)
    (if poster
        (poster p)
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

  ;; Called with the mutex held. In a holder, output Tuna has not
  ;; processed is what the log's size bounds, unless the program may not
  ;; wait for a Tuna that is away.
  (define (room p)
    (let ([output (process-output p)])
      (cond
        [(or (process-stopped? p) (process-dropping? p)) read-size]
        [else
         (max 0 (min read-size (- limit (- (byte-log-end output) (or (process-seen p) (byte-log-start output))))))])))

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

  ;; Called with the mutex held.
  (define (trim-held-log! p)
    (let ([seen (process-seen p)] [output (process-output p)])
      (when seen
        (byte-log-drop-before! output
          (max (- seen limit) (if (process-dropping? p) (- (byte-log-end output) (* 2 limit)) 0))))))

  (define (add-output! p bytes)
    (when (with-mutex (process-mutex p)
            (and (not (process-stopped? p))
                 (begin
                   (byte-log-append! (process-output p) bytes)
                   (trim-held-log! p)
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
          (when bytes ((process-call-back p) (lambda () (on-errors bytes end))))
          (when (and eof? (not (process-errors-eof-sent? p)))
            (process-errors-eof-sent?-set! p #t)
            ((process-call-back p) (lambda () (on-errors (eof-object) end))))))))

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
    (cond
      [(process-link p)
       (when (with-process-mutex p (not (or (process-stopped? p) (process-status p) (process-input-closed? p))))
         (let loop ([from 0])
           (when (fx< from (bytevector-length bytes))
             (let ([to (fxmin (bytevector-length bytes) (fx+ from read-size))])
               (queue-frame! p frame-input (if (and (fx= from 0) (fx= to (bytevector-length bytes))) bytes (bytevector-part bytes from to)))
               (loop to)))))]
      [(with-process-mutex p
         (and (not (process-stopped? p))
              (not (process-status p))
              (not (process-input-closed? p))
              (begin
                (process-inputs-set! p (cons bytes (process-inputs p)))
                (condition-signal (process-input-ready p))
                (start-writer? p))))
       (fork-thread (lambda () (write-input! p)))]))

  (define (close-input! p)
    (process-input-ended?-set! p #t)
    (cond
      [(process-link p)
       (when (with-process-mutex p
               (and (not (process-input-closed? p))
                    (begin (process-input-closed?-set! p #t) #t)))
         (queue-frame! p frame-end-input (bytevector)))]
      [(with-process-mutex p
         (and (not (process-input-closed? p))
              (begin
                (process-closing?-set! p #t)
                (condition-signal (process-input-ready p))
                (start-writer? p))))
       (fork-thread (lambda () (write-input! p)))]))

  (define (resize! p rows columns)
    (if (process-link p)
        (when (with-process-mutex p
                (process-size-set! p (cons rows columns))
                (not (or (process-stopped? p) (process-status p))))
          (queue-frame! p frame-resize (datum->bytes (list rows columns))))
        (let ([pty (with-process-mutex p
                     (process-size-set! p (cons rows columns))
                     (and (not (process-stopped? p)) (not (process-status p)) (process-pty p)))])
          (when pty
            (guard (c [(native-system-error? c) (void)])
              (native-pty-resize! pty rows columns))))))

  (define (signal! p name)
    (if (process-link p)
        (unless (with-process-mutex p (process-status p))
          (queue-frame! p frame-signal (datum->bytes (list name))))
        (let ([native (with-process-mutex p
                        (cond
                          [(and (process-status p) (not (process-watched? p))) #f]
                          [(process-native p)]
                          [else (process-signals-set! p (cons name (process-signals p))) #f]))])
          (when native (native-process-group-signal! native name)))))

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
                   (or (process-link p) (and (process-native p) #t)))))
      (if (process-link p)
          (queue-frame! p frame-stop (bytevector))
          (hang-up! p))))

  ;; A held program's foreground group is its holder's to read, so its
  ;; answer comes later, through answer.
  (define (foreground-group p answer)
    (cond
      [(process-link p)
       (if (with-process-mutex p
             (and (not (process-status p)) (not (process-stopped? p)) (not (link-closed? (process-link p)))
                  (begin
                    (link-waiters-set! (process-link p) (append (link-waiters (process-link p)) (list answer)))
                    #t)))
           (queue-frame! p frame-foreground? (bytevector))
           (answer #f))]
      [else
       (answer
         (let ([pty (process-pty p)])
           (and pty (not (process-status p)) (not (process-stopped? p))
                (guard (c [(native-system-error? c) #f])
                  (native-pty-foreground-process-group pty)))))]))

  (define (output-end p) (byte-log-end (process-output p)))

  (define (error-output p)
    (let ([errors (process-errors p)])
      (and errors
           (with-process-mutex p (byte-log-bytes! errors (byte-log-start errors) (byte-log-end errors))))))

  (define (deliver! p)
    (let ([state (with-process-mutex p
                   (process-posted-set! p #f)
                   (let ([failure (process-failure p)])
                     (process-failure-set! p #f)
                     (list failure (byte-log-end (process-output p)) (process-eof? p)
                           (and (ended? p) (process-status p)))))])
      (let-values ([(failure end eof? status) (apply values state)])
        (define (call-back procedure . arguments)
          ((process-call-back p) (lambda () (apply procedure arguments))))
        (when failure (reporter failure))
        (deliver-errors! p)
        (unless (process-run? p)
          (when (and status (not (integer? status)) (not (process-stopped? p)) (not (process-start-reported? p)))
            (process-start-reported?-set! p #t)
            (call-back reporter status))
          (when (< (process-next p) end)
            (let ([from (process-next p)])
              (process-next-set! p end)
              (unless (process-stopped? p)
                (call-back (process-on-output p)
                  (with-process-mutex p (byte-log-bytes! (process-output p) from end)) end))))
          (when (and eof? (not (process-eof-sent? p)))
            (process-eof-sent?-set! p #t)
            (unless (process-stopped? p)
              (call-back (process-on-output p) (eof-object) end)))
          (when (process-link p) (tell-seen! p))
          (when (and status (not (process-exit-sent? p)))
            (process-exit-sent?-set! p #t)
            (call-back (process-on-exit p) status)
            (when (process-link p) (finish-link! p)))
          (with-process-mutex p
            (byte-log-drop-before! (process-output p) (process-next p))
            (condition-broadcast (process-room p))))
        (when status (forget-process! p)))))

  ;;; Held programs

  ;; hello and stop keep their codes and meaning in every version, so a
  ;; Tuna can always learn what an older holder runs and end it.
  (define protocol-version 1)
  (define frame-hello 1)
  (define frame-attach 2)
  (define frame-input 3)
  (define frame-end-input 4)
  (define frame-resize 5)
  (define frame-signal 6)
  (define frame-stop 7)
  (define frame-seen 8)
  (define frame-foreground? 9)
  (define frame-exit-seen 10)
  (define frame-refused 11)
  (define frame-output 12)
  (define frame-errors 13)
  (define frame-exit 14)
  (define frame-foreground 15)

  ;; Each side sends at most read-size bytes of a stream in a frame,
  ;; however much its log holds, so a longer frame is a broken peer's.
  (define frame-limit (* 16 1024 1024))

  ;; Linux's limit for a socket's path, which chez-unix-socket checks.
  (define path-limit 107)

  (define (datum->bytes d)
    (string->utf8 (call-with-string-output-port (lambda (port) (write d port)))))

  (define (bytes->datum bv)
    (guard (c [#t (eof-object)])
      (read (open-string-input-port (utf8->string bv)))))

  (define (frame type payload)
    (let* ([n (bytevector-length payload)] [bv (make-bytevector (fx+ 5 n))])
      (bytevector-u8-set! bv 0 type)
      (bytevector-u32-set! bv 1 n (endianness big))
      (bytevector-copy! payload 0 bv 5 n)
      bv))

  (define (offset-frame type offset bytes)
    (let* ([n (bytevector-length bytes)] [payload (make-bytevector (fx+ 8 n))])
      (bytevector-u64-set! payload 0 offset (endianness big))
      (bytevector-copy! bytes 0 payload 8 n)
      (frame type payload)))

  (define (receive-exact s n)
    (let ([bv (make-bytevector n)])
      (let loop ([got 0])
        (if (fx= got n)
            bv
            (let ([part (unix-socket-receive s (fxmin read-size (fx- n got)))])
              (if (eof-object? part)
                  part
                  (begin
                    (bytevector-copy! part 0 bv got (bytevector-length part))
                    (loop (fx+ got (bytevector-length part))))))))))

  (define (read-frame s)
    (guard (c [(i/o-error? c) (eof-object)])
      (let ([head (receive-exact s 5)])
        (if (eof-object? head)
            head
            (let ([n (bytevector-u32-ref head 1 (endianness big))])
              (if (> n frame-limit)
                  (eof-object)
                  (let ([payload (if (fx= n 0) (bytevector) (receive-exact s n))])
                    (if (eof-object? payload)
                        payload
                        (cons (bytevector-u8-ref head 0) payload)))))))))

  (define (offset-payload bv)
    (values (bytevector-u64-ref bv 0 (endianness big)) (bytevector-part bv 8 (bytevector-length bv))))

  ;; A socket another thread closed raises a violation, not an i/o error.
  (define (send-frame! s bv)
    (guard (c [#t #f])
      (unix-socket-send s bv)
      #t))

  (define (close-socket! s)
    (guard (c [#t (void)])
      (unix-socket-shutdown! s))
    (unix-socket-close! s))

  (define (read-reply s seconds)
    (if (guard (c [(i/o-error? c) #f]) (unix-socket-wait-input s seconds))
        (read-frame s)
        (eof-object)))

  (define (safe-folder? path)
    (let ([found (host-path-owner-and-mode path)])
      (and found
           (fx= (car found) (user-id))
           (fx= (fxlogand (cdr found) #o170777) #o40700))))

  ;; A holder listens before its socket takes its name, so a socket that
  ;; refuses was left by a holder that died, and nothing else would delete
  ;; it.
  (define (connect-held path)
    (guard (c [(and (unix-socket-error? c) (eq? (unix-socket-error-errno c) 'econnrefused))
               (guard (e [(i/o-error? e) (void)]) (delete-file path))
               #f]
              [(i/o-error? c) #f])
      (let ([s (unix-connect path)])
        (cond
          [(send-frame! s (frame frame-hello (datum->bytes (list 'tuna-held protocol-version))))
           (let ([reply (read-reply s 10)])
             (cond
               [(and (pair? reply) (fx= (car reply) frame-hello))
                (let ([info (bytes->datum (cdr reply))])
                  (cond
                    [(and (list? info) (pair? info) (eq? (car info) 'tuna-held))
                     (cons s (make-holder-info (string-last-part path) (cdr info)))]
                    [else (close-socket! s) #f]))]
               [(and (pair? reply) (fx= (car reply) frame-refused))
                (close-socket! s)
                'busy]
               [else (close-socket! s) #f]))]
          [else (close-socket! s) #f]))))

  (define (string-last-part path)
    (let loop ([i (fx- (string-length path) 1)])
      (cond
        [(fx< i 0) path]
        [(char=? (string-ref path i) #\/) (substring path (fx+ i 1) (string-length path))]
        [else (loop (fx- i 1))])))

  (define-record-type holder-info
    (sealed #t)
    (fields id version fields)
    (protocol (lambda (new) (lambda (id fields) (new id (and (pair? fields) (car fields)) (cdr fields))))))

  (define (info-field info name)
    (let loop ([fields (holder-info-fields info)])
      (cond
        [(or (null? fields) (null? (cdr fields))) #f]
        [(eq? (car fields) name) (cadr fields)]
        [else (loop (cddr fields))])))

  (define (holder-info-pid info) (info-field info 'pid))
  (define (holder-info-command-line info) (info-field info 'command))
  (define (holder-info-directory info) (info-field info 'directory))
  (define (holder-info-starter info) (info-field info 'starter))
  (define (holder-info-started info) (info-field info 'started))
  (define (holder-info-status info) (decode-status (info-field info 'status)))
  (define (holder-info-kept info) (info-field info 'kept))
  (define (holder-info-seen info) (info-field info 'seen))

  (define (encode-status status)
    (cond
      [(or (not status) (integer? status)) status]
      [else
       (list 'failed
         (and (who-condition? status) (let ([who (condition-who status)]) (and (or (symbol? who) (string? who)) who)))
         (if (message-condition? status) (condition-message status) "it did not run"))]))

  (define (decode-status v)
    (cond
      [(or (not v) (integer? v)) v]
      [(and (list? v) (fx= (length v) 3) (eq? (car v) 'failed) (string? (caddr v)))
       (if (cadr v)
           (condition (make-error) (make-who-condition (cadr v)) (make-message-condition (caddr v)))
           (condition (make-error) (make-message-condition (caddr v))))]
      [else #f]))

  (define (close-connection! connection) (close-socket! (car connection)))

  (define (stop-connection! connection)
    (send-frame! (car connection) (frame frame-stop (bytevector)))
    (close-socket! (car connection)))

  ;; Called on the main thread.
  (define (queue-frame! p type payload)
    (let ([link (process-link p)])
      (when (with-process-mutex p
              (and (not (link-closed? link))
                   (begin
                     (link-frames-set! link (cons (frame type payload) (link-frames link)))
                     (condition-signal (process-input-ready p))
                     (and (link-ready? link)
                          (not (link-writing? link))
                          (begin (link-writing?-set! link #t) #t)))))
        (fork-thread (lambda () (write-frames! p))))))

  (define (write-frames! p)
    (let ([link (process-link p)])
      (let loop ()
        (let ([next (with-mutex (process-mutex p)
                      (let wait ()
                        (cond
                          [(pair? (link-frames link))
                           (let ([frames (reverse (link-frames link))])
                             (link-frames-set! link '())
                             frames)]
                          [(or (link-finishing? link) (link-closed? link)) 'close]
                          [else (condition-wait (process-input-ready p) (process-mutex p)) (wait)])))])
          (if (and (pair? next) (for-all (lambda (bv) (send-frame! (link-socket link) bv)) next))
              (loop)
              (guard (c [#t (void)]) (unix-socket-shutdown! (link-socket link))))))))

  ;; Called on the main thread once the exit is delivered: the holder may
  ;; end once it learns so.
  (define (finish-link! p)
    (queue-frame! p frame-exit-seen (bytevector))
    (with-process-mutex p
      (link-finishing?-set! (process-link p) #t)
      (condition-signal (process-input-ready p))))

  (define (tell-seen! p)
    (let ([link (process-link p)] [seen (list (process-next p) (process-errors-next p))])
      (unless (equal? seen (link-seen-sent link))
        (link-seen-sent-set! link seen)
        (queue-frame! p frame-seen (datum->bytes seen)))))

  ;; A holder that ends without telling its program's exit has died, and
  ;; its program with it: the kernel hangs up a terminal whose master
  ;; closes, and the holder's watcher ends a group on pipes.
  (define lost-status -1)

  ;; Called by the connection's reader alone, since a socket closed while
  ;; another thread reads it may have its number reused at once.
  (define (link-lost! p)
    (let ([link (process-link p)])
      (let-values ([(socket waiters post?)
                    (with-mutex (process-mutex p)
                      (let ([socket (and (not (link-closed? link)) (link-socket link))] [waiters (link-waiters link)])
                        (link-closed?-set! link #t)
                        (link-waiters-set! link '())
                        (condition-broadcast (process-input-ready p))
                        (values socket waiters
                          (and (not (process-status p))
                               (begin
                                 (process-status-set! p lost-status)
                                 (process-eof?-set! p #t)
                                 (process-errors-eof?-set! p #t)
                                 (process-readers-set! p 0)
                                 (claim-delivery! p))))))])
        (when socket (close-socket! socket))
        (for-each (lambda (answer) (answer #f)) waiters)
        (when post? (post-delivery! p)))))

  (define (add-held-bytes! p log offset bytes)
    (let ([end (byte-log-end log)] [n (bytevector-length bytes)])
      (cond
        [(> offset end)
         (byte-log-drop-before! log offset)
         (byte-log-append! log bytes)]
        [(< (+ offset n) end) (void)]
        [else (byte-log-append! log (bytevector-part bytes (- end offset) n))])))

  (define (read-frames! p)
    (let ([link (process-link p)])
      (let loop ()
        (let ([f (read-frame (link-socket link))])
          (cond
            [(eof-object? f) (link-lost! p)]
            [(fx= (car f) frame-output)
             (let-values ([(offset bytes) (offset-payload (cdr f))])
               (when (with-mutex (process-mutex p)
                       (add-held-bytes! p (process-output p) offset bytes)
                       (claim-delivery! p))
                 (post-delivery! p)))
             (loop)]
            [(fx= (car f) frame-errors)
             (let-values ([(offset bytes) (offset-payload (cdr f))])
               (when (with-mutex (process-mutex p)
                       (let ([errors (process-errors p)])
                         (and errors
                              (begin
                                (add-held-bytes! p errors offset bytes)
                                (byte-log-drop-before! errors (- (byte-log-end errors) limit))
                                (claim-delivery! p)))))
                 (post-delivery! p)))
             (loop)]
            [(fx= (car f) frame-exit)
             (when (with-mutex (process-mutex p)
                     (process-status-set! p (or (decode-status (bytes->datum (cdr f))) lost-status))
                     (process-eof?-set! p #t)
                     (process-errors-eof?-set! p #t)
                     (process-readers-set! p 0)
                     (claim-delivery! p))
               (post-delivery! p))
             (loop)]
            [(fx= (car f) frame-foreground)
             (let ([answer (with-mutex (process-mutex p)
                             (let ([waiters (link-waiters link)])
                               (and (pair? waiters)
                                    (begin (link-waiters-set! link (cdr waiters)) (car waiters)))))]
                   [group (bytes->datum (cdr f))])
               (when answer (answer (and (fixnum? group) group))))
             (loop)]
            [else (loop)])))))

  ;; Called on a thread of its own: the frames queued meanwhile follow the
  ;; attach, which tells the holder where to replay from.
  (define (connected! p connection from errors-from)
    (let ([link (process-link p)] [s (car connection)] [info (cdr connection)])
      (with-process-mutex p
        (link-socket-set! link s)
        (link-held-seen-set! link (let ([seen (holder-info-seen info)]) (and (pair? seen) (car seen))))
        (process-pid-set! p (holder-info-pid info))
        (link-holder-pid-set! link (info-field info 'holder))
        (link-frames-set! link
          (append (link-frames link) (list (frame frame-attach (datum->bytes (list from errors-from))))))
        (link-ready?-set! link #t)
        (link-writing?-set! link #t))
      (fork-thread (lambda () (read-frames! p)))
      (fork-thread (lambda () (write-frames! p)))))

  (define (link-failed! p message)
    (let ([link (process-link p)])
      (with-mutex (process-mutex p) (link-closed?-set! link #t))
      (end-unstarted! p (condition (make-error) (make-who-condition 'processes) (make-message-condition message)))))

  ;; A held program starts as its holder starts, so a start that fails is
  ;; reported as the process's start.
  (define (start-held! program arguments options call-back starter mode place on-output on-exit on-errors)
    (let* ([id (new-id)]
           [link (make-link starter mode)]
           [p (make-process id (next-number!) (cons program arguments) #f call-back starter
                (options-terminal options) (options-separate-stderr options) (options-query-on-exit options)
                on-output on-exit on-errors link 0 0)]
           [environment (or (resolve-environment (options-environment options)) (native-environment-variables))])
      (set! registry (cons p registry))
      (fork-thread
        (lambda ()
          (guard (c [#t (link-failed! p (if (message-condition? c) (condition-message c) "its holder did not start"))])
            (launch-holder! p program arguments options environment starter mode place))))
      p))

  (define-record-type place
    (sealed #t)
    (fields socket-folder instance-key data-folder log-folder setsid tuna script directories systemd-run))

  (define (launch-holder! p program arguments options environment starter mode place)
    (let* ([id (process-id p)]
           [folder (place-socket-folder place)]
           [socket (string-append folder "/" id)]
           [spec (string-append folder "/" id ".spec")]
           [log (string-append (place-log-folder place) "/" id ".log")])
      (write-spec! spec
        `((id . ,id) (starter . ,starter) (program . ,program) (arguments . ,arguments)
          (directory . ,(or (expand-home (options-directory options)) (current-directory))) (environment . ,environment)
          (terminal . ,(with-mutex (process-mutex p) (process-size p)))
          (separate-stderr . ,(and (process-errors p) #t)) (mode . ,mode) (log-size . ,limit)
          (instance . ,(place-instance-key place)) (data . ,(place-data-folder place)) (socket . ,socket) (log . ,log)
          (started . ,(time-second (current-time 'time-utc)))))
      ;; The spec holds the program's environment, which may hold secrets,
      ;; and only a holder that starts deletes it.
      (guard (c [#t (guard (e [#t (void)]) (delete-file spec)) (raise c)])
        (spawn-holder! place id spec log))
      (let ([connection (let retry ([tries 1000])
                          (let ([c (and (file-exists? socket) (connect-held socket))])
                            (cond
                              [(pair? c) c]
                              [(fx= tries 0) #f]
                              [else (sleep (make-time 'time-duration 10000000 0)) (retry (fx- tries 1))])))])
        (cond
          [connection (connected! p connection 0 0)]
          [else
           (guard (c [#t (void)]) (delete-file spec))
           (link-failed! p (holder-failure log))]))))

  (define (holder-failure log)
    (let ([line (guard (c [#t #f]) (call-with-input-file log get-line))])
      (if (string? line)
          (string-append "its holder did not start: " line)
          "its holder did not start")))

  (define (write-spec! path spec)
    (when (file-exists? path) (delete-file path))
    (call-with-port (open-file-output-port path (file-options no-fail) (buffer-mode block) (native-transcoder))
      (lambda (port)
        (chmod path #o600)
        (write spec port))))

  (define warned-unit? #f)

  ;; A unit's stop ends every process in its control group, so a holder
  ;; started in Tuna's own unit would end with it; a scope of its own
  ;; keeps it apart.
  (define (spawn-holder! place id spec log)
    (let ([holder (list (place-setsid place) "-f" (place-tuna place) "--script" (place-script place) (place-directories place) spec)]
          [systemd-run (place-systemd-run place)])
      (unless (and systemd-run
                   (eqv? 0 (run-quietly systemd-run
                             (append (list "--user" "--scope" "--quiet" "--collect" (string-append "--unit=tuna-held-" id) "--")
                                     holder)
                             log)))
        (when (and systemd-run (not warned-unit?))
          (set! warned-unit? #t)
          (warn! "systemd-run failed, so held programs end when Tuna's unit stops"))
        (unless (eqv? 0 (run-quietly (car holder) (cdr holder) log))
          (error 'processes "cannot run setsid")))))

  (define (run-quietly program arguments log)
    (guard (c [(native-system-error? c) #f])
      (let ([port (open-file-output-port log (file-options no-fail append))])
        (chmod log #o600)
        (let ([status (native-process-wait
                        (native-spawn-process program arguments
                          (native-process-options [stdin 'null] [stdout 'null] [stderr port] [new-session #t])))])
          (close-port port)
          (native-exit-status-code status)))))

  ;; The connection is made and its hello read before this is called,
  ;; on the main thread, so the process exists before its output arrives.
  (define (reattach! connection from call-back on-output on-exit on-errors)
    (let* ([info (cdr connection)]
           [seen (holder-info-seen info)]
           [errors-from (if (pair? seen) (cdr seen) 0)]
           [link (make-link (holder-info-starter info) #f)]
           [command (holder-info-command-line info)]
           [p (make-process (holder-info-id info) (next-number!) command #f call-back (holder-info-starter info)
                (let ([size (info-field info 'size)]) (and (pair? size) size))
                (info-field info 'separate-stderr) #t on-output on-exit on-errors link from errors-from)])
      (set! registry (cons p registry))
      (connected! p connection from errors-from)
      p))

  ;; Queued input is written before exit closes the connections, a
  ;; second at most.
  (define (flush-held!)
    (let wait ([tries 100])
      (when (and (fx> tries 0)
                 (exists (lambda (p)
                           (let ([link (process-link p)])
                             (and link (with-process-mutex p (and (link-ready? link) (not (link-closed? link))
                                                                  (pair? (link-frames link)))))))
                         registry))
        (sleep (make-time 'time-duration 10000000 0))
        (wait (fx- tries 1)))))

  ;;; The holder

  (define (spec-ref spec name) (cdr (assq name spec)))

  ;; The program waits for a Tuna, or loses its oldest output, only once
  ;; no Tuna is attached; a holder runs no emulator, so a query the program
  ;; writes meanwhile is answered when a Tuna returns.
  (define (hold! spec-path)
    (let* ([spec (call-with-input-file spec-path read)]
           [socket-path (spec-ref spec 'socket)]
           [data (spec-ref spec 'data)]
           [mode (spec-ref spec 'mode)]
           [write-mutex (make-mutex)]
           [wake (make-condition)]
           [connection #f]
           [sent 0] [errors-sent 0] [errors-seen 0] [exit-sent? #f] [exit-seen? #f] [stopping? #f] [ending? #f])
      (set! limit (spec-ref spec 'log-size))
      (set-reporter!
        (lambda (c)
          (display-condition c (console-error-port))
          (newline (console-error-port))))
      (set! poster (lambda (q) (with-mutex (process-mutex q) (condition-broadcast wake))))
      (let* ([p (start-with-environment! (spec-ref spec 'program) (spec-ref spec 'arguments)
                  (make-options (spec-ref spec 'directory) #f (spec-ref spec 'terminal) (spec-ref spec 'separate-stderr) #t #f)
                  (spec-ref spec 'environment)
                  (lambda (thunk) (thunk)) #f void void (and (spec-ref spec 'separate-stderr) void))]
             ;; A Tuna learns the program's process id from the first hello,
             ;; so the socket is made once the program has one. It takes its
             ;; name once it listens, so a socket that refuses a connection
             ;; is always a dead holder's.
             [listener (let wait ()
                         (cond
                           [(with-mutex (process-mutex p) (or (process-pid p) (process-status p)))
                            (let* ([new (string-append socket-path ".new")]
                                   [listener (begin (when (file-exists? new) (delete-file new)) (unix-listen new))])
                              (chmod new #o600)
                              (rename-file new socket-path)
                              (delete-file spec-path)
                              listener)]
                           [else (sleep one-millisecond) (wait)]))])
        (define (hello)
          (with-mutex (process-mutex p)
            (let ([output (process-output p)] [errors (process-errors p)])
              (list 'tuna-held protocol-version
                'pid (process-pid p) 'holder (get-process-id) 'command (process-command-line p) 'directory (spec-ref spec 'directory)
                'starter (spec-ref spec 'starter) 'instance (spec-ref spec 'instance) 'started (spec-ref spec 'started)
                'size (process-size p) 'separate-stderr (and errors #t) 'mode mode
                'kept (cons (byte-log-start output) (byte-log-end output))
                'seen (cons (process-seen p) (if errors (max errors-seen (byte-log-start errors)) 0))
                'status (encode-status (and (ended? p) (process-status p)))))))
        (define (detach! s)
          (with-mutex (process-mutex p)
            (when (eq? connection s)
              (set! connection #f)
              (when (eq? mode 'drop) (process-dropping?-set! p #t))
              (condition-broadcast (process-room p))
              (condition-broadcast wake))))
        (define (stop-program!)
          (with-mutex (process-mutex p)
            (set! stopping? #t)
            (condition-broadcast wake))
          (stop! p))
        (define (sender)
          (let loop ()
            (let ([work (with-mutex (process-mutex p)
                          (let wait ()
                            (process-posted-set! p #f)
                            (let* ([output (process-output p)] [errors (process-errors p)]
                                   [out-from (max sent (byte-log-start output))]
                                   [out-end (min (byte-log-end output) (+ out-from read-size))]
                                   [err-from (if errors (max errors-sent (byte-log-start errors)) 0)]
                                   [err-end (if errors (min (byte-log-end errors) (+ err-from read-size)) 0)])
                              (cond
                                [(and (ended? p)
                                      (or exit-seen? (and (or stopping? ending?) (or exit-sent? (not connection)))))
                                 'end]
                                [(and connection (not (process-stopped? p)) (or (< out-from out-end) (< err-from err-end)))
                                 (set! sent out-end)
                                 (set! errors-sent err-end)
                                 (list connection
                                   (and (< out-from out-end)
                                        (offset-frame frame-output out-from (byte-log-bytes! output out-from out-end)))
                                   (and (< err-from err-end)
                                        (offset-frame frame-errors err-from (byte-log-bytes! errors err-from err-end))))]
                                [(and connection (ended? p) (not exit-sent?))
                                 (set! exit-sent? #t)
                                 (list connection (frame frame-exit (datum->bytes (encode-status (process-status p)))))]
                                [else (condition-wait wake (process-mutex p)) (wait)]))))])
              (cond
                [(eq? work 'end) (guard (c [#t (void)]) (unix-socket-shutdown! listener))]
                [else
                 (let ([s (car work)])
                   (unless (for-all (lambda (bv) (or (not bv) (with-mutex write-mutex (send-frame! s bv)))) (cdr work))
                     (guard (c [#t (void)]) (unix-socket-shutdown! s))))
                 (loop)]))))
        (define (attached-reader s)
          (let loop ()
            (let ([f (read-frame s)])
              (cond
                [(eof-object? f) (detach! s) (with-mutex write-mutex (unix-socket-close! s))]
                [else
                 (let ([type (car f)] [payload (cdr f)])
                   (cond
                     [(fx= type frame-input) (send! p payload)]
                     [(fx= type frame-end-input) (close-input! p)]
                     [(fx= type frame-resize)
                      (let ([size (bytes->datum payload)])
                        (when (and (list? size) (fx= (length size) 2) (for-all fixnum? size))
                          (resize! p (car size) (cadr size))))]
                     [(fx= type frame-signal)
                      (let ([name (bytes->datum payload)])
                        (when (and (pair? name) (symbol? (car name)))
                          (guard (c [#t (void)]) (signal! p (car name)))))]
                     [(fx= type frame-stop) (stop-program!)]
                     [(fx= type frame-seen)
                      (let ([seen (bytes->datum payload)])
                        (when (and (list? seen) (fx= (length seen) 2) (for-all integer? seen))
                          (with-mutex (process-mutex p)
                            (set! errors-seen (max errors-seen (cadr seen)))
                            (when (> (car seen) (process-seen p))
                              (process-seen-set! p (car seen))
                              (trim-held-log! p)
                              (condition-broadcast (process-room p))))))]
                     [(fx= type frame-foreground?)
                      (foreground-group p
                        (lambda (group)
                          (with-mutex write-mutex (send-frame! s (frame frame-foreground (datum->bytes group))))))]
                     [(fx= type frame-exit-seen)
                      (with-mutex (process-mutex p)
                        (set! exit-seen? #t)
                        (condition-broadcast wake))])
                   (loop))]))))
        ;; A Tuna that only lists holders closes after the hello; that is
        ;; seen here, before the next connection is accepted, so the next
        ;; never finds this one still open. One attached Tuna that has just
        ;; died is waited for a moment, as its end may not be read yet.
        (define (busy?)
          (with-mutex (process-mutex p)
            (let ([deadline (add-duration (current-time 'time-utc) (make-time 'time-duration 0 2))])
              (let wait ()
                (cond
                  [(not connection) #f]
                  [(time>=? (current-time 'time-utc) deadline) #t]
                  [else (condition-wait wake (process-mutex p) deadline) (wait)])))))
        (define (serve! s)
          (let ([first (read-reply s 10)])
            (cond
              [(not (and (pair? first) (fx= (car first) frame-hello))) (close-socket! s)]
              [(busy?)
               (send-frame! s (frame frame-refused (datum->bytes '(busy))))
               (close-socket! s)]
              [(not (send-frame! s (frame frame-hello (datum->bytes (hello))))) (close-socket! s)]
              [else
               (let ([next (read-reply s 10)])
                 (cond
                   [(and (pair? next) (fx= (car next) frame-attach))
                    (let ([from (bytes->datum (cdr next))])
                      (with-mutex (process-mutex p)
                        (set! connection s)
                        (set! exit-sent? #f)
                        (set! sent (if (and (list? from) (pair? from) (integer? (car from))) (car from) 0))
                        (set! errors-sent (if (and (list? from) (fx= (length from) 2) (integer? (cadr from))) (cadr from) 0))
                        (process-dropping?-set! p #f)
                        (condition-broadcast wake))
                      (fork-thread (lambda () (attached-reader s))))]
                   [(and (pair? next) (fx= (car next) frame-stop))
                    (close-socket! s)
                    (stop-program!)]
                   [else (close-socket! s)]))])))
        (define (watch-instance)
          (sleep (make-time 'time-duration 0 10))
          (cond
            [(host-path-missing? data)
             (with-mutex (process-mutex p) (set! ending? #t))
             (stop-program!)]
            [else (watch-instance)]))
        (define (peer-is-user? s)
          (guard (c [(i/o-error? c) #f])
            (fx= (unix-credentials-uid (unix-socket-peer-credentials s)) (user-id))))
        (with-mutex (process-mutex p)
          (process-seen-set! p 0)
          (process-dropping?-set! p (eq? mode 'drop)))
        (fork-thread sender)
        (fork-thread watch-instance)
        (let accept ()
          (let ([s (guard (c [(i/o-error? c) #f]) (unix-socket-accept listener))])
            (cond
              [(not s)
               (unix-socket-close! listener)
               (guard (c [#t (void)]) (delete-file socket-path))
               (guard (c [#t (void)]) (delete-file (spec-ref spec 'log)))
               ;; No Tuna can come back to an instance whose data folder is
               ;; gone, so its folder goes with its last holder.
               (when ending? (guard (c [#t (void)]) (delete-directory (path-parent socket-path))))
               (exit 0)]
              [(peer-is-user? s) (serve! s) (accept)]
              [else (close-socket! s) (accept)]))))))

  (record-writer (record-type-descriptor options)
    (lambda (o port write) (display "#<processes:options>" port)))

  (record-writer (record-type-descriptor process)
    (lambda (p port write)
      (fprintf port "#<process ~a ~a>" (process-number p) (car (process-command-line p)))))

  (fork-thread post-late-deliveries!)
  (fork-thread probe-leaderless-groups!))
