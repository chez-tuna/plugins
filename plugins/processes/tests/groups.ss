(import (tuna) (test) (test-runner) (processes) (processes-test recorder) (processes-test family)
        (only (processes running) watched-groups))

(define (file name) (string-append (getenv "HOME") "/" name))

(define (watched? pid) (and (memv pid (watched-groups)) #t))

(define (ended-on-status p)
  (test-runner:wait-until (lambda () (processes:status p))))

(test "a program on pipes is watched from its start, and one whose group is empty when its status arrives is dropped at once"
  (let* ([r (processes-test/recorder:make)]
         [p (processes:start-for-user "sleep" '("0.3"))])
    (processes:attach! p 0 (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r))
    (test-runner:wait-until (lambda () (processes:pid p)))
    (check (watched? (processes:pid p)))
    (processes-test/recorder:wait-for-exit r)
    (check (not (watched? (processes:pid p))))))

(test "a program on a terminal is not watched: the kernel hangs up its session"
  (let ([p (processes:start-for-user "sh" (processes-test/family:staying (file "terminal"))
             (processes:options [terminal '(24 . 80)]))])
    (processes-test/family:wait-for-pids (file "terminal"))
    (check (not (watched? (processes:pid p))))
    (processes:stop! p)))

(test "a reload of processes, and processes turned off and on, leave a user process and its child running and their group watched"
  (let* ([p (processes:start-for-user "sh" (processes-test/family:staying (file "reloaded")))]
         [pids (processes-test/family:wait-for-pids (file "reloaded"))])
    (reload-modules! '((processes)))
    (check (for-all processes-test/family:running? pids))
    (check (watched? (car pids)))
    (unload-owner! (module-owner '(processes)))
    (check (for-all processes-test/family:running? pids))
    (check (watched? (car pids)))
    (load-module! '(processes))
    (check (for-all processes-test/family:running? pids))
    (check (watched? (car pids)))
    (processes:stop! p)
    (test-runner:wait-until (lambda () (not (exists processes-test/family:running? pids))))))

(test "processes:signal! reaches the child left in a group whose leader has ended"
  (let* ([p (processes:start-for-user "sh" (processes-test/family:leaving (file "signalled") 600))]
         [pids (processes-test/family:wait-for-pids (file "signalled"))])
    (ended-on-status p)
    (check (watched? (car pids)))
    (check (processes-test/family:running? (cadr pids)))
    (processes:signal! p (processes:signal term))
    (test-runner:wait-until (lambda () (not (processes-test/family:running? (cadr pids)))))
    (processes:stop! p)))

(test "processes:stop! hangs up a group whose leader has ended, then sends SIGKILL a second later since a member ignores the hangup"
  (let* ([p (processes:start-for-user "sh" (processes-test/family:leaving-ignoring-hangup (file "stopped")))]
         [pids (processes-test/family:wait-for-pids (file "stopped"))])
    (ended-on-status p)
    (processes:stop! p)
    (check (processes-test/family:running? (cadr pids)))
    (let ([from (real-time)])
      (test-runner:wait-until (lambda () (not (processes-test/family:running? (cadr pids)))))
      (check (<= 900 (- (real-time) from) 2000)))))

(test "once the child left in a group ends, the group stops being watched within 10 s"
  (let* ([p (processes:start-for-user "sh" (processes-test/family:leaving (file "emptied") 1))]
         [pids (processes-test/family:wait-for-pids (file "emptied"))])
    (ended-on-status p)
    (check (watched? (car pids)))
    (test-runner:wait-until (lambda () (not (processes-test/family:running? (cadr pids)))))
    (let ([from (real-time)])
      (test-runner:wait-until (lambda () (not (watched? (car pids)))))
      (check (<= (- (real-time) from) 10500)))
    (processes:signal! p (processes:signal term))
    (processes:stop! p)))

(test "a stopped user process that processes:all forgets keeps its group watched until the group empties"
  (let* ([p (processes:start-for-user "sh" (processes-test/family:leaving (file "forgotten") 600))]
         [pids (processes-test/family:wait-for-pids (file "forgotten"))])
    (ended-on-status p)
    (processes:stop! p)
    (check (not (memq p (processes:all))))
    (check (watched? (car pids)))
    (test-runner:wait-until (lambda () (not (processes-test/family:running? (cadr pids)))))
    (let ([from (real-time)])
      (test-runner:wait-until (lambda () (not (watched? (car pids)))))
      (check (<= (- (real-time) from) 10500)))))

(define watcher-script
  (let-values ([(source object found?)
                (default-library-search-handler 'groups '(processes running) (library-directories) (library-extensions))])
    (string-append (path-parent source) "/watcher.sh")))

(test "the watcher ends the groups it still holds at the end of its input, and leaves one it was told is gone"
  (let* ([dropped (processes:start "sh" (processes-test/family:staying (file "dropped")) (lambda (bytes end) (void)))]
         [held (processes:start "sh" (processes-test/family:staying (file "held")) (lambda (bytes end) (void)))]
         [dropped-pids (processes-test/family:wait-for-pids (file "dropped"))]
         [held-pids (processes-test/family:wait-for-pids (file "held"))]
         [watcher (processes:start "sh" (list watcher-script) (lambda (bytes end) (void)))])
    (processes:send! watcher (format "+~a\n+~a\n-~a\n" (car dropped-pids) (car held-pids) (car dropped-pids)))
    (processes:close-input! watcher)
    (test-runner:wait-until (lambda () (not (exists processes-test/family:running? held-pids))))
    (check (for-all processes-test/family:running? dropped-pids))
    (processes:stop! dropped)))
