(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (system-processes) (sampler) (processes)
        (buffers) (document) (views) (layout) (modes) (options) (echo-area) (minibuffer) (completion)
        (command-picker) (header-line))

(define sleeps (map (lambda (i) (proced-test:start-sleep!)) (iota 4)))

(proced-test:only-ours!)

(options:set! proced:auto-update? #f)

(proced-test:open!)
(proced-test:wait-for-rows 4)

(define (local option) (buffers:with-buffer (proced-test:buffer) (option)))

(define set-local! proced-test:set-local!)

(define (state) (list (map proced-attribute-header (local proced:sort)) (local proced:descending?)))

(define (proced-attribute-header a)
  (let ([name (symbol->string (car (find (lambda (e) (eq? (cdr e) a))
                                         (list (cons 'proced:cpu proced:cpu) (cons 'proced:pid proced:pid)
                                               (cons 'proced:memory proced:memory) (cons 'proced:start proced:start)
                                               (cons 'proced:time proced:time) (cons 'proced:user proced:user)))))])
    name))

(define (ascending? pids) (equal? pids (list-sort < pids)))

(define (descending? pids) (equal? pids (list-sort > pids)))

(test "s p sorts by pid in its own direction, ascending; again reverses; the lighter shows the direction"
  (test-user:press! "s p")
  (check-equal? '(("proced:pid") #f) (state))
  (check (ascending? (proced-test:pids)))
  (check-equal? "Proced: ours by +PID" (local modes:mode-name))
  (test-user:press! "s p")
  (check-equal? '(("proced:pid") #t) (state))
  (check (descending? (proced-test:pids)))
  (check-equal? "Proced: ours by -PID" (local modes:mode-name)))

(test "a positive prefix sorts ascending, a negative one descending, whatever the sort was"
  (test-user:press! "C-u s p")
  (check (ascending? (proced-test:pids)))
  (test-user:press! "C-u s p")
  (check (ascending? (proced-test:pids)))
  (test-user:press! "C-u - s p")
  (check (descending? (proced-test:pids))))

(test "s c, s m, s s, s t and s u sort by %CPU, %Mem, start, time and user, each in its own direction, with no message"
  (echo-area:message! "")
  (for-each
    (lambda (keys expected)
      (test-user:press! keys)
      (check-equal? expected (state)))
    '("s c" "s m" "s s" "s t" "s u")
    '((("proced:cpu") #t) (("proced:memory") #t) (("proced:start") #f) (("proced:time") #t) (("proced:user") #f)))
  (check-equal? "" (or (proced-test:message) "")))

(test "ties go to the attribute's tie order, then the pid: every sleep has one user, so they sort by pid"
  (test-user:press! "s u")
  (check (ascending? (proced-test:pids))))

(test "s S reads an attribute with completion over those that sort; an empty answer leaves the rows unsorted"
  (test-user:press! "s S")
  (test-user:type! "proced:pid")
  (test-user:press! "RET")
  (check-equal? '(("proced:pid") #f) (state))
  (test-user:press! "s S")
  (test-user:press! "M-RET")
  (check-equal? '() (local proced:sort))
  (check-equal? "Proced: ours" (local modes:mode-name)))

(define (header-names)
  (test-user:settle)
  (test-user:elements (car (test-user:elements (test-user:screen) "header-line")) "proced-header-name"))

(define (header-named text)
  (find (lambda (e) (equal? text (test-user:element-text e))) (header-names)))

(define (name-of attribute)
  (find (lambda (e) (equal? (symbol->string attribute) (test-user:element-attribute e "data-part"))) (header-names)))

(define (string-split s)
  (let loop ([cs (string->list s)] [word '()] [acc '()])
    (cond
      [(null? cs) (reverse (if (null? word) acc (cons (list->string (reverse word)) acc)))]
      [(char=? (car cs) #\space) (loop (cdr cs) '() (if (null? word) acc (cons (list->string (reverse word)) acc)))]
      [else (loop (cdr cs) (cons (car cs) word) acc)])))

(test "each column name names its attribute and carries the header keymap; a sortable one a title, as Emacs's help-echo"
  (test-user:press! "s c")
  (let ([cpu (name-of 'proced:cpu)] [pid (name-of 'proced:pid)])
    (check-equal? "mouse-1, mouse-2: sort by attribute -%CPU (descending)" (test-user:element-attribute cpu "title"))
    (check-equal? "mouse-1, mouse-2: sort by attribute +PID (ascending)" (test-user:element-attribute pid "title"))
    (check-equal? (views:keymap-mark proced:header-keymap) (test-user:element-attribute cpu "data-keymap"))
    (check (member "proced-sorted" (string-split (test-user:element-attribute cpu "class"))))))

(test "a click on a column name sorts by it, toggling, and leaves point, the mark and the selected view"
  (let ([point (views:point (proced-test:view))] [view (proced-test:view)])
    (test-user:click-element! (name-of 'proced:pid))
    (check-equal? '(("proced:pid") #f) (state))
    (check (ascending? (proced-test:pids)))
    (test-user:click-element! (name-of 'proced:pid))
    (check-equal? '(("proced:pid") #t) (state))
    (test-user:click-element! (name-of 'proced:pid) "<mouse-2>")
    (check-equal? '(("proced:pid") #f) (state))
    (check (eq? view (layout:selected-view)))
    (check-equal? #f (views:mark view))))

(define (pid-at-point)
  (let ([doc (buffers:document (proced-test:buffer))])
    (system-processes:row-pid (proced-test:row-at-line (document:line doc (views:point (proced-test:view)))))))

(test "a double press on a column name sorts as a click does and leaves point on its process, no mark set, the view selected"
  (let ([pid (pid-at-point)] [view (proced-test:view)] [before (state)])
    (test-user:click-element! (name-of 'proced:pid) "<double-mouse-1>")
    (check (not (equal? before (state))))
    (check-equal? pid (pid-at-point))
    (check-equal? #f (views:mark view))
    (check (eq? view (layout:selected-view)))))

(test "a prefix typed before a click is spent by the press, so the click toggles"
  (unless (local proced:descending?)
    (test-user:click-element! (name-of 'proced:pid)))
  (check-equal? '(("proced:pid") #t) (state))
  (test-user:press! "C-u - 1")
  (test-user:click-element! (name-of 'proced:pid))
  (check-equal? '(("proced:pid") #f) (state)))

(test "T shows the rows as a tree with a Tree column and says so; with a prefix, a positive number turns it on, any other off"
  (options:set! proced:filter proced:tuna-process?)
  (proced-test:press-and-wait! "g")
  (test-user:press! "s p")
  (test-user:press! "T")
  (check-equal? "Proced process tree display enabled" (proced-test:message))
  (check-equal? "Tree" (test-user:element-text (name-of 'proced:tree)))
  (check-equal? 1 (proced-test:line-of-pid (get-process-id)))
  (check-equal? "0" (proced-test:cell-text 1 'proced:tree))
  (for-each (lambda (pid) (check-equal? " 1" (proced-test:cell-text (proced-test:line-of-pid pid) 'proced:tree)))
            (proced-test:ours))
  (test-user:press! "C-u 1 T")
  (check-equal? "Proced process tree display enabled" (proced-test:message))
  (test-user:press! "C-u - T")
  (check-equal? "Proced process tree display disabled" (proced-test:message))
  (check-equal? #f (name-of 'proced:tree))
  (test-user:press! "T"))

(test "TAB on a row in tree view hides its descendants, showing +N in its tree cell, kept across readings until shown or g"
  (views:set-point! (proced-test:view) (+ (proced-test:line-start 1) 3))
  (let ([all (length (proced-test:pids))])
    (test-user:press! "TAB")
    (check-equal? (list (get-process-id)) (proced-test:pids))
    (check-equal? (format "0+~a" (- all 1)) (proced-test:cell-text 1 'proced:tree))
    (set-local! proced:auto-update? #t)
    (proced-test:wait-for-rewrite)
    (check-equal? (list (get-process-id)) (proced-test:pids))
    (test-user:press! "TAB")
    (check (memv (car (proced-test:ours)) (proced-test:pids)))
    (test-user:press! "TAB")
    (proced-test:press-and-wait! "g")
    (check (memv (car (proced-test:ours)) (proced-test:pids))))
  (set-local! proced:auto-update? #f)
  (test-user:press! "T"))

(test "F reads a format with completion over proced:formats and shows its columns"
  (test-user:press! "F")
  (test-user:type! "medium")
  (test-user:press! "RET")
  (check (name-of 'proced:rss))
  (check (name-of 'proced:buffer))
  (test-user:press! "F")
  (test-user:type! "short")
  (test-user:press! "RET")
  (check-equal? #f (name-of 'proced:rss))
  (let ([rewrites (proced-test:rewrites)])
    (test-user:press! "F")
    (test-user:type! "short")
    (test-user:press! "RET")
    (check-equal? rewrites (proced-test:rewrites))
    (test-user:press! "C-u F")
    (test-user:type! "short")
    (test-user:press! "RET")
    (test-runner:wait-until (lambda () (> (proced-test:rewrites) rewrites)))))

(proced:define-attribute threads
  (header "Thr")
  (value system-processes:row-thcount)
  (align end)
  (order <)
  (descending #t)
  (refine (proced:refinement equal)))

(test "an attribute defined with proced:define-attribute and put in proced:format shows, sorts and refines as a built one"
  (set-local! proced:format (list proced:pid threads proced:args))
  (proced-test:press-and-wait! "g")
  (check-equal? "1" (proced-test:cell-text (proced-test:line-of-pid (car (proced-test:ours)))
                                          (string->symbol (test-user:element-attribute (header-named "Thr") "data-part"))))
  (test-user:click-element! (header-named "Thr"))
  (check-equal? (list threads) (local proced:sort))
  (views:set-point! (proced-test:view)
                    (proced-test:cell-position (proced-test:line-of-pid (car (proced-test:ours)))
                                               (string->symbol (test-user:element-attribute (header-named "Thr") "data-part"))))
  (test-user:press! "RET")
  (check (for-all (lambda (pid) (= 1 (system-processes:row-thcount (system-processes:row pid)))) (proced-test:pids))))

(test "the form checks its clauses as it expands and its values as it runs"
  (check-raises assertion-violation? (let () (proced:define-attribute bad (header 'bad) (value car)) bad))
  (check-raises assertion-violation? (let () (proced:define-attribute bad (header "Bad") (value 'car)) bad)))

(test "I reverses the direction of the sort, whatever it sorts by"
  (test-user:press! "s p")
  (let ([before (state)])
    (test-user:press! "I")
    (check-equal? (list (car before) (not (cadr before))) (state))
    (test-user:press! "I")
    (check-equal? before (state))))
