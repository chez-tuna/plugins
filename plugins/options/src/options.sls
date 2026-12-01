#!tuna
(import (scopes) (owned) (hooks))

;; Settings live in owned's set of the option's full name, one per owner,
;; so they outlive a reload of the defining module or of options. The
;; setting in effect is worked out at each change, so a read costs a field
;; read.
(define-record-type (%option %make-option %option?)
  (nongenerative)
  (sealed #t)
  (fields symbol (mutable owner) (mutable default) (mutable check) (mutable doc) (mutable on-change)
          (mutable set) key file-key slot (mutable setting) (mutable setting-owner) (mutable localized?) (mutable file-localized?)
          (mutable procedure)))

;; Local values are kept in the scopes, which outlive a reload of this
;; module, so the record type stays the same while its shape does.
(define-record-type (%local %make-local %local?)
  (nongenerative options:local/owner/value)
  (sealed #t)
  (fields owner value))

(define %options (make-eq-hashtable))
(define %by-procedure (make-weak-eq-hashtable))

;; Bindings are slots of a vector each thread writes alone: a write to a
;; thread parameter takes Chez's thread-context mutex, which costs more
;; than the rest of a binding. A thread forked inside a binding holds its
;; parent's vector until it takes its own, and sees none of its parent's
;; bindings. %bound counts the slots holding a binding on every thread, so
;; a read while none does, the common case, reads no thread parameter,
;; which costs more than the rest of a read; a thread always sees its own
;; changes to the count.
(define %unbound (string->uninterned-symbol "unbound"))
(define %slots (make-thread-parameter (cons #f '#())))
(define %next-slot (box 0))
(define %bound (box 0))

;; In a module, so Chez may inline these calls, as it never does a call of
;; a changeable procedure: a read makes several.
(module %internals (%checked %refresh! %setting %on-main-thread? %local-in-effect %layered-local %value %value-in %option-of %bind)
  (define (%count-bound! delta)
    (let retry ()
      (let ([n (unbox %bound)])
        (unless (box-cas! %bound n (fx+ n delta)) (retry)))))

  (define (%own-slots)
    (let ([s (%slots)])
      (if (eqv? (car s) (get-thread-id))
          s
          (let ([own (cons (get-thread-id) (make-vector 8 %unbound))])
            (%slots own)
            own))))

  (define (%slot-value slot)
    (let ([s (%slots)])
      (if (eqv? (car s) (get-thread-id))
          (let ([v (cdr s)]) (if (fx< slot (vector-length v)) (vector-ref v slot) %unbound))
          %unbound)))

  (define (%checked who o v)
    (unless ((%option-check o) v)
      (assertion-violation who (format "~s is not a valid value for ~s" v (%option-symbol o))))
    v)

  (define (%in-effect o)
    (let ([es (owned:key-entries (%option-set o) 'setting)])
      (if (null? es)
          (values (%option-default o) #f)
          (let ([e (car (last-pair es))])
            (values (owned:entry-value e) (owned:entry-owner e))))))

  (define (%refresh! o)
    (let-values ([(v owner) (%in-effect o)])
      (%option-setting-set! o v)
      (%option-setting-owner-set! o owner)))

  ;; A setting's owner may have begun to unload since the last change, and
  ;; its setting is out of effect from then on. The kept value is left as it
  ;; is until the unload drops the setting, which then notifies of the
  ;; change.
  (define (%setting o)
    (let ([owner (%option-setting-owner o)])
      (if (and owner (not (owner-live? owner)) (%on-main-thread?))
          (let-values ([(v owner) (%in-effect o)]) v)
          (%option-setting o))))

  (define %main-thread (get-thread-id))
  (define (%on-main-thread?) (eqv? (get-thread-id) %main-thread))

  (define (%local-in-effect items counts?)
    (let loop ([items items] [best #f])
      (cond
        [(null? items) best]
        [(and (counts? (%local-owner (car items)))
              (or (not best) (owner<? (%local-owner best) (%local-owner (car items)))))
         (loop (cdr items) (car items))]
        [else (loop (cdr items) best)])))

  (define (%user? owner)
    (let ([name (owner-name owner)])
      (and (pair? name) (eq? (car name) 'repl) (null? (cdr name)))))

  ;; The user's own local value, what a command, a key or M-: set as
  ;; (repl), beats what a visited file specifies, which beats every other
  ;; local value: modes' and plugins' conventions and the configuration's
  ;; mode hooks. The layer comes from the kind of value and the owner's
  ;; name, never from when an owner was made, so a reload of unchanged code
  ;; gives the values before.
  (define (%layered-local ordinary file counts?)
    (if (and (null? file) (pair? ordinary) (null? (cdr ordinary)))
        (and (counts? (%local-owner (car ordinary))) (car ordinary))
        (let loop ([items ordinary] [user #f] [other #f])
          (if (null? items)
              (or user (%local-in-effect file counts?) other)
              (let* ([l (car items)] [owner (%local-owner l)])
                (cond
                  [(not (counts? owner)) (loop (cdr items) user other)]
                  [(%user? owner)
                   (loop (cdr items) (if (or (not user) (owner<? (%local-owner user) owner)) l user) other)]
                  [else
                   (loop (cdr items) user (if (or (not other) (owner<? (%local-owner other) owner)) l other))]))))))

  ;; Most options never get a file-local value, so their reads skip its key.
  (define (%scope-value o s)
    (let ([l (%layered-local (or (scopes:ref s (%option-key o)) '())
                             (or (and (%option-file-localized? o) (scopes:ref s (%option-file-key o))) '())
                             owner-live?)])
      (if l (%local-value l) (%setting o))))

  (define (%value o)
    (let ([v (if (fx= (unbox %bound) 0) %unbound (%slot-value (%option-slot o)))])
      (cond
        [(not (eq? v %unbound)) v]
        [(%option-localized? o)
         (let ([s (scopes:current)])
           (if s (%scope-value o s) (%setting o)))]
        [else (%setting o)])))

  (define (%value-in o s)
    (if s (%scope-value o s) (%setting o)))

  (define (%option-of who o)
    (or (and (procedure? o) (hashtable-ref %by-procedure o #f))
        (assertion-violation who "not an option" o)))

  (define (%ensure-slot! s slot)
    (let ([vec (cdr s)])
      (unless (fx< slot (vector-length vec))
        (let ([longer (make-vector (fxmax (fx+ slot 1) (fx* 2 (vector-length vec))) %unbound)])
          (do ([i 0 (fx+ i 1)]) ((fx= i (vector-length vec))) (vector-set! longer i (vector-ref vec i)))
          (set-cdr! s longer)))))

  ;; A swap, as parameterize's winders do, so a binding survives a task's
  ;; pause and resume. The other value is boxed, since this module defines
  ;; set! for options.
  (define (%bind o v thunk)
    (let ([slot (%option-slot o)] [other (box v)])
      (define (swap!)
        (let ([s (%own-slots)])
          (%ensure-slot! s slot)
          (let* ([vec (cdr s)] [old (vector-ref vec slot)] [new (unbox other)])
            (vector-set! vec slot new)
            (set-box! other old)
            (cond
              [(eq? old %unbound) (%count-bound! 1)]
              [(eq? new %unbound) (%count-bound! -1)]))))
      (dynamic-wind swap! thunk swap!))))

(import %internals)

(define (%full-symbol module name)
  (if (member module '((init) (repl)))
      name
      (string->symbol (format "~{~a~^/~}:~a" module name))))

;; A check that raises rejects the value, but a cancel goes through, so a
;; check that never returns can be ended.
(define (%accepts? check v)
  (guard (c [(not (cancelled? c)) #f])
    (check v)))

(define (%define-option module name default check doc on-change)
  (unless (procedure? check) (assertion-violation 'options:define-option "not a procedure" check))
  (unless (or (not doc) (string? doc)) (assertion-violation 'options:define-option "not a documentation string" doc))
  (unless (or (not on-change) (procedure? on-change))
    (assertion-violation 'options:define-option "not a procedure" on-change))
  (let ([symbol (%full-symbol module name)])
    (unless (check default)
      (assertion-violation 'options:define-option
        (format "the default ~s is not a valid value for ~s" default symbol)))
    (let ([o (or (hashtable-ref %options symbol #f)
                 (let ([slot (unbox %next-slot)] [key (scopes:make-key symbol)]
                       [file-key (scopes:make-key (string->symbol (format "~a file" symbol)))])
                   (set-box! %next-slot (fx+ slot 1))
                   (let ([o (%make-option symbol #f default check doc on-change #f key file-key slot default #f
                              (or (pair? (scopes:holding key)) (pair? (scopes:holding file-key)))
                              (pair? (scopes:holding file-key)) #f)])
                     (hashtable-set! %options symbol o)
                     o)))])
      (%option-owner-set! o (current-owner))
      (%option-default-set! o default)
      (%option-check-set! o check)
      (%option-doc-set! o doc)
      (%option-on-change-set! o on-change)
      (%option-set-set! o (owned:make symbol (lambda () (%dropped! o))))
      (%refresh! o)
      (%reject-kept-values! o)
      (case-lambda
        [() (%value o)]
        [(v) (assertion-violation symbol "an option is bound with options:with, not parameterize")]))))

(define (%register! procedure module name)
  (let ([o (hashtable-ref %options (%full-symbol module name) #f)])
    (%option-procedure-set! o procedure)
    (hashtable-set! %by-procedure procedure o)))

;; Settings and local values kept from before were checked only with the
;; previous check.
(define (%reject-kept-values! o)
  (define (rejected what value owner)
    (report (condition (make-warning) (make-who-condition 'options:define-option)
              (make-message-condition
                (format "~a ~s of ~s made by ~s fails its check; it is taken back"
                  what value (%option-symbol o) (owner-name owner))))))
  (for-each
    (lambda (e)
      (unless (%accepts? (%option-check o) (owned:entry-value e))
        (call-as-owner (owned:entry-owner e) (lambda () (owned:withdraw! (%option-set o) 'setting)))
        (rejected "the setting" (owned:entry-value e) (owned:entry-owner e))))
    (owned:key-entries (%option-set o) 'setting))
  (for-each
    (lambda (key what)
      (for-each
        (lambda (s)
          (let-values ([(kept failed) (partition (lambda (l) (or (not (owner-live? (%local-owner l)))
                                                                 (%accepts? (%option-check o) (%local-value l))))
                                                 (or (scopes:ref s key) '()))])
            (unless (null? failed)
              (scopes:set! s key kept)
              (for-each (lambda (l) (rejected what (%local-value l) (%local-owner l))) failed))))
        (scopes:holding key)))
    (list (%option-key o) (%option-file-key o))
    '("the local value" "the file-local value"))
  (%refresh! o))

(define-syntax define-option
  (lambda (x)
    (syntax-case x ()
      [(_ id default check) (identifier? #'id) #'(define-option id default check #f #f)]
      [(_ id default check doc) (identifier? #'id) #'(define-option id default check doc #f)]
      [(_ id default check doc on-change)
       (identifier? #'id)
       #'(begin
           (define-public id (%define-option (owner-name (current-owner)) 'id default check doc on-change))
           (define-values () (begin (%register! id (owner-name (current-owner)) 'id) (values))))]
      [_ (syntax-violation 'options:define-option "invalid syntax" x)])))

(define (option? v) (and (procedure? v) (hashtable-ref %by-procedure v #f) #t))

(hooks:define-hook changed "Called with an option and its new value whenever its on-change procedure would be.")

;; on-change runs as the option's module, which raises &unloaded if that
;; module is the one unloading; that is skipped.
(define (%notify o s v)
  (define (run)
    (let ([on-change (%option-on-change o)] [owner (%option-owner o)])
      (when on-change
        (guard (c [(cancelled? c) (raise c)] [#t (unless (unloaded? c) (report c))])
          (call-as-owner owner (lambda () (on-change v))))))
    (changed (%option-procedure o) v))
  (if (eq? (scopes:current) s)
      (run)
      (parameterize ([scopes:current s]) (run))))

(define (%dropped! o)
  (let ([before (%option-setting o)])
    (%refresh! o)
    (unless (eqv? before (%option-setting o))
      (%notify o #f (%option-setting o)))))

(define (%pairs who arguments)
  (let loop ([arguments arguments] [pairs '()])
    (cond
      [(null? arguments) (reverse pairs)]
      [(null? (cdr arguments)) (assertion-violation who "an option without a value" (car arguments))]
      [else
       (let ([o (%option-of who (car arguments))])
         (loop (cddr arguments) (cons (cons o (%checked who o (cadr arguments))) pairs)))])))

(define (%current-scope who)
  (or (scopes:current) (assertion-violation who "the current scope is #f")))

(define (%live-owner who)
  (let ([o (current-owner)])
    (unless (and o (owner-live? o)) (assertion-violation who "this code acts for no live owner" o))
    o))

;; Every option is set before any on-change runs, so each sees the others'
;; new values.
(define (%change! who s pairs change!)
  (unless (%on-main-thread?) (assertion-violation who "only the main thread makes changes"))
  (let* ([options (fold-right (lambda (p os) (if (memq (car p) os) os (cons (car p) os))) '() pairs)]
         [before (map (lambda (o) (%value-in o s)) options)])
    (call-with-cancellation-masked
      (lambda (restore)
        (for-each change! pairs)
        (for-each (lambda (o) (unless s (%refresh! o))) options)))
    (for-each (lambda (o before)
                (let ([after (%value-in o s)])
                  (unless (eqv? before after) (%notify o s after))))
              options before)))

(define (set! . arguments)
  (%change! 'options:set! #f (%pairs 'options:set! arguments)
    (lambda (p) (owned:add! (%option-set (car p)) 'setting (cdr p)))))

(define (unset! . options)
  (%change! 'options:unset! #f (map (lambda (o) (cons (%option-of 'options:unset! o) #f)) options)
    (lambda (p) (owned:withdraw! (%option-set (car p)) 'setting))))

(define (%put-local! s key owner item)
  (scopes:set! s key
    (let ([kept (remp (lambda (l) (eq? (%local-owner l) owner)) (or (scopes:ref s key) '()))])
      (if item (cons item kept) kept))))

(define (%set-locals! who option-key mark! arguments)
  (let ([s (%current-scope who)] [owner (%live-owner who)])
    (%change! who s (%pairs who arguments)
      (lambda (p)
        (mark! (car p))
        (%put-local! s (option-key (car p)) owner (%make-local owner (cdr p)))))))

(define (%mark-local! o) (%option-localized?-set! o #t))

(define (%mark-file-local! o)
  (%option-localized?-set! o #t)
  (%option-file-localized?-set! o #t))

(define (%unset-locals! who option-key options)
  (let ([s (%current-scope who)] [owner (%live-owner who)])
    (%change! who s (map (lambda (o) (cons (%option-of who o) #f)) options)
      (lambda (p) (%put-local! s (option-key (car p)) owner #f)))))

(define (set-local! . arguments) (%set-locals! 'options:set-local! %option-key %mark-local! arguments))

(define (unset-local! . options) (%unset-locals! 'options:unset-local! %option-key options))

(define (set-file-local! . arguments)
  (%set-locals! 'options:set-file-local! %option-file-key %mark-file-local! arguments))

(define (unset-file-local! . options) (%unset-locals! 'options:unset-file-local! %option-file-key options))

(define (default o) (%option-default (%option-of 'options:default o)))

(define (setting o) (%setting (%option-of 'options:setting o)))

(define (settings o)
  (map (lambda (e) (list (owner-name (owned:entry-owner e)) (owned:entry-value e)))
       (reverse (owned:key-entries (%option-set (%option-of 'options:settings o)) 'setting))))

(define (local? o)
  (let ([opt (%option-of 'options:local? o)] [s (scopes:current)])
    (and s
         (exists (lambda (key)
                   (let ([items (scopes:ref s key)])
                     (and items (exists (lambda (l) (owner-live? (%local-owner l))) items) #t)))
                 (list (%option-key opt) (%option-file-key opt))))))

(define (documentation o) (%option-doc (%option-of 'options:documentation o)))

;; Every option and value is checked before any is bound. The first
;; binding of an option named twice wins, as the innermost.
(define (%with options values thunk)
  (let* ([os (map (lambda (o) (%option-of 'options:with o)) options)]
         [vs (map (lambda (o v) (%checked 'options:with o v)) os values)])
    ((fold-left (lambda (inner o v) (lambda () (%bind o v inner))) thunk os vs))))

;; One binding, by far the most common, needs no lists.
(define (%with-one o v thunk)
  (let ([o (%option-of 'options:with o)])
    (%bind o (%checked 'options:with o v) thunk)))

(define-syntax with
  (syntax-rules ()
    [(_ ([o v]) b1 b2 ...) (%with-one o v (lambda () b1 b2 ...))]
    [(_ ([o v] ...) b1 b2 ...)
     (%with (list o ...) (list v ...) (lambda () b1 b2 ...))]))

;; Local values are not in owned's sets, so they are dropped here, after
;; the owner's own clean-up. A scope whose value the drop changes is
;; told, as a take-back of a setting is; the value before is read by the
;; layered rule with the unloading owner still counted, since a value of
;; its hidden by another layer changes nothing.
(advice-add! owner-unloading
  (lambda (next owner)
    (next owner)
    (vector-for-each
      (lambda (o)
        (when (%option-localized? o)
          (let ([key (%option-key o)] [file-key (%option-file-key o)])
            (define (owners? l) (eq? (%local-owner l) owner))
            (for-each
              (lambda (s)
                (let ([items (or (scopes:ref s key) '())] [file-items (or (scopes:ref s file-key) '())])
                  (when (or (exists owners? items) (exists owners? file-items))
                    (let ([before (%layered-local items file-items (lambda (x) (or (eq? x owner) (owner-live? x))))])
                      (when (exists owners? items) (scopes:set! s key (remp owners? items)))
                      (when (exists owners? file-items) (scopes:set! s file-key (remp owners? file-items)))
                      (let ([after (%value-in o s)])
                        (unless (or (not before) (eqv? (%local-value before) after))
                          (%notify o s after)))))))
              (fold-left (lambda (all s) (if (memq s all) all (cons s all)))
                         (scopes:holding key) (scopes:holding file-key))))))
      (hashtable-values %options))))
