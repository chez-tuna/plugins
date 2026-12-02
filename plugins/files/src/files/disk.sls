(library (files disk)
  (export true-folders-path writable? readable? make-folders read-file read-file-literally revert-file revert-file-literally
          save-file fnv-basis look-at-file look-size look-binary?
          failure failure? failure-violation? failure-message failure-irritants failure-format?
          failure-base-condition same-file? inside-itself?
          check-rename rename-path copy-path delete-path trash-path make-new-folder
          contents-document contents-length contents-hash contents-format contents-missing?
          contents-folder-missing? contents-write-protected?
          disk-fingerprint
          decode-bytes encode-document line-hunks new-line plain-text-format text-format? text-format-bom? text-format-crlf?
          text-format-literal?)
  (import (chezscheme) (document) (sequence-diff) (files attributes) (files system) (files paths))

  ;; Each call that can wait on a slow or network file system lets other
  ;; threads collect meanwhile, so it takes no Scheme string: memory it
  ;; gets is foreign.
  (define c-access
    (begin
      (load-shared-object #f)
      (foreign-procedure __collect_safe "access" (uptr int) int)))
  (define c-open (foreign-procedure __collect_safe "open" (uptr int) int))
  (define c-fsync (foreign-procedure __collect_safe "fsync" (int) int))
  (define c-close (foreign-procedure "close" (int) int))
  (define c-geteuid (foreign-procedure "geteuid" () unsigned-32))
  (define c-rename (foreign-procedure __collect_safe __errno "rename" (uptr uptr) int))
  (define c-symlink (foreign-procedure __collect_safe __errno "symlink" (uptr uptr) int))
  (define c-utimensat (foreign-procedure __collect_safe "utimensat" (int uptr uptr int) int))

  (define (join folder name)
    (if (and (fx> (string-length folder) 0)
             (char=? (string-ref folder (fx- (string-length folder) 1)) #\/))
        (string-append folder name)
        (string-append folder "/" name)))

  ;; A symbolic link is renamed, copied or deleted itself, so only the
  ;; folders above it are resolved.
  (define (true-folders-path path)
    (let ([name (path-last path)])
      (if (member name '("" "." ".."))
          (true-path path)
          (join (true-path (let ([folder (path-parent path)]) (if (string=? folder "") "." folder))) name))))

  (define read-access 4)
  (define write-access 2)

  (define (readable? path)
    (fx= (call-with-c-string path (lambda (p) (c-access p read-access))) 0))

  (define (writable? path)
    (fx= (call-with-c-string path (lambda (p) (c-access p write-access))) 0))

  (define fnv-basis 2166136261)

  (define (fnv bv start end h)
    (let loop ([i start] [h h])
      (if (fx= i end)
          h
          (loop (fx+ i 1) (fxand (fx* (fxxor h (bytevector-u8-ref bv i)) 16777619) #xFFFFFFFF)))))

  (define-condition-type &same-file &i/o-filename make-same-file same-file?)

  (define-condition-type &inside-itself &i/o-filename make-inside-itself inside-itself?)

  ;; Irritants cross to the main thread as text, since a job sends only
  ;; plain data. A violation stays one, so a defect here does not pass for
  ;; a disk error. The main thread formats the message, so that it names
  ;; paths as the user's questions do; it is marked a format only when it
  ;; formats with the irritants as sent, so formatting there cannot fail.
  (define (failure c)
    (define (plain x) (if (or (string? x) (symbol? x) (number? x)) x (format "~s" x)))
    (cond
      [(not (condition? c)) (list 'failed #f (format "non-condition value ~s" c) '() #f #f #f)]
      [else
       (let ([message (if (message-condition? c) (condition-message c) "failed")]
             [irritants (if (and (irritants-condition? c) (list? (condition-irritants c)))
                            (map plain (condition-irritants c))
                            '())])
         (list 'failed (violation? c) message irritants
               (and (format-condition? c) (guard (e [#t #f]) (apply format message irritants) #t))
               (and (i/o-filename-error? c) (plain (i/o-error-filename c)))
               (cond
                 [(i/o-file-already-exists-error? c) 'already-exists]
                 [(i/o-file-does-not-exist-error? c) 'does-not-exist]
                 [(same-file? c) 'same-file]
                 [(inside-itself? c) 'inside-itself]
                 [(document:not-text-condition? c) 'not-text]
                 [else #f])))]))

  (define (failure? v) (and (pair? v) (eq? (car v) 'failed)))
  (define (failure-violation? f) (cadr f))
  (define (failure-message f) (caddr f))
  (define (failure-irritants f) (cadddr f))
  (define (failure-format? f) (list-ref f 4))
  (define (failure-filename f) (list-ref f 5))
  (define (failure-kind f) (list-ref f 6))

  (define (failure-base-condition f)
    (let ([filename (failure-filename f)])
      (cond
        [(failure-violation? f) (make-assertion-violation)]
        [(eq? (failure-kind f) 'not-text) (document:make-not-text-condition)]
        [(not filename) (make-i/o-error)]
        [else
         (case (failure-kind f)
           [(already-exists) (make-i/o-file-already-exists-error filename)]
           [(does-not-exist) (make-i/o-file-does-not-exist-error filename)]
           [(same-file) (make-same-file filename)]
           [(inside-itself) (make-inside-itself filename)]
           [else (make-i/o-filename-error filename)])])))

  (define (read-bytes path)
    (let ([bytes (call-with-port (open-file-input-port path) get-bytevector-all)])
      (if (eof-object? bytes) (make-bytevector 0) bytes)))

  (define (check-not-folder path)
    (when (file-directory? path)
      (raise (condition (make-i/o-filename-error path) (make-message-condition "is a folder")
                        (make-irritants-condition (list path))))))

  (define (bom? bytes)
    (and (fx>= (bytevector-length bytes) 3)
         (fx= (bytevector-u8-ref bytes 0) #xEF)
         (fx= (bytevector-u8-ref bytes 1) #xBB)
         (fx= (bytevector-u8-ref bytes 2) #xBF)))

  (define (crlf? bytes start)
    (let ([n (bytevector-length bytes)])
      (let loop ([i start] [seen #f])
        (cond
          [(fx= i n) seen]
          [(fx= (bytevector-u8-ref bytes i) 10)
           (and (fx> i start) (fx= (bytevector-u8-ref bytes (fx- i 1)) 13) (loop (fx+ i 1) #t))]
          [else (loop (fx+ i 1) seen)]))))

  (define (text-bytes bytes start crlf)
    (let ([n (bytevector-length bytes)])
      (cond
        [crlf
         (let* ([lines (let loop ([i start] [k 0])
                         (cond
                           [(fx= i n) k]
                           [(fx= (bytevector-u8-ref bytes i) 10) (loop (fx+ i 1) (fx+ k 1))]
                           [else (loop (fx+ i 1) k)]))]
                [out (make-bytevector (fx- (fx- n start) lines))])
           (let loop ([i start] [j 0])
             (unless (fx= i n)
               (let ([b (bytevector-u8-ref bytes i)])
                 (if (and (fx= b 13) (fx< (fx+ i 1) n) (fx= (bytevector-u8-ref bytes (fx+ i 1)) 10))
                     (loop (fx+ i 1) j)
                     (begin (bytevector-u8-set! out j b) (loop (fx+ i 1) (fx+ j 1)))))))
           out)]
        [(fx= start 0) bytes]
        [else
         (let ([out (make-bytevector (fx- n start))])
           (bytevector-copy! bytes start out 0 (fx- n start))
           out)])))

  (define (text-document bytes)
    (document:replace (document:from-datum '(buffers:text ())) 1 1 (document:from-utf8 bytes)))

  ;; A file's contents as read, a vector since a job sends plain data only.
  (define (make-contents doc length hash format missing folder-missing write-protected)
    (vector doc length hash format missing folder-missing write-protected))
  (define (contents-document c) (vector-ref c 0))
  (define (contents-length c) (vector-ref c 1))
  (define (contents-hash c) (vector-ref c 2))
  (define (contents-format c) (vector-ref c 3))
  (define (contents-missing? c) (vector-ref c 4))
  (define (contents-folder-missing? c) (vector-ref c 5))
  (define (contents-write-protected? c) (vector-ref c 6))

  ;; A text format is plain data, so a job can take and return one.
  (define (make-text-format bom crlf literal) (vector 'text-format bom crlf literal))
  (define (text-format? v)
    (and (vector? v) (fx= (vector-length v) 4) (eq? (vector-ref v 0) 'text-format)
         (boolean? (vector-ref v 1)) (boolean? (vector-ref v 2)) (boolean? (vector-ref v 3))))
  (define (text-format-bom? f) (vector-ref f 1))
  (define (text-format-crlf? f) (vector-ref f 2))
  (define (text-format-literal? f) (vector-ref f 3))
  (define plain-text-format (make-text-format #f #f #f))
  (define literal-text-format (make-text-format #f #f #t))

  ;; A text version's mark and line ends are read from its own bytes, not
  ;; taken from FORMAT, since a version of a file may differ from the
  ;; buffer's in them, and only bytes decoded as they were found encode
  ;; back to the same bytes.
  (define decode-bytes
    (case-lambda
      [(bytes) (decode-bytes bytes plain-text-format)]
      [(bytes format)
       (unless (bytevector? bytes)
         (assertion-violation 'decode-bytes "not a bytevector" bytes))
       (unless (text-format? format)
         (assertion-violation 'decode-bytes "not a text format" format))
       (if (text-format-literal? format)
           (values (text-document (latin-1->utf8 bytes)) literal-text-format)
           (let* ([bom (bom? bytes)]
                  [start (if bom 3 0)]
                  [crlf (crlf? bytes start)])
             (values (text-document (text-bytes bytes start crlf)) (make-text-format bom crlf #f))))]))

  (define (decode bytes format write-protected)
    (let-values ([(doc format) (decode-bytes bytes format)])
      (make-contents doc
                     (bytevector-length bytes)
                     (fnv bytes 0 (bytevector-length bytes) fnv-basis)
                     format
                     #f
                     #f
                     write-protected)))

  ;; Latin-1 gives every byte a character of its own, so any bytes read
  ;; as one character each, and none becomes a node.
  (define (latin-1->utf8 bytes)
    (let* ([n (bytevector-length bytes)]
           [high (let loop ([i 0] [k 0])
                   (if (fx= i n) k (loop (fx+ i 1) (if (fx< (bytevector-u8-ref bytes i) #x80) k (fx+ k 1)))))]
           [out (make-bytevector (fx+ n high))])
      (let loop ([i 0] [j 0])
        (if (fx= i n)
            out
            (let ([b (bytevector-u8-ref bytes i)])
              (if (fx< b #x80)
                  (begin (bytevector-u8-set! out j b) (loop (fx+ i 1) (fx+ j 1)))
                  (begin
                    (bytevector-u8-set! out j (fxior #xC0 (fxsrl b 6)))
                    (bytevector-u8-set! out (fx+ j 1) (fxior #x80 (fxand b #x3F)))
                    (loop (fx+ i 1) (fx+ j 2)))))))))

  ;; Git's rule, buffer_is_binary in xdiff-interface.c.
  (define prefix-length 8000)

  (define (binary-prefix? prefix)
    (let ([n (bytevector-length prefix)])
      (let loop ([i 0]) (and (fx< i n) (or (fx= (bytevector-u8-ref prefix i) 0) (loop (fx+ i 1)))))))

  (define (look-at-file path)
    (and (file-regular? path) (readable? path)
         (call-with-port (open-file-input-port path)
           (lambda (port)
             (let ([prefix (get-bytevector-n port prefix-length)])
               (cons (file-length port) (and (bytevector? prefix) (binary-prefix? prefix))))))))

  (define (look-size look) (car look))
  (define (look-binary? look) (cdr look))

  (define (read-file-as path format)
    (check-not-folder path)
    (if (file-exists? path)
        (decode (read-bytes path) format (not (writable? path)))
        (let ([folder (path-parent path)])
          (make-contents (text-document (make-bytevector 0)) 0 fnv-basis format #t (not (file-directory? folder))
                         (and (file-directory? folder) (not (writable? folder)))))))

  (define (read-file path) (read-file-as path plain-text-format))

  (define (read-file-literally path) (read-file-as path literal-text-format))

  (define (char-token doc i)
    (let loop ([p (document:position doc i (document:unit characters))])
      (let ([t (document:token doc p)])
        (if (or (char? t) (document:atom? t))
            (values t p)
            (loop (fx+ p 1))))))

  ;; Atoms read as U+FFFC, so two of them, or an atom and the character,
  ;; are the same only if their tokens are.
  (define (same-object? old i new j)
    (let-values ([(a pa) (char-token old i)] [(b pb) (char-token new j)])
      (or (and (char? a) (char? b))
          (and (document:node? a) (document:node? b)
               (equal? (document:datums (document:slice old pa (fx+ pa 1)))
                       (document:datums (document:slice new pb (fx+ pb 1))))))))

  (define (line-bounds s)
    (let ([n (string-length s)])
      (let loop ([i 0] [starts '(0)])
        (cond
          [(fx= i n) (list->vector (reverse (if (fx= (car starts) n) starts (cons n starts))))]
          [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (cons (fx+ i 1) starts))]
          [else (loop (fx+ i 1) starts)]))))

  ;; Chez's string-hash reads a long string's ends and a sample of its
  ;; middle, so lines that differ only in their middle, as generated data
  ;; often do, would all collide.
  (define (line-hash line)
    (let ([n (string-length line)])
      (let loop ([i 0] [h fnv-basis])
        (if (fx= i n)
            h
            (loop (fx+ i 1) (fxand (fx* (fxxor h (char->integer (string-ref line i))) 16777619) #xFFFFFFFF))))))

  (define (make-line-numbers) (make-hashtable line-hash string=?))

  ;; An atom reads as U+FFFC, so a line holding one is keyed by the atom's
  ;; datum too: two lines are the same only if their atoms are.
  (define (line-key doc s start end)
    (if (let loop ([i start]) (and (fx< i end) (or (char=? (string-ref s i) #\xFFFC) (loop (fx+ i 1)))))
        (let-values ([(out extract) (open-string-output-port)])
          (do ([i start (fx+ i 1)]) ((fx= i end) (extract))
            (let ([c (string-ref s i)])
              (write-char c out)
              (when (char=? c #\xFFFC)
                (let-values ([(t p) (char-token doc i)])
                  (when (document:node? t)
                    (write (document:datums (document:slice doc p (fx+ p 1))) out)))))))
        (substring s start end)))

  ;; Each distinct line is numbered, so lines compare as fixnums.
  (define (line-ids doc s bounds numbers)
    (let* ([count (fx- (vector-length bounds) 1)] [ids (make-vector count)])
      (do ([k 0 (fx+ k 1)]) ((fx= k count) ids)
        (let ([line (line-key doc s (vector-ref bounds k) (vector-ref bounds (fx+ k 1)))])
          (vector-set! ids k
            (or (hashtable-ref numbers line #f)
                (let ([id (hashtable-size numbers)])
                  (hashtable-set! numbers line id)
                  id)))))))

  (define (line-hunks old new)
    (unless (document? old)
      (assertion-violation 'line-hunks "not a document" old))
    (unless (document? new)
      (assertion-violation 'line-hunks "not a document" new))
    (let* ([a (document:text old)]
           [b (document:text new)]
           [numbers (make-line-numbers)])
      (map (lambda (h) (list (hunk-old-start h) (hunk-old-end h) (hunk-new-start h) (hunk-new-end h)))
           (vector-diff (line-ids old a (line-bounds a) numbers) (line-ids new b (line-bounds b) numbers) fx=))))

  ;; A line inside a change keeps its place in it, as far as the change
  ;; reaches on the new side, and says it was changed.
  (define (new-line hunks line)
    (let loop ([hunks hunks] [shift 0])
      (if (null? hunks)
          (values (fx+ line shift) #f)
          (let* ([h (car hunks)] [os (car h)] [oe (cadr h)] [ns (caddr h)] [ne (cadddr h)])
            (cond
              [(fx< line os) (values (fx+ line shift) #f)]
              [(fx< line oe) (values (fx+ ns (fxmin (fx- line os) (fxmax 0 (fx- ne ns 1)))) #t)]
              [else (loop (cdr hunks) (fx+ shift (fx- (fx- ne ns) (fx- oe os))))])))))

  (define (changed-hunks old new)
    (let* ([a (document:text old)]
           [b (document:text new)]
           [a-bounds (line-bounds a)]
           [b-bounds (line-bounds b)]
           [numbers (make-line-numbers)]
           [a-ids (line-ids old a a-bounds numbers)]
           [b-ids (line-ids new b b-bounds numbers)])
      (define (same? i j)
        (let ([c (string-ref a i)])
          (and (char=? c (string-ref b j))
               (or (not (char=? c #\xFFFC)) (same-object? old i new j)))))
      (define (position doc k)
        (fxmax 1 (document:position doc k (document:unit characters))))
      (define (narrowed start end new-start new-end)
        (let* ([m (fxmin (fx- end start) (fx- new-end new-start))]
               [prefix (let loop ([i 0]) (if (and (fx< i m) (same? (fx+ start i) (fx+ new-start i))) (loop (fx+ i 1)) i))]
               [suffix (let loop ([k 0])
                         (if (and (fx< k (fx- m prefix)) (same? (fx- end (fx+ k 1)) (fx- new-end (fx+ k 1))))
                             (loop (fx+ k 1))
                             k))])
          (list (position old (fx+ start prefix)) (position old (fx- end suffix))
                (position new (fx+ new-start prefix)) (position new (fx- new-end suffix)))))
      (filter (lambda (h) (not (and (fx= (car h) (cadr h)) (fx= (caddr h) (cadddr h)))))
        (map (lambda (h)
               (narrowed (vector-ref a-bounds (hunk-old-start h)) (vector-ref a-bounds (hunk-old-end h))
                         (vector-ref b-bounds (hunk-new-start h)) (vector-ref b-bounds (hunk-new-end h))))
             (vector-diff a-ids b-ids fx=)))))

  (define (revert path old format)
    (check-not-folder path)
    (unless (file-exists? path)
      (raise (condition (make-i/o-file-does-not-exist-error path) (make-message-condition "no such file")
                        (make-irritants-condition (list path)))))
    (let ([contents (decode (read-bytes path) format (not (writable? path)))])
      (cons contents (changed-hunks old (contents-document contents)))))

  (define (revert-file path old) (revert path old plain-text-format))

  (define (revert-file-literally path old) (revert path old literal-text-format))

  (define (encode-document doc format)
    (unless (document? doc)
      (assertion-violation 'encode-document "not a document" doc))
    (unless (text-format? format)
      (assertion-violation 'encode-document "not a text format" format))
    (encode doc format))

  (define (encode doc format)
    (if (text-format-literal? format) (encode-literally doc) (encode-text doc format)))

  ;; A raw byte comes as a chunk of its own, the one way a lone byte from
  ;; #x80 up arrives; a character past U+00FF has no byte to be written as.
  (define (encode-literally doc)
    (let-values ([(out extract) (open-bytevector-output-port)])
      (define (no-byte! bv i)
        (let* ([b (bytevector-u8-ref bv i)]
               [c (string-ref (utf8->string (bytevector-slice bv i (fx+ i (cond [(fx< b #xE0) 2] [(fx< b #xF0) 3] [else 4])))) 0)])
          (raise (condition (make-i/o-encoding-error out c) (make-format-condition)
                            (make-message-condition "~a is no byte, and a file read literally holds bytes only")
                            (make-irritants-condition (list (string c)))))))
      (document:for-each-utf8-chunk doc 0 (document:length doc)
        (lambda (bv start end)
          (if (and (fx= (fx- end start) 1) (fx>= (bytevector-u8-ref bv start) #x80))
              (put-u8 out (bytevector-u8-ref bv start))
              (let loop ([i start])
                (when (fx< i end)
                  (let ([b (bytevector-u8-ref bv i)])
                    (cond
                      [(fx< b #x80) (put-u8 out b) (loop (fx+ i 1))]
                      [(fx<= b #xC3)
                       (put-u8 out (fxior (fxsll (fxand b #x03) 6) (fxand (bytevector-u8-ref bv (fx+ i 1)) #x3F)))
                       (loop (fx+ i 2))]
                      [else (no-byte! bv i)])))))))
      (extract)))

  (define (bytevector-slice bv start end)
    (let ([out (make-bytevector (fx- end start))])
      (bytevector-copy! bv start out 0 (fx- end start))
      out))

  (define (encode-text doc format)
    (let-values ([(out extract) (open-bytevector-output-port)] [(crlf) (text-format-crlf? format)])
      (when (text-format-bom? format) (put-bytevector out #vu8(#xEF #xBB #xBF)))
      (document:for-each-utf8-chunk doc 0 (document:length doc)
        (lambda (bv start end)
          (if crlf
              (let loop ([i start] [from start])
                (cond
                  [(fx= i end) (put-bytevector out bv from (fx- end from))]
                  [(fx= (bytevector-u8-ref bv i) 10)
                   (put-bytevector out bv from (fx- i from))
                   (put-bytevector out #vu8(13 10))
                   (loop (fx+ i 1) (fx+ i 1))]
                  [else (loop (fx+ i 1) from)]))
              (put-bytevector out bv start (fx- end start)))))
      (extract)))

  (define (disk-fingerprint path)
    (and (file-exists? path)
         (let ([bytes (read-bytes path)])
           (list (bytevector-length bytes) (fnv bytes 0 (bytevector-length bytes) fnv-basis)))))

  (define (flush! port path)
    (flush-output-port port)
    (unless (fx= (c-fsync (port-file-descriptor port)) 0)
      (raise (condition (make-i/o-write-error) (make-message-condition "cannot write to disk")
                        (make-irritants-condition (list path))))))

  (define (write-bytes! port path bytes)
    (dynamic-wind
      void
      (lambda () (put-bytevector port bytes) (flush! port path))
      (lambda () (close-port port))))

  (define (write-in-place! path bytes)
    (write-bytes! (open-file-output-port path (file-options no-fail)) path bytes))

  ;; Some file systems cannot flush a folder; the file itself is flushed.
  (define (flush-folder! folder)
    (let ([fd (call-with-c-string folder (lambda (p) (c-open p 0)))])
      (when (fx>= fd 0)
        (c-fsync fd)
        (c-close fd))))

  ;; The temporary name carries the process and thread, since two Tunas,
  ;; or two jobs, may save one file at once.
  (define (write-by-rename! path bytes)
    (let* ([folder (path-parent path)]
           [temporary (join folder (format ".~a.tuna-~a-~a" (path-last path) (get-process-id) (get-thread-id)))]
           [port (guard (c [(i/o-file-protection-error? c) #f])
                   (open-file-output-port temporary (file-options no-fail)))])
      (and port
           (begin
             ;; The mode is set before any byte is written, so a private
             ;; file's text is never readable under the default mode.
             (guard (c [#t (close-port port) (delete-file temporary #f) (raise c)])
               (when (file-exists? path) (chmod temporary (get-mode path)))
               (write-bytes! port temporary bytes)
               (rename-file temporary path))
             (flush-folder! folder)
             #t))))

  ;; Renaming over a file with other hard links would split them, and the
  ;; new file would belong to the user rather than the file's owner.
  (define (in-place? path)
    (let ([attributes (guard (c [(i/o-error? c) #f]) (read-file-attributes (true-path path)))])
      (and attributes
           (or (> (file-attributes-links attributes) 1)
               (not (= (file-attributes-uid attributes) (c-geteuid)))))))

  (define (make-folders folder)
    (unless (file-exists? folder)
      (make-folders (path-parent folder))
      (mkdir folder))
    #t)

  (define (save-file path doc format)
    (let ([folder (path-parent path)])
      (unless (file-directory? folder)
        (raise (condition (make-i/o-file-does-not-exist-error folder) (make-message-condition "no such folder")
                          (make-irritants-condition (list folder)))))
      (check-not-folder path)
      (let ([bytes (encode doc format)])
        (unless (and (not (and (file-exists? path) (in-place? path)))
                     (write-by-rename! path bytes))
          (write-in-place! path bytes))
        (list (bytevector-length bytes) (fnv bytes 0 (bytevector-length bytes) fnv-basis)))))

  (define (inside? path folder)
    (let ([n (string-length folder)])
      (or (string=? path folder)
          (and (fx> (string-length path) n) (string=? (substring path 0 n) folder)
               (char=? (string-ref path n) #\/)))))

  (define (check-not-inside who from to)
    (cond
      [(string=? to from)
       (raise (condition (make-same-file to) (make-who-condition who)
                         (make-message-condition "the same file") (make-irritants-condition (list from))))]
      [(inside? to from)
       (raise (condition (make-inside-itself to) (make-who-condition who)
                         (make-message-condition "cannot put a folder inside itself")
                         (make-irritants-condition (list from to))))]))

  (define (check-absent who path replace?)
    (when (and (not replace?) (file-exists? path #f))
      (raise (condition (make-i/o-file-already-exists-error path) (make-who-condition who)
                        (make-message-condition "file exists") (make-irritants-condition (list path))))))

  (define enotdir 20)
  (define eisdir 21)
  (define exdev 18)
  (define enotempty 39)

  ;; rename(2) replaces only a file by a file and an empty folder by a
  ;; folder, so every rename refuses the rest before it moves anything.
  (define (check-replaceable from to)
    (when (file-exists? to #f)
      (let ([folder? (file-directory? from #f)] [target-folder? (file-directory? to #f)])
        (cond
          [(and folder? (not target-folder?)) (raise-system-failure 'rename-path from enotdir)]
          [(and target-folder? (not folder?)) (raise-system-failure 'rename-path from eisdir)]
          [(and target-folder? (pair? (directory-list to))) (raise-system-failure 'rename-path from enotempty)]))))

  (define (check-rename from to replace?)
    (check-not-inside 'rename-path from to)
    (check-absent 'rename-path to replace?)
    (check-replaceable from to))

  ;; Copying onto a folder would merge into it, so the target goes first.
  (define (clear-target! to)
    (when (file-exists? to #f)
      (delete-path to)))

  ;; Across file systems rename(2) fails, and the file is copied, then
  ;; deleted, as mv does. moved is called once to holds the whole file,
  ;; before the deletion, which a cancel can stop part way.
  (define (rename-path from to replace? moved)
    (check-rename from to replace?)
    (let-values ([(result errno)
                  (call-with-c-string from
                    (lambda (f) (call-with-c-string to (lambda (t) (c-rename f t)))))])
      (cond
        [(fx= result 0) (moved) #t]
        [(fx= errno exdev)
         (clear-target! to)
         (copy-path from to #f)
         (moved)
         (delete-path from)]
        [else (raise-system-failure 'rename-path from errno)])))

  (define at-fdcwd -100)
  (define at-symlink-nofollow #x100)
  (define utime-omit (fx- (fxsll 1 30) 2))

  (define (set-modified! path seconds)
    (call-with-buffer 32
      (lambda (times)
        (foreign-set! 'integer-64 times 0 0)
        (foreign-set! 'integer-64 times 8 utime-omit)
        (foreign-set! 'integer-64 times 16 seconds)
        (foreign-set! 'integer-64 times 24 0)
        (call-with-c-string path (lambda (p) (c-utimensat at-fdcwd p times at-symlink-nofollow))))))

  (define copy-chunk 65536)

  (define (copy-bytes! from to replace?)
    (call-with-port (open-file-input-port from)
      (lambda (in)
        (call-with-port (open-file-output-port to (if replace? (file-options no-fail) (file-options)))
          (lambda (out)
            (let ([chunk (make-bytevector copy-chunk)])
              (let loop ()
                (let ([n (get-bytevector-n! in chunk 0 copy-chunk)])
                  (unless (eof-object? n)
                    (put-bytevector out chunk 0 n)
                    (loop))))))))))

  (define (copy-path from to replace?)
    (check-not-inside 'copy-path from to)
    (let copy ([from from] [to to])
      (let ([attributes (read-file-attributes from)])
        (let ([type (file-attributes-type attributes)])
          (cond
            [(eq? type (file-type folder))
             (if (file-exists? to #f)
                 (unless (and replace? (file-directory? to #f))
                   (check-absent 'copy-path to #f))
                 (mkdir to))
             (for-each (lambda (name) (copy (join from name) (join to name)))
                       (list-sort string<? (directory-list from)))
             (chmod to (file-attributes-mode attributes))]
            [(eq? type (file-type link))
             (check-absent 'copy-path to replace?)
             (when (file-exists? to #f)
               (if (file-directory? to #f)
                   (raise-system-failure 'copy-path to eisdir)
                   (delete-file to #t)))
             (let-values ([(result errno)
                           (call-with-c-string (file-attributes-target attributes)
                             (lambda (target) (call-with-c-string to (lambda (p) (c-symlink target p)))))])
               (unless (fx= result 0)
                 (raise-system-failure 'copy-path to errno)))]
            [(eq? type (file-type other))
             (raise (condition (make-i/o-filename-error from) (make-who-condition 'copy-path)
                               (make-message-condition "cannot copy a special file")
                               (make-irritants-condition (list from))))]
            [else
             (copy-bytes! from to replace?)
             (chmod to (file-attributes-mode attributes))])
          (set-modified! to (file-attributes-modified attributes)))))
    #t)

  (define (delete-path path)
    (let delete ([path path])
      (if (file-directory? path #f)
          (begin
            (for-each (lambda (name) (delete (join path name))) (directory-list path))
            (delete-directory path #t))
          (delete-file path #t)))
    #t)

  (define (two-digits n) (if (< n 10) (format "0~a" n) (number->string n)))

  (define (trash-date)
    (let ([d (current-date)])
      (format "~a-~a-~aT~a:~a:~a" (date-year d) (two-digits (date-month d)) (two-digits (date-day d))
              (two-digits (date-hour d)) (two-digits (date-minute d)) (two-digits (date-second d)))))

  (define (percent-encoded path)
    (let-values ([(out extract) (open-string-output-port)])
      (bytevector-for-each
        (lambda (b)
          (let ([c (integer->char b)])
            (if (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\/ #\- #\_ #\. #\~)))
                (put-char out c)
                (put-string out (string-append "%" (string-upcase (if (< b 16) (format "0~x" b) (format "~x" b))))))))
        (string->utf8 path))
      (extract)))

  (define (bytevector-for-each proc bv)
    (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bv)))
      (proc (bytevector-u8-ref bv i))))

  (define (trash-folder)
    (let ([data (let ([xdg (getenv "XDG_DATA_HOME")])
                  (if (and xdg (fx> (string-length xdg) 0)) xdg (join (or (getenv "HOME") "/") ".local/share")))])
      (join data "Trash")))

  ;; The info file is made first and exclusively, so two trashings of
  ;; files with one name never take the same name, as the freedesktop.org
  ;; trash specification asks.
  (define (trash-path path)
    (let* ([trash (trash-folder)] [files (join trash "files")] [info (join trash "info")])
      (for-each (lambda (folder)
                  (unless (file-exists? folder)
                    (make-folders folder)
                    (chmod folder #o700)))
                (list trash files info))
      (let loop ([n 1])
        (let* ([name (if (fx= n 1) (path-last path) (format "~a.~a" (path-last path) n))]
               [info-file (join info (string-append name ".trashinfo"))]
               [port (and (not (file-exists? (join files name) #f))
                          (guard (c [(i/o-file-already-exists-error? c) #f])
                            (open-file-output-port info-file (file-options) (buffer-mode block) (native-transcoder))))])
          (if port
              (begin
                (call-with-port port
                  (lambda (port)
                    (put-string port (format "[Trash Info]\nPath=~a\nDeletionDate=~a\n" (percent-encoded path) (trash-date)))))
                (guard (c [#t (delete-file info-file #f) (raise c)])
                  (rename-path path (join files name) #f void))
                #t)
              (loop (fx+ n 1)))))))

  (define (make-new-folder path)
    (check-absent 'make-new-folder path #f)
    (make-folders path)))
