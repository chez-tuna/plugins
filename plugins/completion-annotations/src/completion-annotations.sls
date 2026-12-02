#!tuna
(import (completion) (commands) (keys) (buffers) (document) (files) (faces) (web) (tables))


;; A command defined at the top level is a plain procedure, with no
;; documentation the kernel keeps.
(define (%command-documentation command)
  (guard (c [(assertion-violation? c) #f])
    (definition-documentation command)))
(define (%first-line s)
  (let ([n (string-length s)])
    (let loop ([i 0])
      (cond
        [(fx= i n) s]
        [(char=? (string-ref s i) #\newline) (substring s 0 i)]
        [else (loop (fx+ i 1))]))))

;; keys:where-is walks every keymap, so each command's keys are looked up
;; once per session, and only for the rows drawn.
(define (command session)
  (let ([client (web:current-client)] [found (make-eq-hashtable)])
    (lambda (cmd details)
      (let ([keys (or (eq-hashtable-ref found cmd #f)
                      (let ([k (if (commands:command? cmd)
                                   (let ([all (keys:where-is client cmd)]) (if (pair? all) (car all) ""))
                                   "")])
                        (eq-hashtable-set! found cmd k)
                        k))]
            [doc (and (commands:command? cmd) (%command-documentation cmd))])
        (list (cons faces:keyword keys) (cons faces:shadow (if doc (%first-line doc) "")))))))

(define (buffer session)
  (lambda (b details)
    (if (buffers:live? b)
        (list (cons faces:shadow (number->string (%characters b)))
              (cons faces:shadow (let ([path (files:path b)]) (if path (files:abbreviated-path path) ""))))
        '())))

(define (%characters b)
  (let ([doc (buffers:document b)])
    (document:offset doc (fx- (document:length doc) 1) (document:unit characters))))

;; As Emacs's file-size-human-readable, so sizes read as ls -lh writes
;; them.
(define (%size-text bytes)
  (let loop ([size (inexact bytes)] [units '("" "k" "M" "G" "T" "P" "E")])
    (if (and (>= size 1024.) (pair? (cdr units)))
        (loop (/ size 1024.) (cdr units))
        (let ([fraction (- size (floor size))])
          (if (and (< size 10.) (>= fraction .05) (< fraction .95))
              (format "~,1f~a" size (car units))
              (format "~a~a" (exact (round size)) (car units)))))))

(define (file session)
  (lambda (path details)
    (if (pair? details)
        (list (cons faces:shadow (%size-text (car details)))
              (cons faces:shadow (completion:age-text (make-time 'time-utc 0 (cdr details)))))
        '())))

(define (kind session)
  (lambda (value details)
    (if (symbol? details) (list (cons faces:shadow (symbol->string details))) '())))

(tables:set! completion:annotators completion:command-category command)
(tables:set! completion:annotators completion:buffer-category buffer)
(tables:set! completion:annotators completion:file-category file)
(tables:set! completion:annotators completion:relative-file-category file)
(tables:set! completion:annotators completion:name-category kind)
(tables:set! completion:annotators completion:identifier-category kind)
