#!tuna
(import (options) (ask) (git) (git-mode) (git-status-test) (git-test repositories))

(define (git! . arguments) (apply git-test/repositories:git! "repo" arguments))

(define (out . arguments) (apply git-status-test:git-out "repo" arguments))

(define (line . arguments) (let ([s (apply out arguments)]) (substring s 0 (- (string-length s) 1))))

(define (asked) (git-status-test:take-asked!))

(define (last-command repo) (git:command-arguments (car (reverse (git:commands repo)))))

(define (refresh! repo)
  (git-mode:refresh-repository repo)
  (git-status-test:settle!))

(define %files '())

(define %file-questions '())

(define (answer-file! . answers) (set! %files (append %files answers)))

(define (take-file-questions!) (let ([q (reverse %file-questions)]) (set! %file-questions '()) q))

(define %choices '())

(define (choose! . keys) (set! %choices (append %choices keys)))

(define %chosen '())

(define (take-chosen!) (let ([q (reverse %chosen)]) (set! %chosen '()) q))

(options:set! ask:file-name-reader
  (case-lambda
    [(question) (ask:file-name question "" #f)]
    [(question folder) (ask:file-name question folder #f)]
    [(question folder initial)
     (set! %file-questions (cons (list question folder initial) %file-questions))
     (let ([a (car %files)]) (set! %files (cdr %files)) a)]))

(options:set! ask:choice-reader
  (lambda (question choices)
    (set! %chosen (cons question %chosen))
    (let ([key (car %choices)]) (set! %choices (cdr %choices)) (cdr (assoc key choices)))))
