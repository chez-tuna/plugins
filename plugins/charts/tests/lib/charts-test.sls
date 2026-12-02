#!tuna
(import (tuna) (test-runner) (jobs) (sampler) (metrics))

(jobs:define-worker (ticking input emit receive)
  (import (timeseries))
  (let loop ()
    (receive)
    (emit (cons (timeseries-now) '()))
    (loop)))

(define %loads '(("a" . 0.25) ("b" . 0.5)))

(define (set-loads! loads) (set! %loads loads))

(define %readings 0)

(define (readings) %readings)

(define (%record time data)
  (set! %readings (+ %readings 1))
  (for-each (lambda (l) (metrics:record! load (list (car l)) (cdr l) time)) %loads)
  (metrics:record! heat '() 40.0 time))

(sampler:define-source ticks ticking (lambda () #f) %record)

(metrics:define-metric load (unit ratio) (labels name) (source ticks))

(metrics:define-metric heat (unit celsius) (source ticks))

(define (wanted-by-charts? source)
  (exists (lambda (w) (equal? (car w) '(charts))) (sampler:wants source)))

(define (wait-for-readings n)
  (let ([target (+ %readings n)])
    (test-runner:wait-until (lambda () (>= %readings target)))))

(define (%record-spare time data)
  (for-each (lambda (name) (metrics:record! spare (list name) 1.0 time)) '("x" "y")))

(sampler:define-source spares ticking (lambda () #f) %record-spare)

(metrics:define-metric spare (unit count) (labels name) (source spares))
