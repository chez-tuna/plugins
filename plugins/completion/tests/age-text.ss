(import (tuna) (test) (completion))

(define now (time-second (current-time 'time-utc)))

(define (at seconds) (make-time 'time-utc 0 seconds))

(test "completion:age-text writes how long ago a time was in two units for two weeks, then its date, as Marginalia writes an age"
  (check-equal? '("0s ago" "5s ago" "1m 30s ago" "2h 10m ago" "3d ago" "0s ago")
    (map (lambda (ago) (completion:age-text (at (- now ago)))) '(0 5 90 7800 259200 -30)))
  (let ([old (date->time-utc (make-date 0 0 0 12 15 1 2020 (date-zone-offset (current-date))))])
    (check-equal? "2020 Jan 15" (completion:age-text old)))
  (check-raises assertion-violation? (completion:age-text 5))
  (check-raises assertion-violation? (completion:age-text (make-time 'time-duration 0 5))))
