(import (tuna) (test) (monitor) (charts) (haml))

;; Panels sized as this machine's built-in ones were when the design's
;; mock measured them: CPU with two rows of cores, memory and network with
;; one more row each at their full tier, disks with four mounts.
(define (chart) (charts:chart (series (lambda () '()))))
(define (key-row) (haml (:div)))
(define (lines n) (lambda (columns) (cons n (haml (:div)))))

(define cpu (monitor:panel (title "cpu") (key-row key-row) (floor-extra (lines 2)) (charts (chart)) (weight 32) (span)))
(define mem (monitor:panel (title "mem") (key-row key-row) (full-extra (lines 1)) (charts (chart)) (weight 40)))
(define net (monitor:panel (title "net") (key-row key-row) (full-extra (lines 1)) (charts (chart)) (weight 28)))
(define disks (monitor:panel (title "disks") (key-row key-row)
                (full-extra (lambda (columns) (and (>= columns 47) (cons 4 (haml (:div))))))
                (charts (chart)) (weight 40)))
(define temps (monitor:panel (title "temps") (key-row key-row) (charts (chart)) (weight 20)))
(define press (monitor:panel (title "press") (key-row key-row) (charts (chart)) (weight 20)))

(define shown (list cpu mem net disks temps press))

(define names (list (cons cpu "cpu") (cons mem "mem") (cons net "net") (cons disks "disks") (cons temps "temps")
                    (cons press "press")))

;; As the mock's output writes a panel: name, lines, + for the full tier.
(define (placed-text entry)
  (format "~a:~a~a" (cdr (assq (car entry) names)) (cadr entry) (if (caddr entry) "+" "")))

(define (fitted columns rows phone?)
  (let-values ([(k placed) (monitor:fit shown columns rows phone?)])
    (cons k (map placed-text placed))))

;; Each row: the size and text scale the mock rendered, its C and R, and
;; the k and panels of its output (research's probe-output.txt).
(define table
  '(("1920x1080 -2" 145 57 3 "cpu:8" "mem:7+" "net:7+" "disks:10+" "temps:6" "press:6")
    ("1920x1080 -1" 120 48 2 "cpu:8" "mem:7+" "net:7+" "disks:10+" "temps:6" "press:6")
    ("1920x1080 +0" 100 40 2 "cpu:8" "mem:7+" "net:7+" "disks:10+" "temps:6" "press:6")
    ("1920x1080 +1" 83 33 1 "cpu:8" "mem:7+" "net:7+" "disks:6")
    ("1920x1080 +2" 69 27 1 "cpu:8" "mem:7+" "net:7+")
    ("1280x720 -2" 96 36 2 "cpu:8" "mem:7+" "net:7+" "disks:10+" "temps:6" "press:6")
    ("1280x720 -1" 80 30 1 "cpu:8" "mem:7+" "net:7+" "disks:6")
    ("1280x720 +0" 67 25 1 "cpu:8" "mem:7+" "net:7+")
    ("1280x720 +1" 55 21 1 "cpu:8" "mem:6" "net:6")
    ("1280x720 +2" 46 17 1 "cpu:8" "mem:7+")
    ("1366x768" 71 27 1 "cpu:8" "mem:7+" "net:7+")
    ("1440x900" 75 32 1 "cpu:8" "mem:7+" "net:7+" "disks:6")
    ("1536x864" 80 31 1 "cpu:8" "mem:7+" "net:7+" "disks:6")
    ("2560x1440" 134 54 2 "cpu:8" "mem:7+" "net:7+" "disks:10+" "temps:6" "press:6")
    ("1920x700" 100 24 2 "cpu:8" "mem:7+" "net:7+" "disks:6" "temps:6")
    ("1024x768" 53 27 1 "cpu:8" "mem:7+" "net:7+")
    ("800x600" 41 20 1 "cpu:8" "mem:7+")))

(test "monitor:fit takes the panels the mock drew at every size and text scale it rendered"
  (for-each
    (lambda (row)
      (check-equal? (cons (car row) (cdddr row)) (cons (car row) (fitted (cadr row) (caddr row) #f))))
    table))

(test "shown alone in a narrow view, every panel is at its full tier, in one column, whatever the rows"
  (for-each
    (lambda (columns)
      (check-equal? '(1 "cpu:8" "mem:7+" "net:7+" "disks:10+" "temps:6" "press:6") (fitted columns 0 #t)))
    '(65 54 45 37 31)))

(test "with rows under the first panel's floor, or none known, the first panel alone is drawn at its floor"
  (check-equal? '(1 "cpu:8") (fitted 0 0 #f))
  (check-equal? '(2 "cpu:8") (fitted 100 5 #f)))

(test "a panel whose upgrade does not fit keeps its floor, and a later one that fits is upgraded"
  (let-values ([(k placed) (monitor:fit (list cpu disks mem) 100 16 #f)])
    (check-equal? '("cpu:8" "disks:6" "mem:7+") (map placed-text placed))))

(test "monitor:fit checks its arguments"
  (check-raises assertion-violation? (monitor:fit '(not-a-panel) 10 10 #f))
  (check-raises assertion-violation? (monitor:fit shown -1 10 #f))
  (check-raises assertion-violation? (monitor:fit shown 10 'rows #f)))
