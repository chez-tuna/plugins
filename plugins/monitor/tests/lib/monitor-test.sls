#!tuna
(import (tuna) (test-runner) (test-user) (sampler) (sampler-test) (metrics) (machine) (machine-test) (sensors) (options)
        (hooks) (buffers) (views) (layout) (monitor))

(define %link (sampler-test:scratch "proc"))

;; The machine's files are a real pair of readings two seconds apart, so
;; the first reading is of the first and every later one of the second:
;; rates come from the pair, and a later reading moves no counter.
(define (use-fixtures!)
  (sampler-test:point! %link (machine-test:fixture "proc-1"))
  (options:set! machine:proc-root %link)
  (options:set! machine:sys-root (machine-test:fixture "sys"))
  (options:set! sensors:sys-root (string-append (test-runner:plugins-folder) "/sensors/tests/lib/sensors-test/fixtures/sys"))
  (options:set! monitor:show-processes? #f)
  (options:set! monitor:interval 0.2))

(define (wait-for-rates!)
  (test-runner:wait-until (lambda () (sampler:last-time machine:cpu)))
  (sampler-test:point! %link (machine-test:fixture "proc-2"))
  (test-runner:wait-until
    (lambda () (and (metrics:latest machine:cpu-usage '()) (metrics:latest machine:network-receive '("enp2s0")))))
  (test-user:settle))

(define (dashboard) (buffers:find "*Monitor*"))

(define (view) (layout:selected-view))

(define (wanted-by-monitor source)
  (let ([w (assoc '(monitor) (sampler:wants source))])
    (and w (cdr w))))

(define (summary-sources)
  (list machine:cpu machine:cpufreq machine:load sensors:hwmon machine:memory machine:pressure machine:disks
        machine:file-systems machine:network machine:gpu sensors:batteries))

(define (reset!)
  (for-each (lambda (name) (let ([b (buffers:find name)]) (when b (buffers:kill! b)))) '("*Monitor*" "*Proced*"))
  (for-each (lambda (v)
              (let ([node (layout:view-node v)])
                (when (and node (not (eq? v (view))) (not (layout:locked? node)))
                  (layout:delete-part! node))))
            (layout:views))
  (test-user:settle))

(define (panels-shown)
  (map test-user:element-text
       (apply append
         (map (lambda (panel) (test-user:elements panel "monitor-panel-toggle"))
              (filter (lambda (panel) (not (test-user:element-attribute panel "hidden")))
                      (test-user:elements (test-user:screen) "monitor-panel"))))))

(define %readings 0)

(define (%sampled source time)
  (when (eq? source machine:memory) (set! %readings (+ %readings 1))))

(define (wait-for-readings n)
  (let ([target (+ %readings n)])
    (test-runner:wait-until (lambda () (>= %readings target)))))

(hooks:add! sampler:sampled %sampled)
