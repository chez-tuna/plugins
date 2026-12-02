(import (tuna) (test) (test-runner) (buffers) (runs) (runs-test))

(test "a run whose oldest output its holder dropped while no Tuna was attached says so, and shows what was kept"
  (test-runner:wait-until (lambda () (buffers:find "*flood*")))
  (let ([b (buffers:find "*flood*")])
    (check-equal? 0 (runs-test:ended b))
    (let ([text (runs-test:text b)])
      (check (runs-test:index-of text "seq 1 20000\n[Earlier output was not kept.]\n"))
      (check (not (runs-test:index-of text "\none\n")))
      (check (runs-test:index-of text "\n19999\n20000\n\nRun finished at ")))))
