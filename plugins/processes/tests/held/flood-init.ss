(import (processes))
(options:set! processes:log-size 65536)
;; The module that starts the programs loads at start, so a Tuna started
;; while they still run finds them claimed.
(import (processes-test holding))
