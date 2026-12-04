(import (processes))
(options:set! processes:log-size (* 20 1024 1024))
;; The module that starts the program loads at start, so a Tuna started
;; while the program still runs finds it claimed.
(import (processes-test holding))
