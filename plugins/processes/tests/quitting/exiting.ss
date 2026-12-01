(import (tuna) (processes-test quitting))

(processes-test/quitting:start-programs! (getenv "HOME"))
(exit)
