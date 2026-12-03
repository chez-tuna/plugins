(import (tuna) (options) (ask) (commands) (ending) (ending-test session))

(options:set! ending:confirm-exit? #t)
(options:set! ask:y-or-n-reader (ending-test/session:noting #t))
(commands:run ending:exit-tuna)
