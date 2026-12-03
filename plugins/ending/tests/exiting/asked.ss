(import (tuna) (hooks) (options) (ask) (commands) (ending-test session))
(use-plugin ending
  (config
    (options:set! ending:confirm-exit? #t)))

(options:set! ask:yes-or-no-reader (ending-test/session:noting #t))
(options:set! ask:y-or-n-reader (ending-test/session:noting #t))
(hooks:add! ending:questions (ending-test/session:noting-entry "A message is unsent; exit anyway? "))
(commands:run ending:exit-tuna)
