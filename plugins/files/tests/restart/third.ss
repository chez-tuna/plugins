(import (tuna) (test-runner) (commands) (ending) (files) (command-line) (files-test session))

(test-runner:wait-until (lambda () (files-test/session:showing? "c.txt")))

(commands:run ending:exit-tuna)
