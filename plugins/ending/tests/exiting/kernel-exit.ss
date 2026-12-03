(import (tuna) (hooks) (ending) (ending-test session))

(hooks:add! ending:questions (ending-test/session:noting-entry "Asked? "))
(exit)
