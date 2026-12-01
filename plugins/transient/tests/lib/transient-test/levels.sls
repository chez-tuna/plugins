#!tuna
(import (commands) (keys) (transient))

(transient:define-menu menu "A menu with an entry at level 7.")

(commands:define-command (show-menu) "Shows the menu." (transient:show! menu))

(keys:bind! keys:global "C-c l" show-menu)

(transient:add! menu #f (transient:switch "a" "All" "--all") (transient:at-level 7 (transient:switch "b" "Both" "--both")))
