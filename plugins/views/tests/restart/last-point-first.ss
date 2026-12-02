(import (tuna) (views) (views-test session))

(define notes (views-test/session:make-notes!))
(views:set-point! (views-test/session:atom-view (views-test/session:make-host!)) 12)
(views:set-point! (views:make notes) 5)
