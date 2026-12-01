(import (tuna) (views) (buffers) (views-test session) (views-test fill))

(define notes (views-test/session:make-notes!))
(define v (views-test/session:atom-view (views-test/session:make-host!)))

(views:set-point! v 20)
(views:add-cursor! v 24)
(views:narrow! v 1 26)
(views:set-option! v views:drawn-screens 1)
(views:set-option! v views:cursor-visible #f)
(views:set-option! v views-test/fill:column 50)
(buffers:rename! notes "todo")

(views-test/session:end-batch!)
