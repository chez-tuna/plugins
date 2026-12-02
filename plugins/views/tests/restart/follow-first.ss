(import (tuna) (views) (buffers) (views-test session) (views-test page) (views-test text) (views-test md))

(define long (buffers:make "long" (views-test/text:lines 300)))
(define v (views-test/session:atom-view (buffers:make "*long-host*" (views-test/md:doc '() (views:view '((view . 301) (buffer . "long")))))))
(define desktop (views-test/page:open 400))

(views-test/page:report! desktop v 1 0 #f)
(views:set-point! v (views-test/text:line-start v 75))
(views-test/page:report! desktop v 61 0 #f (cons "hand" #f))

(views-test/session:end-batch!)
