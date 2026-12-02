(import (tuna) (test) (views) (buffers) (views-test session) (views-test page) (views-test text) (views-test md))

(define long (buffers:make "long" (views-test/text:lines 300)))
(buffers:make "*long-host*" (views-test/md:doc '() (views:view '((view . 301) (buffer . "long")))))

(test "a view that followed point comes back at the top line its leading page last reported, and a page starts from it"
  (let ([v (views:find 301)])
    (check-equal? '(75 61) (list (views-test/text:line-of v (views:point v)) (views-test/text:line-of v (views:top v #f))))
    (check-equal? '(new follow 61) (views-test/page:placement (views-test/page:open 400) v))))
