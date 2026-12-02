(import (test) (layout) (buffers) (views) (document))

(test "with no buffer at all, the layout starts as the screen's region holding the user's region, whose one view waits for *scratch* and shows no buffer"
  (let ([v (layout:selected-view)])
    (check-equal? (list 'layout:region '((unsplittable . #t) (dedicated . #t))
                        (list 'layout:region '((other-view . #t)) (vector 'views:view (list (cons 'view (views:id v)) (cons 'buffer "*scratch*")))))
                  (car (document:datums (buffers:document layout:buffer))))
    (check-equal? '(" *layout*" " *popups*") (map buffers:name (buffers:all)))
    (check-equal? #f (views:buffer v))))

(test "a *scratch* made later is shown in the waiting view"
  (let ([b (buffers:make "*scratch*" "")])
    (check (eq? b (views:buffer (layout:selected-view))))))
