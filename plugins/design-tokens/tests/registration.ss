(import (tuna) (test) (web) (tables) (design-tokens) (faces))

(define (names) (map car (tables:entries web:stylesheets)))

(test "the plugin's only work is registering its stylesheet, which every page links before the faces' rules"
  (check-equal? "design-tokens/design-tokens.css" (tables:ref web:stylesheets 'design-tokens #f))
  (check (equal? '(design-tokens) (tables:owner web:stylesheets 'design-tokens)))
  (let ([order (names)])
    (check (< (length (memq 'faces order)) (length (memq 'design-tokens order))))))

