(import (tuna) (test) (hooks) (tables) (entries target) (entries helper))

(define (shouted) (let ([names (getprop 'entries 'shouted '())]) (putprop 'entries 'shouted '()) (reverse names)))

(define (greet name)
  (entries/target:greeted name)
  (list (shouted) (entries/target:text name) (tables:ref entries/target:names 'harpo)))

(test "a module's removal hides a hook entry and a table value of a module ranked below it, and removes advice"
  (load-module! '(entries adder))
  (check-equal? '(("Harpo") "[Harpo]" "Harpo") (greet "Harpo"))
  (load-module! '(entries quiet))
  (check-equal? '(() "Chico" #f) (greet "Chico")))
