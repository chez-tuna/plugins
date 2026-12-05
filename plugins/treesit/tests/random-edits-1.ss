(import (tuna) (test) (options) (languages) (treesit) (python) (treesit-test) (treesit-test grammar) (treesit-test session))

(define python python:python)
(define grammar (treesit:grammar-file python))
(treesit-test/grammar:build-python! (languages:grammar-commit python) grammar)

(test "any edits, in any order, leave the faces a highlight from nothing gives: seed 20261120"
  (let ([s (treesit-test/session:open grammar (treesit-test:sample "sample") (treesit-test/session:shipped)
             (options:default treesit:excluded-captures))])
    (check-equal? '((0 3122)) (treesit-test/session:settle! s))
    (check-equal? '() (treesit-test/session:random-edits! s 20261120 150))))
