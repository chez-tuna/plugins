(import (tuna) (test) (languages) (treesit) (python) (treesit-test) (treesit-test grammar)
        (treesit-test pieces))

(treesit-test/grammar:build-python! (languages:grammar-commit python:python) (treesit:grammar-file python:python))

(test "in 1 MB, as in 60 KB, at line 11"
  (let* ([text (treesit-test:grown-text 1000000)] [s (treesit-test/pieces:open text)])
    (check-equal? 62 (length (treesit-test/pieces:settle! s)))
    (check-equal? '(1 1 ()) (treesit-test/pieces:edit-cases s '(11) "("))
    (check-equal? '(0 1 ()) (treesit-test/pieces:edit-cases s '(11) "\"\"\""))))
