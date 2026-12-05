(import (tuna) (test) (languages) (treesit) (python) (treesit-test) (treesit-test grammar)
        (treesit-test pieces))

(treesit-test/grammar:build-python! (languages:grammar-commit python:python) (treesit:grammar-file python:python))

(test "in 230 KB, as in 60 KB: a \"\"\" typed at lines 9 to 12 of twelve"
  (let* ([text (treesit-test:grown-text 230000)] [s (treesit-test/pieces:open text)])
    (check-equal? 15 (length (treesit-test/pieces:settle! s)))
    (check-equal? '(0 4 ())
      (treesit-test/pieces:edit-cases s (list-head (list-tail (treesit-test/pieces:spaced-lines text 12) 8) 4) "\"\"\""))))
