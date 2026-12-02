(import (buffers) (views) (test-runner))

;; A batch's end binds every view to the buffer of its name, the restored
;; one that no plugin claims too.
(views:make (buffers:make "notes" "one two\nthree four\nfive six\n"))
(test-runner:wait-for-batch)
