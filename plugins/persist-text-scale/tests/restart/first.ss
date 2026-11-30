(import (options) (persist-text-scale-test scales) (persist-text-scale))

(options:set! persist-text-scale:fallback-to-previous? #f)

(persist-text-scale-test/scales:write-file! "kept.txt" "one\n")
(persist-text-scale-test/scales:adjust! (persist-text-scale-test/scales:visit "kept.txt") 2)
(persist-text-scale-test/scales:adjust! (persist-text-scale-test/scales:named "*notes*") -1)
