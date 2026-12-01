(import (tuna) (test) (test-user) (test-runner) (buffers) (views) (layout) (ui) (git) (git-mode) (git-status) (with-editor)
        (git-commit) (git-tags) (transient-test) (git-status-test) (git-branches-test) (git-test repositories))

(define repo (git-branches-test:refs! "repo"))

(define git! git-test/repositories:git!)

(define (tags) (map git:tag-name (git:tags repo)))

(define (asked) (git-branches-test:take-asked!))

(define answer! git-branches-test:answer!)

(define (last-command) (git:command-arguments (car (reverse (git:commands repo)))))

(test "t shows the tag menu"
  (git-status-test:press! "t")
  (check-equal? '("Tag" ("Arguments" ("- f" "Force" "--force") ("- e" "Edit message" "--edit") ("- a" "Annotate" "--annotate")
                         ("- s" "Sign" "--sign") ("- u" "Sign as" "--local-user="))
                  ("Create" ("t" "tag")) ("Do" ("k" "delete") ("p" "prune")))
                (transient-test:menu))
  (git-status-test:press! "C-g"))

(test "t t asks the name, then where, its default the current branch, and makes the tag as a command"
  (git-status-test:go-to! "Untracked files")
  (answer! "v2.0" "")
  (git-status-test:take-said!)
  (git-status-test:press! "t t")
  (check-equal? '(("Create tag: " "Place tag on (default main): ") ("tag" "v2.0" "main") ("Git finished"))
                (list (asked) (last-command) (git-status-test:take-said!)))
  (check (member "v2.0" (tags))))

(test "t -a t, or t C-u t, opens TAG_EDITMSG; C-c C-c makes the annotated tag; C-c C-k makes none"
  (answer! "v2.1" "")
  (git-status-test:press-done! "t - a t")
  (let ([b (git-status-test:wait-until-shown "TAG_EDITMSG")])
    (buffers:replace! b 1 1 "Release two one\n")
    (git-status-test:press! "C-c C-c"))
  (check-equal? "tag\n" (git-branches-test:out "repo" "cat-file" "-t" "v2.1"))
  (asked)
  (answer! "v2.2" "")
  (git-status-test:press-done! "t C-u t")
  (git-status-test:wait-until-shown "TAG_EDITMSG")
  (git-status-test:take-said!)
  (git-status-test:press! "C-c C-k")
  (check-equal? #f (member "v2.2" (tags)))
  (check-equal? '() (filter (lambda (s) (git-status-test:contains? s "Git error")) (git-status-test:take-said!)))
  (asked))

(test "t k asks which tag, the default the tag at point, and deletes it; k on the Tag: line does too"
  (answer! "v2.0")
  (git-status-test:press! "t k")
  (check-equal? '("Delete tag: ") (asked))
  (check-equal? #f (member "v2.0" (tags)))
  (git-mode:refresh-repository repo)
  (git-status-test:settle!)
  (git-status-test:go-to! "Tag:")
  (answer! "")
  (git-status-test:press! "k")
  (check-equal? '("Delete tag (default v2.1): ") (asked))
  (check-equal? #f (member "v2.1" (tags))))

(test "t p compares the tags with a remote's and offers to delete each side's extra ones; with none, says so"
  (git! "repo" "push" "-q" "origin" "v1.0")
  (git! "repo" "tag" "local-only")
  (answer! "" #t)
  (git-status-test:take-said!)
  (git-status-test:press! "t p")
  (check-equal? '("Prune tags using remote (default origin): " "local-only\nv1.1\n\nDelete 2 tags locally? ") (list-head (asked) 2))
  (check-equal? '("v1.0") (tags))
  (answer! "")
  (git-status-test:press! "t p")
  (asked)
  (check-equal? '("Same tags exist locally and remotely") (git-status-test:take-said!)))

(test "t p offers to delete from the remote the tags it has that the repository lacks, and pushes their deletion"
  (git! "repo" "tag" "gone")
  (git! "repo" "push" "-q" "origin" "gone")
  (git! "repo" "tag" "-d" "gone")
  (answer! "" #t)
  (git-status-test:press! "t p")
  (check-equal? '("Prune tags using remote (default origin): " "Delete gone from remote? ") (asked))
  (test-runner:wait-until (lambda () (equal? '("push" "origin" ":gone") (last-command))))
  (git-status-test:settle!)
  (check-equal? "" (git-branches-test:out "repo" "ls-remote" "--tags" "origin" "gone")))
