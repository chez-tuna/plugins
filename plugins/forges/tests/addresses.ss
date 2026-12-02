(import (tuna) (test) (tables) (forges))

(define (remote url) (forges:parse-remote url))

(define (parsed url) (let ([r (remote url)]) (and r (list (forges:remote-host r) (forges:remote-path r)))))

(define (raised thunk)
  (guard (c [(error? c) (list (condition-who c) (condition-message c))])
    (thunk)))

(define by-branch (forges:revision "2c5c794" "main"))

(define by-commit (forges:revision "2c5c794" #f))

(test "forges:parse-remote reads the scp-like, ssh, https and git forms, with users, ports and a final .git dropped"
  (check-equal? '("github.com" "ada/proj") (parsed "git@github.com:ada/proj.git"))
  (check-equal? '("github.com" "ada/proj") (parsed "github.com:ada/proj"))
  (check-equal? '("gitlab.example.com" "group/sub/proj") (parsed "ssh://git@gitlab.example.com:2222/group/sub/proj.git"))
  (check-equal? '("codeberg.org" "ada/proj") (parsed "https://ada@codeberg.org/ada/proj.git"))
  (check-equal? '("codeberg.org" "ada/proj") (parsed "https://codeberg.org:443/ada/proj/"))
  (check-equal? '("git.sr.ht" "~ada/proj") (parsed "git@git.sr.ht:~ada/proj"))
  (check-equal? '("git.example.org" "proj") (parsed "git://git.example.org/proj.git"))
  (check-equal? '("github.com" "ada/proj") (parsed "git+ssh://git@GitHub.com/ada/proj.git")))

(test "a local path or a file URL is no remote"
  (check-equal? '(#f #f #f) (map parsed '("/srv/git/proj.git" "../origin.git" "file:///srv/git/proj.git"))))

(test "GitHub: blob at the branch, #L5 for one line, #L5-L9 for several, ?plain=1 before them for files GitHub renders"
  (let ([r (remote "git@github.com:ada/proj.git")])
    (check-equal? "https://github.com/ada/proj/blob/main/src/a.txt#L5" (forges:file-address r by-branch "src/a.txt" 5 #f))
    (check-equal? "https://github.com/ada/proj/blob/main/src/a.txt#L5-L9" (forges:file-address r by-branch "src/a.txt" 5 9))
    (check-equal? "https://github.com/ada/proj/blob/2c5c794/src/a.txt" (forges:file-address r by-commit "src/a.txt" #f #f))
    (check-equal? '("https://github.com/ada/proj/blob/main/README.md?plain=1#L5-L9"
                    "https://github.com/ada/proj/blob/main/notes.org?plain=1#L2"
                    "https://github.com/ada/proj/blob/main/README.md")
      (list (forges:file-address r by-branch "README.md" 5 9) (forges:file-address r by-branch "notes.org" 2 2)
            (forges:file-address r by-branch "README.md" #f #f)))
    (check-equal? "https://github.com/ada/proj/commit/2c5c794" (forges:commit-address r "2c5c794"))
    (check-equal? "https://github.com/ada/proj" (forges:repository-address r))))

(test "GitLab: /-/blob/ and #L5-9; /-/commit/"
  (let ([r (remote "git@gitlab.com:group/sub/proj.git")])
    (check-equal? "https://gitlab.com/group/sub/proj/-/blob/main/a.txt#L5-9" (forges:file-address r by-branch "a.txt" 5 9))
    (check-equal? "https://gitlab.com/group/sub/proj/-/commit/2c5c794" (forges:commit-address r "2c5c794"))))

(test "Forgejo and Gitea: src/branch/ for a branch, src/commit/ for a commit, and #L5-L9"
  (let ([r (remote "git@codeberg.org:ada/proj.git")])
    (check-equal? "https://codeberg.org/ada/proj/src/branch/main/src/a.txt#L5-L9" (forges:file-address r by-branch "src/a.txt" 5 9))
    (check-equal? "https://codeberg.org/ada/proj/src/commit/2c5c794/src/a.txt#L5" (forges:file-address r by-commit "src/a.txt" 5 5))
    (check-equal? "https://codeberg.org/ada/proj/commit/2c5c794" (forges:commit-address r "2c5c794"))))

(test "sourcehut: tree/REV/item/FILE and #L5-9"
  (let ([r (remote "git@git.sr.ht:~ada/proj")])
    (check-equal? "https://git.sr.ht/~ada/proj/tree/main/item/a.txt#L5-9" (forges:file-address r by-branch "a.txt" 5 9))
    (check-equal? "https://git.sr.ht/~ada/proj/commit/2c5c794" (forges:commit-address r "2c5c794"))))

(test "Bitbucket: the commit whatever branch the revision carries, #lines-5:9; /commits/"
  (let ([r (remote "git@bitbucket.org:ada/proj.git")])
    (check-equal? "https://bitbucket.org/ada/proj/src/2c5c794/a.txt#lines-5:9" (forges:file-address r by-branch "a.txt" 5 9))
    (check-equal? "https://bitbucket.org/ada/proj/src/2c5c794/a.txt#lines-5" (forges:file-address r by-branch "a.txt" 5 #f))
    (check-equal? "https://bitbucket.org/ada/proj/commits/2c5c794" (forges:commit-address r "2c5c794"))))

(test "a path and a branch are percent-encoded, keeping their slashes"
  (let ([r (remote "git@github.com:ada/proj.git")])
    (check-equal? "https://github.com/ada/proj/blob/feature/x%23y/docs/a%20b%C3%A9.txt"
      (forges:file-address r (forges:revision "2c5c794" "feature/x#y") "docs/a bé.txt" #f #f))))

(test "a host no entry names takes the first kind whose keyword it holds; none raises naming the host"
  (check-equal? "https://gitlab.example.com/g/p/-/commit/abc" (forges:commit-address (remote "git@gitlab.example.com:g/p.git") "abc"))
  (check-equal? "https://forgejo.example.com/g/p/src/branch/main/a#L1"
    (forges:file-address (remote "https://forgejo.example.com/g/p") by-branch "a" 1 #f))
  (check-equal? '(forges:repository-address "No forge known for git.example.org; add it to forges:forges")
    (raised (lambda () (forges:repository-address (remote "git@git.example.org:g/p.git"))))))

(test "an entry gives a self-hosted forge's kind and a web base apart from its SSH host"
  (tables:set! forges:forges 'work (forges:forge (forges:kind forgejo) '("ssh.git.example.com") "https://git.example.com"))
  (let ([r (remote "git@ssh.git.example.com:team/proj.git")])
    (check-equal? "https://git.example.com/team/proj/src/branch/main/a.txt#L3" (forges:file-address r by-branch "a.txt" 3 #f))
    (check-equal? (forges:kind forgejo) (forges:forge-kind (forges:forge-for r))))
  (tables:remove! forges:forges 'work))

(test "the constructors refuse what is not theirs"
  (check-raises assertion-violation? (forges:forge 'svn '("x") #f))
  (check-raises assertion-violation? (forges:revision #f "main"))
  (check-raises assertion-violation? (forges:file-address (remote "git@github.com:a/b") by-branch "a" 9 5)))
