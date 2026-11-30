(import (tuna) (test) (buffers) (document) (syntax) (chez-scheme) (syntax-test) (chez-scheme-test scheme-buffers))

(define s (chez-scheme-test/scheme-buffers:scheme-buffer "classes.ss" "(f 'a-b \"q\" \\x41; .) ; c\n"))

(define (class-at b position) (syntax:character-class-after b position))

(test "the class of the character after a position, as Emacs's syntax-after: from the buffer's characters, the mode's brackets and escape, and the lexer's quotes, comments and prefixes"
  (check-equal? (list (syntax:character-class open) (syntax:character-class word) (syntax:character-class whitespace)
                      (syntax:character-class prefix) (syntax:character-class symbol) (syntax:character-class string-quote)
                      (syntax:character-class word) (syntax:character-class string-quote) (syntax:character-class escape)
                      (syntax:character-class symbol) (syntax:character-class close) (syntax:character-class comment-start))
                (map (lambda (p) (class-at s p))
                     (list (syntax-test:before s "(") (syntax-test:before s "f") (syntax-test:before s " ")
                           (syntax-test:before s "'") (syntax-test:before s "-") (syntax-test:before s "\"q")
                           (syntax-test:before s "q") (syntax-test:after s "\"q") (syntax-test:before s "\\")
                           (syntax-test:before s ".") (syntax-test:before s ")") (syntax-test:before s "; c")))))

(test "at the end of the text there is no character, so no class"
  (check-equal? #f (class-at s (document:length (buffers:document s)))))

(define plain (buffers:make "plain" "a.b \"c"))

(test "in a mode with no lexer, any other character that is not blank is punctuation, a quote included"
  (check-equal? (list (syntax:character-class punctuation) (syntax:character-class punctuation))
                (list (class-at plain (syntax-test:before plain ".")) (class-at plain (syntax-test:before plain "\"")))))

(test "the symbol characters are the buffer's, which advice on syntax:buffer-symbol-characters changes"
  (let ([with-dot (lambda (next buffer) (string-append (next buffer) "."))])
    (advice-add! syntax:buffer-symbol-characters with-dot)
    (check-equal? (syntax:character-class symbol) (class-at plain (syntax-test:before plain ".")))
    (advice-remove! syntax:buffer-symbol-characters with-dot)))

(test "raises for what is not a buffer or not a position in it"
  (check-raises assertion-violation? (syntax:character-class-after "plain" 1))
  (check-raises assertion-violation? (syntax:character-class-after plain 100)))
