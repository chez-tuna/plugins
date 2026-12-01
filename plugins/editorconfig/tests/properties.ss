(import (tuna) (test) (test-runner) (editorconfig) (editorconfig-test project))

(define write-file! editorconfig-test/project:write-file!)
(define (properties-of name) (editorconfig:file-properties (editorconfig-test/project:home-file name)))

(test "a file's properties are the pairs of the sections that match it, a later section and a nearer file winning, up to a root"
  (write-file! "top/.editorconfig" "root = TRUE\n[*]\nindent_size = 8\nkept = top\n[*.c]\nindent_size = 3\n")
  (write-file! "top/sub/.editorconfig" "[*.c]\nIndent_Style = TAB\nindent_size = 2\nCustom = MixedCase\n[x.c]\nindent_size = 5\n")
  (write-file! "top/sub/deeper/.editorconfig" "root = false\n")
  (check-equal? '(("custom" . "MixedCase") ("indent_size" . "2") ("indent_style" . "tab") ("kept" . "top"))
    (properties-of "top/sub/deeper/a.c"))
  (check-equal? '(("custom" . "MixedCase") ("indent_size" . "5") ("indent_style" . "tab") ("kept" . "top"))
    (properties-of "top/sub/x.c"))
  (check-equal? '(("indent_size" . "8") ("kept" . "top")) (properties-of "top/sub/a.txt"))
  (write-file! ".editorconfig" "root = true\n[*]\noutside = yes\n")
  (check-equal? '(("indent_size" . "3") ("kept" . "top")) (properties-of "top/b.c"))
  (check-equal? '(("outside" . "yes")) (properties-of "elsewhere/b.c")))

(test "unset takes back a pair set earlier, and the six known keys' values are lowercased"
  (write-file! "unset/.editorconfig"
    (string-append "root = true\n[*]\nindent_size = 4\ntab_width = 4\nend_of_line = CRLF\ncharset = UTF-8\n"
                   "insert_final_newline = True\ntrim_trailing_whitespace = FALSE\nother = Value\n"
                   "[*.md]\nindent_size = UNSET\nother = unset\n"))
  (check-equal? '(("charset" . "utf-8") ("end_of_line" . "crlf") ("insert_final_newline" . "true") ("tab_width" . "4")
                  ("trim_trailing_whitespace" . "false"))
    (properties-of "unset/a.md")))

(test "blank and comment lines are skipped, # and ; inside a value are kept, and a BOM, CR LF ends and a : between key and value are read"
  (write-file! "syntax/.editorconfig"
    (string-append "\xFEFF;root = true\r\n\r\n# a comment\r\n  ; another\r\n[*.c]\r\n"
                   "  key1 =  value with  inside  \r\nkey2 = value; not comment\r\nkey3=value # not comment\r\n"
                   "key4:colon\r\nempty =\r\n[ test 7 ]\r\nspaced = yes\r\n"))
  (check-equal? '(("empty" . "") ("key1" . "value with  inside") ("key2" . "value; not comment") ("key3" . "value # not comment")
                  ("key4" . "colon"))
    (properties-of "syntax/a.c"))
  (check-equal? '(("spaced" . "yes")) (properties-of "syntax/ test 7 ")))

(test "a line that is no section, pair or comment fails the read, naming the file and the line"
  (write-file! "broken/.editorconfig" "root = true\n[*]\nindent_size = 2\nnot a pair\n")
  (check-raises
    (test-runner:raised-with 'editorconfig:file-properties
      (format "~a:4: \"not a pair\" is not a section, a pair or a comment" (editorconfig-test/project:home-file "broken/.editorconfig")))
    (properties-of "broken/a.c")))

(test "a file under no .editorconfig has no properties, and a path must be absolute"
  (write-file! "none/.editorconfig" "root = true\n")
  (check-equal? '() (properties-of "none/a.c"))
  (check-raises assertion-violation? (editorconfig:file-properties "relative/a.c")))

(define (glob-case project text)
  (write-file! (string-append project "/.editorconfig") (string-append "root=true\n" text))
  (lambda (name) (properties-of (string-append project "/" name))))

(test "* matches within a folder, ** across folders, ? one character; a glob with no / matches at any depth, one with a / from its file's folder"
  (let ([star (glob-case "star" "[a*e.c]\nkey=value\n[Bar/*]\nkeyb=valueb\n[*]\nkeyc=valuec\n")])
    (check-equal? '(("key" . "value") ("keyc" . "valuec")) (star "ace.c"))
    (check-equal? '(("key" . "value") ("keyc" . "valuec")) (star "ae.c"))
    (check-equal? '(("key" . "value") ("keyc" . "valuec")) (star "abcde.c"))
    (check-equal? '(("keyc" . "valuec")) (star "a/e.c"))
    (check-equal? '(("keyb" . "valueb") ("keyc" . "valuec")) (star "Bar/foo.txt"))
    (check-equal? '(("keyb" . "valueb") ("keyc" . "valuec")) (star "Bar/.editorconfig"))
    (check-equal? '(("keyc" . "valuec")) (star ".editorconfig"))
    (check-equal? '(("keyc" . "valuec")) (star "bat/Bar/foo.txt")))
  (let ([question (glob-case "question" "[som?.c]\nkey=value\n")])
    (check-equal? '(("key" . "value")) (question "some.c"))
    (check-equal? '() (question "som.c"))
    (check-equal? '() (question "something.c"))
    (check-equal? '() (question "som/.c")))
  (let ([star-star (glob-case "star-star" "[a**z.c]\nkey1=value1\n[b/**z.c]\nkey2=value2\n[c**/z.c]\nkey3=value3\n[d/**/z.c]\nkey4=value4\n")])
    (for-each (lambda (name) (check-equal? '(("key1" . "value1")) (star-star name)))
              '("a/z.c" "amnz.c" "am/nz.c" "a/mnz.c" "amn/z.c" "a/mn/z.c"))
    (for-each (lambda (name) (check-equal? '(("key2" . "value2")) (star-star name))) '("b/z.c" "b/mnz.c" "b/mn/z.c"))
    (for-each (lambda (name) (check-equal? '() (star-star name))) '("bmnz.c" "bm/nz.c" "bmn/z.c"))
    (for-each (lambda (name) (check-equal? '(("key3" . "value3")) (star-star name))) '("c/z.c" "cmn/z.c" "c/mn/z.c"))
    (for-each (lambda (name) (check-equal? '() (star-star name))) '("cmnz.c" "cm/nz.c" "c/mnz.c"))
    (for-each (lambda (name) (check-equal? '(("key4" . "value4")) (star-star name))) '("d/z.c" "d/mn/z.c"))
    (for-each (lambda (name) (check-equal? '() (star-star name))) '("dmnz.c" "dm/nz.c" "d/mnz.c" "dmn/z.c")))
  (let ([anchored (glob-case "anchored" "[path/separator]\nkey1=value1\n[/top/of/path]\nkey2=value2\n[/lead/*.java]\nkey3=value3\n")])
    (check-equal? '(("key1" . "value1")) (anchored "path/separator"))
    (check-equal? '() (anchored "nested/path/separator"))
    (check-equal? '(("key2" . "value2")) (anchored "top/of/path"))
    (check-equal? '() (anchored "not/top/of/path"))
    (check-equal? '(("key3" . "value3")) (anchored "lead/file.java"))))

(test "[seq] and [!seq] match one character, with ranges and escapes; a / inside makes the [ plain"
  (let ([brackets (glob-case "brackets"
                    (string-append "[[ab].a]\nchoice=true\n[[!ab].b]\nchoice=false\n[[d-g].c]\nrange=true\n[[!d-g].d]\nrange=false\n"
                                   "[[abd-g].e]\nrange_and_choice=true\n[[-ab].f]\nchoice_with_dash=true\n"
                                   "[[\\]ab].g]\nclose_inside=true\n[[ab]].g]\nclose_outside=true\n"
                                   "[[!\\]ab].g]\nclose_inside=false\n[[!ab]].g]\nclose_outside=false\n"
                                   "[ab[e/]cd.i]\nslash_inside=true\n[ab[/c]\nslash_half_open=true\n"))])
    (check-equal? '(("close_inside" . "true")) (brackets "].g"))
    (check-equal? '(("close_outside" . "true")) (brackets "b].g"))
    (check-equal? '(("close_inside" . "false")) (brackets "c.g"))
    (check-equal? '(("close_outside" . "false")) (brackets "c].g"))
    (check-equal? '(("choice" . "true")) (brackets "a.a"))
    (check-equal? '() (brackets "c.a"))
    (check-equal? '(("choice" . "false")) (brackets "c.b"))
    (check-equal? '() (brackets "a.b"))
    (check-equal? '(("range" . "true")) (brackets "f.c"))
    (check-equal? '() (brackets "h.c"))
    (check-equal? '(("range" . "false")) (brackets "h.d"))
    (check-equal? '() (brackets "f.d"))
    (check-equal? '(("range_and_choice" . "true")) (brackets "e.e"))
    (check-equal? '(("choice_with_dash" . "true")) (brackets "-.f"))
    (check-equal? '() (brackets "ab/cd.i"))
    (check-equal? '() (brackets "abecd.i"))
    (check-equal? '(("slash_inside" . "true")) (brackets "ab[e/]cd.i"))
    (check-equal? '(("slash_half_open" . "true")) (brackets "ab[/c"))))

(test "{a,b} matches any of its words, nested; a brace with no comma is plain, {n..m} matches whole numbers, and \\ escapes"
  (let ([braces (glob-case "braces"
                  (string-append "[*.{py,js,html}]\nchoice=true\n[{single}.b]\nchoice=single\n[{}.c]\nempty=all\n"
                                 "[a{b,c,}.d]\nempty=word\n[a{,b,,c,}.e]\nempty=words\n[{.f]\nclosing=false\n"
                                 "[{word,{also},this}.g]\nnested=true\n[{{a,b},c}.k]\nnested_start=true\n"
                                 "[{a,{b,c}}.l]\nnested_end=true\n[{},b}.h]\nclosing=inside\n[{{,b,c{d}.i]\nunmatched=true\n"
                                 "[{a\\,b,cd}.txt]\ncomma=yes\n[{e,\\},f}.txt]\nclosing=yes\n[{g,\\\\,i}.txt]\nbackslash=yes\n"
                                 "[{some,a{*c,b}[ef]}.j]\npatterns=nested\n[{3..120}]\nnumber=true\n"
                                 "[{aardvark..antelope}]\nwords=a\n[{\x661;..\x665;}]\nother_digits=literal\n"))])
    (for-each (lambda (name) (check-equal? '(("choice" . "true")) (braces name))) '("test.py" "test.js" "test.html"))
    (check-equal? '() (braces "test.pyc"))
    (check-equal? '(("choice" . "single")) (braces "{single}.b"))
    (check-equal? '() (braces ".b"))
    (check-equal? '(("empty" . "all")) (braces "{}.c"))
    (check-equal? '() (braces ".c"))
    (for-each (lambda (name) (check-equal? '(("empty" . "word")) (braces name))) '("a.d" "ab.d" "ac.d"))
    (check-equal? '() (braces "a,.d"))
    (for-each (lambda (name) (check-equal? '(("empty" . "words")) (braces name))) '("a.e" "ab.e" "ac.e"))
    (check-equal? '() (braces "a,.e"))
    (check-equal? '(("closing" . "false")) (braces "{.f"))
    (check-equal? '() (braces ".f"))
    (for-each (lambda (name) (check-equal? '() (braces name))) '("word,this}.g" "{also,this}.g"))
    (for-each (lambda (name) (check-equal? '(("nested" . "true")) (braces name))) '("word.g" "{also}.g" "this.g"))
    (for-each (lambda (name) (check-equal? '() (braces name))) '("{{a,b},c}.k" "{a,b}.k"))
    (for-each (lambda (name) (check-equal? '(("nested_start" . "true")) (braces name))) '("a.k" "b.k" "c.k"))
    (for-each (lambda (name) (check-equal? '() (braces name))) '("{a,{b,c}}.l" "{b,c}.l"))
    (for-each (lambda (name) (check-equal? '(("nested_end" . "true")) (braces name))) '("a.l" "b.l" "c.l"))
    (check-equal? '(("closing" . "inside")) (braces "{},b}.h"))
    (check-equal? '(("unmatched" . "true")) (braces "{{,b,c{d}.i"))
    (for-each (lambda (name) (check-equal? '() (braces name))) '("{.i" "b.i" "c{d.i" ".i"))
    (check-equal? '(("comma" . "yes")) (braces "a,b.txt"))
    (check-equal? '() (braces "a.txt"))
    (check-equal? '(("comma" . "yes")) (braces "cd.txt"))
    (for-each (lambda (name) (check-equal? '(("closing" . "yes")) (braces name))) '("e.txt" "}.txt" "f.txt"))
    (for-each (lambda (name) (check-equal? '(("backslash" . "yes")) (braces name))) '("g.txt" "\\.txt" "i.txt"))
    (for-each (lambda (name) (check-equal? '(("patterns" . "nested")) (braces name)))
              '("some.j" "abe.j" "abf.j" "ace.j" "acf.j" "abce.j" "abcf.j"))
    (for-each (lambda (name) (check-equal? '() (braces name))) '("abg.j" "acg.j" "abcg.j" "ae.j" ".j"))
    (for-each (lambda (name) (check-equal? '(("number" . "true")) (braces name))) '("3" "15" "60" "120"))
    (for-each (lambda (name) (check-equal? '() (braces name))) '("1" "5a" "121" "060"))
    (check-equal? '(("words" . "a")) (braces "{aardvark..antelope}"))
    (check-equal? '(("other_digits" . "literal")) (braces "{\x661;..\x665;}"))
    (for-each (lambda (name) (check-equal? '() (braces name))) '("a" "aardvark" "agreement" "antelope" "antimatter"))))
