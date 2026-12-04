(library (files paths)
  (export true-path)
  (import (chezscheme) (only (host) host-real-path))

  (define (join folder name)
    (if (and (fx> (string-length folder) 0)
             (char=? (string-ref folder (fx- (string-length folder) 1)) #\/))
        (string-append folder name)
        (string-append folder "/" name)))

  (define (absolute path)
    (cond
      [(and (fx>= (string-length path) 1) (char=? (string-ref path 0) #\/)) path]
      [(or (string=? path "~") (and (fx>= (string-length path) 2) (string=? (substring path 0 2) "~/")))
       (string-append (or (getenv "HOME") "") (substring path 1 (string-length path)))]
      [else (join (current-directory) path)]))

  ;; A missing file's path still resolves the folders that exist, so the
  ;; first save writes where a later visit will look.
  (define (true-path path)
    (unless (string? path)
      (assertion-violation 'true-path "not a string" path))
    (let resolve ([path (absolute path)])
      (or (host-real-path path)
          (let ([folder (path-parent path)] [name (path-last path)])
            (if (or (string=? folder path) (string=? folder ""))
                path
                (let ([folder (resolve folder)])
                  (cond
                    [(or (string=? name "") (string=? name ".")) folder]
                    [(string=? name "..") (path-parent folder)]
                    [else (join folder name)]))))))))
