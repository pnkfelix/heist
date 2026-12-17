;; What is the key region of a table whose keys have no region? Any: so `const` is tried, to have no write.
(define ages (the (mapping string int @t) (make-mapping (identity-of string))))
(mapping-set! ages "ada" 36)
(mapping-ref ages "ada" -1)
