;; `load-module` finds ../kit/macros.fx from this file's directory;
;; `import-with-syntax` of it then reads the path from the current one.
(define kit-macros (load-module "../kit/macros.fx"))
(import-with-syntax kit-macros)
(unless #f #u)
