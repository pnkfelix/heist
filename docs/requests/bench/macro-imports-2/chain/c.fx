;; Imports b.fx's macro from its parameter.
(module-parameters ((m-a (load-moduleof "a.fx")) (m-b (load-moduleof "b.fx" m-a))))
(hide (import-with-syntax m-b (only inc2)))
(define three (inc2 1))
