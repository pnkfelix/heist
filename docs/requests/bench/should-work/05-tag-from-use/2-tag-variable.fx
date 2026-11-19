;; A tagcase arm whose tag a use gives (a `label` part).
(define-type v (sumof (int int) (str string)))
(define-syntax want
  (macro (_ label x @ bvar expr body @ expr) expr (bind x in body))
  (syntax-rules ((_ t x e body) (tagcase e (t x body) (else y 0)))))
(want #:str s (the v (sum str "abc")) (string-length s))
