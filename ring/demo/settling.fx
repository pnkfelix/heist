; A 3D model that changes as the program runs: the dodecahedron's graph
; being put in space by distance, shown after 0, 1, 2, 4 ... rounds, half
; a second apart. Each is written as a model of one name, so a page shows
; one picture that changes, and its reader's view stays as they left it.
;   bin/heist-run --web ring/demo/settling.fx
; (Not one of ring/examples: what it writes is models, megabytes of
; base64, and it takes its time on purpose.)
(define pure (load-module "../pure.fx"))
(define space (load-module "../space.fx"))
(import pure such petersen (type graph))
(import space spread3-after space-model)
(define say (subr (io stdout) (string) unit) (lambda (s) (tagcase (write-out (string-append s "\n")) (#:done u #u) (#:failed e #u))))
(define g graph
  (such 20 (lambda ((i int) (j int))
             (or (and (< j 10) (or (= j (+ i 1)) (and (= i 0) (= j 9))))
                 (and (>= i 10) (or (= j (+ i 2)) (= (+ j 2) (+ i 10))))
                 (and (< i 10) (= j (+ i 10)))))))
(define* stages (subr (maxeff spin (io stdout) (io clock) (io clock-read) (read (globals g say space-model spread3-after stages))) (int) unit)
  (lambda (rounds)
    (begin
      (say (string-append "after " (int->string rounds) (if (= rounds 1) " round:" " rounds:")))
      (say (space-model "The dodecahedron, settling" g (spread3-after g rounds)))
      (if (>= rounds 256) #u
          (begin (sleep-until (i64+ (clock) (int->i64 500000000)))
                 (stages (if (= rounds 0) 1 (* rounds 2))))))))
;; --slowly: a minute with nothing written, first (for a test of what ends a program that is busy and silent).
(if (and (pair? (the (listof string @a) (args))) (string=? (car (the (listof string @a) (args))) "--slowly"))
    (sleep-until (i64+ (clock) (int->i64 60000000000)))
    #u)
(stages 0)
(say "settled. And Petersen's graph, which is no solid:")
(say (space-model "Petersen's graph" (petersen) (spread3-after (petersen) 300)))
