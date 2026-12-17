;; A serving loop for front, written once: the host gives its state's type, and a handler of any effect.
(define server-m (load-module "/home/pnkfelix/Dev/LangPlay/heist/front/server.fx"))
(import server-m poll respond! send! stop! (type server event events) (effect front-eff))
(define http-m server-m::http)
(import http-m (type request))
(define kit-macros (load-module "/home/pnkfelix/Dev/LangPlay/heist/kit/macros.fx"))
(import-with-syntax kit-macros (only loop))

;; what a handler says: go on with this state, or stop with this exit code
(define-type next (poly ((s type)) (sumof (#:go s) (#:stop int))))

(define serve
  (poly ((s type) (e effect))
    (subr (maxeff front-eff e (io clock) nondet (read @globals))
          (server s (subr e (request) bool) (subr e (server s event) (sumof (#:go s) (#:stop int))) (subr e (server s) (sumof (#:go s) (#:stop int))))
          int))
  (plambda ((s type) (e effect))
    (lambda (sv st allow? on-event on-idle)
      (loop wait (maxeff front-eff e (io clock) nondet (read @globals)) ((sv server sv) (st s st)) int
        (begin
          (pselect ((process-news) p #u)
                   ((sleep-until (i64+ (clock) (int->i64 1000000000))) u #u))
          (let ((polled (poll sv (lambda ((r request)) #t))))
            (loop each (maxeff front-eff e (io clock) nondet (read @globals)) ((evs events (extract polled #:events)) (st s st)) int
              (if (null? evs)
                  (tagcase (on-idle (extract polled #:server) st) (#:go st (wait (extract polled #:server) st)) (#:stop code code))
                  (tagcase (on-event (extract polled #:server) st (car evs))
                    (#:go st (each (cdr evs) st))
                    (#:stop code code))))))))))

;; a host: its state a count kept in a region of its own name, its handler writing there and to stdout
(define hits (ref int @host) (new 0))
(define-effect host-eff (maxeff front-eff (io stdout) (read @host) (write @host) (read @globals)))
(define handle (subr host-eff (server int event) (sumof (#:go int) (#:stop int)))
  (lambda (sv n ev)
    (tagcase ev
      (#:request q (begin (set hits (+ (get hits) 1)) (respond! sv (extract q #:conn) 200 "text/plain" "hello") (sum #:go (+ n 1))))
      (#:message m (if (string=? (extract m #:text) "q") (begin (stop! sv) (sum #:stop 0)) (sum #:go n)))
      (else y (sum #:go n)))))
(define run (subr (maxeff host-eff (io clock) nondet) (server) int)
  (lambda (sv) (serve sv 0 (lambda ((r request)) (> (get hits) -1)) handle (lambda ((sv server) (n int)) (sum #:go n)))))
