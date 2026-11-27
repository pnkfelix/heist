;;; paredit.fx: the commands on s-expressions (sexp.fx) -- motion, paredit,
;;; and RET's and TAB's indentation -- and their keys, out of frame.fx so
;;; that the frame needs no language's reader. The keys bound by name stay
;;; the frame's: RET and TAB (its keymap), and paredit's own while
;;; `paredit-on` (frame.fx, M-x paredit-mode).
(module-parameters ((m-base (load-moduleof "base.fx") #:qualified)
                    (m-buffer (load-moduleof "buffer.fx" m-base) #:qualified)
                    (m-keymap (load-moduleof "keymap.fx" m-base) #:qualified)
                    (m-sexp (load-moduleof "sexp.fx" m-base m-buffer) #:qualified)
                    (m-frame (load-moduleof "frame.fx" m-base m-buffer m-keymap) #:qualified)))
(hide (import m-keymap define-key!))
(hide (import m-sexp sexp-motion forward-sexp backward-sexp up-list down-list kill-sexp
              paredit-open paredit-close paredit-doublequote paredit-backward-delete
              paredit-forward-delete paredit-kill slurp-forward barf-forward splice-sexp
              raise-sexp wrap-round indent-for-tab newline-and-indent))
(hide (import m-frame define-command!))

(define-command! "forward-sexp" (sum #:on-buffer (sexp-motion forward-sexp "No sexp after point")))
(define-command! "backward-sexp" (sum #:on-buffer (sexp-motion backward-sexp "No sexp before point")))
(define-command! "backward-up-list" (sum #:on-buffer (sexp-motion up-list "Not in a list")))
(define-command! "down-list" (sum #:on-buffer (sexp-motion down-list "No list after point")))
(define-command! "kill-sexp" (sum #:on-buffer (kill-sexp)))
(define-command! "paredit-open-round" (sum #:on-buffer (paredit-open)))
(define-command! "paredit-close-round" (sum #:on-buffer (paredit-close)))
(define-command! "paredit-doublequote" (sum #:on-buffer (paredit-doublequote)))
(define-command! "paredit-backward-delete" (sum #:on-buffer (paredit-backward-delete)))
(define-command! "paredit-forward-delete" (sum #:on-buffer (paredit-forward-delete)))
(define-command! "paredit-kill" (sum #:on-buffer (paredit-kill)))
(define-command! "paredit-forward-slurp-sexp" (sum #:on-buffer (slurp-forward)))
(define-command! "paredit-forward-barf-sexp" (sum #:on-buffer (barf-forward)))
(define-command! "paredit-splice-sexp" (sum #:on-buffer (splice-sexp)))
(define-command! "paredit-raise-sexp" (sum #:on-buffer (raise-sexp)))
(define-command! "paredit-wrap-round" (sum #:on-buffer (wrap-round)))
(define-key! "C-M-f" "forward-sexp")
(define-key! "C-M-b" "backward-sexp")
(define-key! "C-M-u" "backward-up-list")
(define-key! "C-M-d" "down-list")
(define-key! "C-M-k" "kill-sexp")
(define-key! "C-<right>" "paredit-forward-slurp-sexp")
(define-key! "C-<left>" "paredit-forward-barf-sexp")
(define-key! "M-s" "paredit-splice-sexp")
(define-key! "M-r" "paredit-raise-sexp")
(define-key! "M-(" "paredit-wrap-round")
(define-command! "newline" (sum #:on-buffer (newline-and-indent)))
(define-command! "indent-for-tab-command" (sum #:on-buffer (indent-for-tab)))
