#lang racket

(require "util.rkt")
(require "eval.rkt")

(define (Z F)
  `((lambda (g) (,F (lambda x (apply (g g) x))))
     (lambda (g) (,F (lambda x (apply (g g) x)))))
  )

(define (repl-env-cont level)
  (define repl-env init-env)

  (define (repl-cont env iter)
    (lambda (v m)
      (printf "~a-~a: ~a\n" level iter v)
      (printf "~a-~a> " level (+ iter 1))
      (match (read)
        [(list 'define x e) (my-eval (Z `(lambda (,x) ,e)) env (lambda (v m)
                            ((repl-cont (extend env x v) (+ iter 1)) x m)) m)]
        [e                  (my-eval e env (repl-cont env (+ iter 1)) m)]
        )))

  (cons repl-env (repl-cont repl-env 0))
  )

(define (repl-mcont level)
  (s-cons (repl-env-cont level) (repl-mcont (+ level 1))))

(let ((m (repl-mcont 0)))
  (let ((r (car (s-car m))) (k (cdr (s-car m))) (m (s-cdr m)))
    (my-eval "start" r k m)))
