#lang racket

(require "util.rkt")
(require "eval.rkt")

(define (repl-env-cont level)
  (define repl-env init-env)
  (define (set-env! env) (set! repl-env env))
  (define (define_ a r k m)
    (my-eval (cadr a) r (lambda (v m)
    (set-env! (extend repl-env (car a) v))
    (k (car a)
    m)) m))
  (set-env! (extend* repl-env
                    (list 'set-env! 'define)
                    (list (scheme-to-blond (lambda (reified-env) (set-env! (cdr reified-env)))) define_)
                    ))

  (define (repl-cont iter)
    (lambda (v m)
      (printf "~a-~a: ~a\n" level iter v)
      (printf "~a-~a> " level (+ iter 1))
      (let ((e (read)))
        (my-eval e repl-env (repl-cont (+ iter 1)) m))
      ))

  (cons repl-env (repl-cont 0))
  )

(define (repl-mcont level)
  (s-cons (repl-env-cont level) (repl-mcont (+ level 1))))

(let ((m (repl-mcont 0)))
  (let ((r (car (s-car m))) (k (cdr (s-car m))) (m (s-cdr m)))
    (my-eval "start" r k m)))
