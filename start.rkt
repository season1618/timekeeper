#lang racket

(require "util.rkt")
(require "eval.rkt")

(define exec-mcont (s-cons (cons init-env abort) exec-mcont))

(define (exec env in)
  (match (read in)
    [(? eof-object?) env]
    [`(import ,path) (let ([env (exec env (open-input-file path))])
                          (exec env in))]
    [`(define ,x ,e) (let ([v (tk-eval `(lambda (,x) ,e) env (lambda (F m) (tk-fix F)) exec-mcont)])
                          (exec (extend env x v) in))]
    [e               (begin (printf "> ~a\n" e)
                            (printf "~a\n" (tk-eval e env abort exec-mcont))
                            (exec env in))]
    ))

(define (repl-env-cont level)
  (define repl-env init-env)

  (define (repl-cont env iter)
    (lambda (v m)
      (printf "~a-~a: ~a\n" level iter v)
      (printf "~a-~a> " level (+ iter 1))
      (match (read)
        [`(import ,path) ((repl-cont (exec env (open-input-file path)) (+ iter 1)) path m)]
        [`(define ,x ,e) (tk-eval `(lambda (,x) ,e) env (lambda (F m)
                         ((repl-cont (extend env x (tk-fix F)) (+ iter 1)) x m)) m)]
        [e               (tk-eval e env (repl-cont env (+ iter 1)) m)]
        )))

  (cons repl-env (repl-cont repl-env 0))
  )

(define (repl-mcont level)
  (s-cons (repl-env-cont level) (repl-mcont (+ level 1))))

(match (current-command-line-arguments)
  [(vector)      (let ((m (repl-mcont 0)))
                   (let ((r (car (s-car m))) (k (cdr (s-car m))) (m (s-cdr m)))
                     (tk-eval "start" r k m)))]
  [(vector path) (void (exec init-env (open-input-file path)))]
  )
