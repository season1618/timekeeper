#lang racket

(require "util.rkt")
(require "eval.rkt")

(define r0 init-env)
(define k0 init-cont)
(define m0 init-mcont)

; constant
'constant
(my-eval '#t r0 k0 m0)
(my-eval '#f r0 k0 m0)
(my-eval '1 r0 k0 m0)
(my-eval "hello, world" r0 k0 m0)
(my-eval* '(1 2 3) r0 k0 m0)
(my-eval '(+ 1 2 3) r0 k0 m0)

; variable
'variable
((extend* r0 '(x y z) '(1 2 3)) 'x)
(my-eval '(list x y z) (extend* r0 '(x y z) '(1 2 3)) k0 m0)

; quote
'quote
(my-eval '(quote (1 2 3)) r0 k0 m0)

; lambda
'lambda
((r0 '+) '(1 2 3) r0 k0 m0)
(my-eval '(lambda (x) x) r0 k0 m0)
(my-eval '((lambda (x y z) (+ x y z)) 1 2 3) r0 k0 m0)

; gamma
'gamma
(my-eval '((gamma (e r k) e) 1 2 3) r0 k0 m0)
(my-eval '((gamma (e r k) ((r 'list) 1 2 3))) r0 k0 m0)
(my-eval '((gamma (e r k) ((r (car (list 'list))) 1 2 3))) r0 k0 m0)
(my-eval '((gamma (e r k) (k e)) 1 2 3) r0 k0 m0)
(my-eval '((gamma (e r k) (k (list 1 2 3)))) r0 k0 m0)

; delta
'delta
(my-eval '((delta (e r k) e) 1 2 3) r0 k0 m0)
(my-eval '(quote (1 2 3)) r0 k0 m0)
(my-eval '((delta (e r k) ((r 'list) 1 2 3))) r0 k0 m0)
(my-eval '((delta (e r k) ((r (car (list 'list))) 1 2 3))) r0 k0 m0)
(my-eval '((delta (e r k) (k e)) 1 2 3) r0 k0 m0)
(my-eval '((delta (e r k) (k (list 1 2 3)))) r0 k0 m0)

; meaning
'meaning
(my-eval '((delta (e r k) (meaning (car e) r k)) (list 1 2 3)) r0 k0 m0)
(my-eval '((delta (e r k) (meaning (car e) r (lambda (x) x))) (list 1 2 3)) r0 k0 m0)
