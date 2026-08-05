#lang racket

(require "util.rkt")
(require "eval.rkt")

(define r0 init-env)
(define k0 init-cont)
(define m0 init-mcont)

; constant
'constant
(tk-eval '#t r0 k0 m0)
(tk-eval '#f r0 k0 m0)
(tk-eval '1 r0 k0 m0)
(tk-eval "hello, world" r0 k0 m0)
(tk-eval* '(1 2 3) r0 k0 m0)
(tk-eval '(+ 1 2 3) r0 k0 m0)

; variable
'variable
((extend* r0 '(x y z) '(1 2 3)) 'x)
(tk-eval '(list x y z) (extend* r0 '(x y z) '(1 2 3)) k0 m0)

; quote
'quote
(tk-eval '(quote (1 2 3)) r0 k0 m0)

; lambda
'lambda
((r0 '+) '(1 2 3) r0 k0 m0)
(tk-eval '(lambda (x) x) r0 k0 m0)
(tk-eval '((lambda (x y z) (+ x y z)) 1 2 3) r0 k0 m0)

; gamma
'gamma
(tk-eval '((gamma (e r k t) e) 1 2 3) r0 k0 m0)
(tk-eval '((gamma (e r k t) ((r 'list) 1 2 3))) r0 k0 m0)
(tk-eval '((gamma (e r k t) ((r (car (list 'list))) 1 2 3))) r0 k0 m0)
(tk-eval '((gamma (e r k t) (k e)) 1 2 3) r0 k0 m0)
(tk-eval '((gamma (e r k t) (k (list 1 2 3)))) r0 k0 m0)

; delta
'delta
(tk-eval '((delta (e r k t) e) 1 2 3) r0 k0 m0)
(tk-eval '((delta (e r k t) ((r 'list) 1 2 3))) r0 k0 m0)
(tk-eval '((delta (e r k t) ((r (car (list 'list))) 1 2 3))) r0 k0 m0)
(tk-eval '((delta (e r k t) (k e)) 1 2 3) r0 k0 m0)
(tk-eval '((delta (e r k t) (k (list 1 2 3)))) r0 k0 m0)

; meaning
'meaning
(tk-eval '((delta (e r k t) (meaning (car e) r k t)) (list 1 2 3)) r0 k0 m0)
(tk-eval '((delta (e r k t) (meaning (car e) r id t)) (list 1 2 3)) r0 k0 m0)
