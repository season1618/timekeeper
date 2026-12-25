#lang racket

(require "util.rkt")
(require "eval.rkt")

(define r0 init-env)
(define k0 abort)
(define m0 (s-cons (cons init-env abort) m0))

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
(tk-eval '((gamma (t e r k) e) 1 2 3) r0 k0 m0)
(tk-eval '((gamma (t e r k) ((r 'list) 1 2 3))) r0 k0 m0)
(tk-eval '((gamma (t e r k) ((r (car (list 'list))) 1 2 3))) r0 k0 m0)
(tk-eval '((gamma (t e r k) (k e)) 1 2 3) r0 k0 m0)
(tk-eval '((gamma (t e r k) (k (list 1 2 3)))) r0 k0 m0)

; delta
'delta
(tk-eval '((delta (t e r k) e) 1 2 3) r0 k0 m0)
(tk-eval '((delta (t e r k) ((r 'list) 1 2 3))) r0 k0 m0)
(tk-eval '((delta (t e r k) ((r (car (list 'list))) 1 2 3))) r0 k0 m0)
(tk-eval '((delta (t e r k) (k e)) 1 2 3) r0 k0 m0)
(tk-eval '((delta (t e r k) (k (list 1 2 3)))) r0 k0 m0)

; meaning
'meaning
(tk-eval '((delta (t e r k) (meaning t (car e) r k)) (list 1 2 3)) r0 k0 m0)
(tk-eval '((delta (t e r k) (meaning t (car e) r id)) (list 1 2 3)) r0 k0 m0)
