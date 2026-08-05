#lang racket

(provide my-eval
         my-eval*
         my-apply
         scheme-to-blond
         extend
         extend*
         id
         init-env
         init-cont
         init-mcont
         )

(require "util.rkt")

(define (const? e) (or (boolean? e) (number? e) (string? e)))

(define (my-eval e r k m)
  (cond
    ((const?  e) (k e m))
    ((symbol? e) (k (r e) m))
    ((pair?   e) (my-eval (car e) r (lambda (f m)
                 (my-apply f (cdr e) r k m)) m))
    (else        (printf "invalid expression ~a\n" e))
    ))

(define (my-eval* e* r k m)
  (if (null? e*)
      (k '() m)
      (my-eval  (car e*) r (lambda (v  m)
      (my-eval* (cdr e*) r (lambda (v* m)
          (k (cons v v*) m)) m)) m)))

(define (my-apply f a r k m)
  (match f
    [(cons 'env  f) (my-eval (car a) r (lambda (x m)
                    (my-eval x f k m)) m)]
    [(cons 'cont f) (my-eval (car a) r f m)] ; jumpy
    [else           (f a r k m)]
    ))

(define (quote_ a r k m)
  (k (car a) m))

(define (lambda_ a r_def k_def m_def)
  (k_def (lambda (e* r_app k_app m_app)
           (my-eval* e* r_app (lambda (v* m)
           (my-eval (cadr a)
                    (extend* r_def (car a) v*)
                    k_app
                    m)) m_app))
         m_def))

(define (gamma a r_def k_def m_def)
  (k_def (lambda (e* r_app k_app m_app)
           (let ((r1 (car (s-car m_def))) (k1 (cdr (s-car m_app))) (m1 (s-cdr m_app))) ; environment at the level above the definition
             (my-eval (cadr a)
                      (extend* r1 (car a) (list (exp-up* e*) (env-up r_app) (cont-up k_app) (time)))
                      k1 m1)))
         m_def))

(define (delta a r_def k_def m_def)
  (k_def (lambda (e* r_app k_app m_app)
           (let ((r1 (car (s-car m_app))) (k1 (cdr (s-car m_app))) (m1 (s-cdr m_app))) ; environment at the level above the application
             (my-eval (cadr a)
                      (extend* r1 (car a) (list (exp-up* e*) (env-up r_app) (cont-up k_app) (time)))
                      k1 m1)))
         m_def))

(define (meaning e* r1 k1 m1)
  (let ((e (car e*)) (r (cadr e*)) (k (caddr e*)) (t (cadddr e*)))
       (my-eval e r1 (lambda (a m1)
       (my-eval r r1 (lambda (b m1)
       (my-eval k r1 (lambda (c m1)
       (my-eval t r1 (lambda (t m1)
       (define t0 (time))
       (if (>= t0 t)
        (my-eval (exp-down a) (env-down b) (cont-down c) (s-cons (cons r1 k1) m1))
        (begin (sleep (- t t0))
               (my-eval (exp-down a) (env-down b) (cont-down c) (s-cons (cons r1 k1) m1)))
       )) m1)) m1)) m1)) m1)))

(define (meaning-and e* R K M)
  (match-let [((list t1 e1 r1 t2 e2 r2 k) e*)]
        (let [(th1 (thread (lambda () (meaning (list e1 r1 'id t1) R (lambda (x m) x) M)) #:keep 'results))
              (th2 (thread (lambda () (meaning (list e2 r2 'id t2) R (lambda (x m) x) M)) #:keep 'results))]
             (my-eval k R (lambda (k M)
             (my-apply k (list (wrap-quote (thread-wait th1)) (wrap-quote (thread-wait th2))) R K M)
             ) M)
        )))

(define (meaning-or e* R K M)
  (match-let [((list t1 e1 r1 t2 e2 r2 k) e*)]
        (let [(th1 (thread (lambda () (meaning (list e1 r1 'id t1) R (lambda (x m) x) M)) #:keep 'results))
              (th2 (thread (lambda () (meaning (list e2 r2 'id t2) R (lambda (x m) x) M)) #:keep 'results))]
             (my-eval k R (lambda (k M)
             (sleep 0.1)
             (define th (sync th1 th2))
             (kill-thread (if (eq? th th1) th2 th1))
             (my-apply k (list (wrap-quote (thread-wait th))) R K M)
             ) M)
        )))

(define (wrap-quote v) `(quote ,v))

(define (apply_ e* r k m)
  (my-eval (car e*) r (lambda (f m)
  (my-eval (cadr e*) r (lambda (v* m)
  (my-apply f (map wrap-quote v*) r k m)) m)) m)
  )

(define (par e* r k m)
  (for ([e e*])
    (thread (lambda () (my-eval e r k m))))
  )

; reify
(define (exp-up* e*) (map exp-up e*))
(define (exp-up  e) e)
(define (env-up  r) (cons 'env  r))
(define (cont-up k) (cons 'cont k)) ; jumpy

; reflect
(define (exp-down* e*) (map exp-down e*))
(define (exp-down  e) e)
(define (env-down  r) (cdr r))
(define (cont-down k) (if (procedure? k) (lambda (v m) (k (list `(quote ,v)) init-env init-cont m)) (cdr k)))

; r[x -> v]
(define (extend r x v)
  (lambda (x_)
    (if (eq? x_ x) v (r x_))))

(define (extend* r x* v*)
  (cond [(null?   x*) r]
        [(symbol? x*) (extend r x* v*)]
        [else         (extend* (extend* r (car x*) (car v*)) (cdr x*) (cdr v*))]))

(define (extend-reified r x v)
  (env-up (extend (env-down r) x v)))

(define (extend-reified* r x* v*)
  (env-up (extend* (env-down r) x* v*)))

(define (make-env table)
  (define (env x table)
    (if (null? table)
        (printf "variable '~a' is not found.\n" x)
        (if (eq? (caar table) x)
            (cdar table)
            (env x (cdr table)))))
  (lambda (x) (env x table)))

(define id (lambda (x) x))

(define (scheme-to-blond f)
  (lambda (e* r k m) (my-eval* e* r (lambda (v* m) (k (apply f v*) m)) m)))

(define scheme-fun-table
  (list (cons 'cons  cons )
        (cons 'car   car  )
        (cons 'cdr   cdr  )
        (cons 'caar  caar )
        (cons 'cadr  cadr )
        (cons 'cdar  cdar )
        (cons 'cadar cadar)
        (cons 'caddr caddr)
        (cons 'list list)
        (cons 'null? null?)
        (cons '= =)
        (cons '< <)
        (cons '> >)
        (cons '<= <=)
        (cons '>= >=)
        (cons '+ +)
        (cons '- -)
        (cons '* *)
        (cons '/ /)
        (cons 'ef (lambda (x y z) (if x y z)))
        (cons 'print   print  )
        (cons 'println println)
        (cons 'printf  printf )
        (cons 'extend  extend-reified )
        (cons 'extend* extend-reified*)
        (cons 'id      id)
        ))

(define blond-fun-table
  (append
   (list (cons 'quote quote_)
         (cons 'lambda lambda_)
         (cons 'gamma gamma)
         (cons 'delta delta)
         (cons 'meaning meaning)
         (cons 'meaning-and meaning-and)
         (cons 'meaning-or  meaning-or )
         (cons 'apply apply_)
         (cons 'par par)
         )
   (map (lambda (x) (cons (car x) (scheme-to-blond (cdr x)))) scheme-fun-table)
   ))

(define init-env (make-env blond-fun-table))

(define init-cont (lambda (x m) x))
(define init-mcont (s-cons (cons init-env init-cont) init-mcont))
