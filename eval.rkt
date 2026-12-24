#lang racket

(provide tk-eval
         tk-eval*
         tk-apply
         tk-fix
         scheme-to-tk
         extend
         extend*
         id
         init-env
         init-cont
         init-mcont
         )

(require "util.rkt")

(define (const? e) (or (boolean? e) (number? e) (string? e)))

(define (tk-eval e r k m)
  (cond [(const?  e) (k e m)]
        [(symbol? e) (k (r e) m)]
        [(pair?   e) (tk-eval (car e) r (lambda (f m)
                     (tk-apply f (cdr e) r k m)) m)]
        [else        (printf "invalid expression ~a\n" e)]
        ))

(define (tk-eval* e* r k m)
  (if (null? e*)
      (k '() m)
      (tk-eval  (car e*) r (lambda (v  m)
      (tk-eval* (cdr e*) r (lambda (v* m)
          (k (cons v v*) m)) m)) m)))

(define (tk-apply f a r k m)
  (match f
    [(cons 'env  f) (tk-eval (car a) r (lambda (x m)
                    (tk-eval x f k m)) m)]
    [(cons 'cont f) (tk-eval (car a) r f (s-cons (cons r k) m))]
    [else           (f a r k m)]
    ))

(define (tk-fix F)
  (letrec ([f (lambda (a r k m) (F (list (wrap-quote f)) r (lambda (f m) (f a r k m)) m))])
          f))

(define (quote_ a r k m)
  (k (car a) m))

(define (lambda_ a r_def k_def m_def)
  (k_def (lambda (e* r_app k_app m_app)
           (tk-eval* e* r_app (lambda (v* m)
           (tk-eval (cadr a)
                    (extend* r_def (car a) v*)
                    k_app
                    m)) m_app))
         m_def))

(define (gamma a r_def k_def m_def)
  (k_def (lambda (e* r_app k_app m_app)
           (let ([r1 (car (s-car m_def))] [k1 (cdr (s-car m_app))] [m1 (s-cdr m_app)]) ; environment at the level above the definition
                (tk-eval (cadr a)
                          (extend* r1 (car a) (list (time) (exp-up* e*) (env-up r_app) (cont-up k_app)))
                          k1 m1)))
         m_def))

(define (delta a r_def k_def m_def)
  (k_def (lambda (e* r_app k_app m_app)
           (let ([r1 (car (s-car m_app))] [k1 (cdr (s-car m_app))] [m1 (s-cdr m_app)]) ; environment at the level above the application
                (tk-eval (cadr a)
                          (extend* r1 (car a) (list (time) (exp-up* e*) (env-up r_app) (cont-up k_app)))
                          k1 m1)))
         m_def))

(define (meaning e* r1 k1 m1)
  (match-let ([(list t e r k) e*])
             (tk-eval t r1 (lambda (t m1)
             (tk-eval e r1 (lambda (e m1)
             (tk-eval r r1 (lambda (r m1)
             (tk-eval k r1 (lambda (k m1)
             (define t0 (time))
             (if (>= t0 t)
                 (tk-eval (exp-down e) (env-down r) (cont-down k) (s-cons (cons r1 k1) m1))
                 (begin (sleep (- t t0))
                        (tk-eval (exp-down e) (env-down r) (cont-down k) (s-cons (cons r1 k1) m1)))
             )) m1)) m1)) m1)) m1)))

(define (meaning-and e* R K M)
  (match-let ([(list t1 e1 r1 t2 e2 r2 k) e*])
        (let ([ch1 (make-channel)] [ch2 (make-channel)])
             (thread (lambda () (meaning (list t1 e1 r1 (list 'quote (scheme-to-tk (lambda (x) (channel-put ch1 x))))) R (lambda (x m) x) M)) #:pool 'own)
             (thread (lambda () (meaning (list t2 e2 r2 (list 'quote (scheme-to-tk (lambda (x) (channel-put ch2 x))))) R (lambda (x m) x) M)) #:pool 'own)
             (thread-wait (thread (lambda ()
              (tk-eval k R (lambda (k M)
              (tk-apply k (list (wrap-quote ch1) (wrap-quote ch2)) R K M)
              ) M)
             ) #:pool 'own))
        )))

(define (meaning-or e* R K M)
  (match-let ([(list t1 e1 r1 t2 e2 r2 k) e*])
        (let ([th1 (thread (lambda () (meaning (list t1 e1 r1 'id) R (lambda (x m) x) M)) #:keep 'results)]
              [th2 (thread (lambda () (meaning (list t2 e2 r2 'id) R (lambda (x m) x) M)) #:keep 'results)])
             (tk-eval k R (lambda (k M)
             (sleep 0.01)
             (define th (sync th1 th2))
             (kill-thread (if (eq? th th1) th2 th1))
             (tk-apply k (list (wrap-quote (thread-wait th))) R K M)
             ) M)
        )))

(define (apply_ e* r k m)
  (tk-eval (car  e*) r (lambda (f  m)
  (tk-eval (cadr e*) r (lambda (v* m)
  (tk-apply f (map wrap-quote v*) r k m)) m)) m)
  )

; reify
(define (exp-up* e*) (map exp-up e*))
(define (exp-up  e) e)
(define (env-up  r) (cons 'env  r))
(define (cont-up k) (cons 'cont k))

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

; (define id (lambda (e* r k m) (tk-eval* e* r (lambda (v* m) (k (car v*) m)) m)))
; (define id-cont
;   (lambda (e* r k m)
;     (tk-eval* e* r (lambda (v* m)
;     (match-let ([(cons r1 k1) (s-car m)] [m1 (s-cdr m)])
;       (tk-eval (wrap-quote (car v*)) r1 k1 m1)
;     )) m)
;   ))

(define id-cont
  (lambda (x m)
    (match-let ([(cons r1 k1) (s-car m)] [m1 (s-cdr m)])
      (tk-eval (wrap-quote x) r1 k1 m1)
    ))
  )

(define (scheme-to-tk f)
  (lambda (e* r k m) (tk-eval* e* r (lambda (v* m) (k (apply f v*) m)) m)))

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
        (cons 'get     channel-get)
        ))

(define tk-fun-table
  (append
   (list (cons 'quote quote_)
         (cons 'lambda lambda_)
         (cons 'gamma gamma)
         (cons 'delta delta)
         (cons 'meaning meaning)
         (cons 'meaning-and meaning-and)
         (cons 'meaning-or  meaning-or )
         (cons 'apply apply_)
         (cons 'id-cont (cons 'cont id-cont))
         )
   (map (lambda (x) (cons (car x) (scheme-to-tk (cdr x)))) scheme-fun-table)
   ))

(define init-env (make-env tk-fun-table))

(define init-cont (lambda (x m) x))
(define init-mcont (s-cons (cons init-env init-cont) init-mcont))
