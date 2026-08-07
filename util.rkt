#lang racket

(provide s-cons s-car s-cdr
         wrap-quote
         time
         )

(define-syntax s-cons (syntax-rules () ((_ a b) (stream-cons a b))))
(define s-car stream-first)
(define s-cdr stream-rest)

(define (wrap-quote v) `(quote ,v))

(define (time) (/ (current-inexact-monotonic-milliseconds) 1000))
