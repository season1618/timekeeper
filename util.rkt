#lang racket

(provide s-cons s-car s-cdr
         time
         )

(define-syntax s-cons (syntax-rules () ((_ a b) (stream-cons a b))))
(define s-car stream-first)
(define s-cdr stream-rest)

(define (time) (/ (current-inexact-monotonic-milliseconds) 1000))
