#lang racket

(define (input->data filename)
  (with-input-from-file filename
    (λ () (port->string (current-input-port)))))

;; Test data
(define data (input->data "input/2026-02.txt"))

(define test0 "obbvb")
(define test1 "roygbv")
(define test2 "vbgyor")
(define test3 "vvvvvv")

(define test4 "rybryb")
(define test5 "vrvbvg")
(define test6 "groovyyoyo")
(define test7 "roygbvroygbvroygbv")

;; Helper Functions
(define colors (string->list "roygbv"))
(define possible (append (combinations colors 2) (map reverse (combinations colors 2))))

(define (diff a b)
  (define a* (index-of colors a))
  (define b* (index-of colors b))
  (cond
    [(= a* b*) 6]
    [(> b* a*) (- b* a*)]
    [else (- b* a* -6)]))

(define (rearrange lst)
  (define order (string->list "rvbgyo"))
  (define (color<? a b)
    (< (index-of order a) (index-of order b)))
  (sort lst color<?))

;; Main Function
(define (part-A input)
  (define points (string->list input))
  (for/sum ([a (cons #\r points)][b points])
    (diff a b)))


(part-A test0)
(part-A test1)
(part-A test2)
(part-A test3)
(part-A data)

(define (part-B input)
  (define points (rearrange (string->list input)))
  (for/sum ([a (cons #\r points)][b points])
    (diff a b)))

(part-B test4)
(part-B test5)
(part-B test6)
(part-B test7)
(part-B data)