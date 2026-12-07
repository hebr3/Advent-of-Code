#lang racket

;; Test data
(define data (file->string "input/2026-07.txt"))

(define test "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B")

;; Helper Functions
(define (between a b)
  (let ([ax (car a)][ay (cdr a)][bx (car b)][by (cdr b)])
    (cons (/ (+ ax bx) 2) (/ (+ ay by) 2))))
(define (delta dx dy a)
  (let ([ax (car a)][ay (cdr a)])
    (cons (+ ax dx) (+ ay dy))))

(define is-at? #px"(\\S+) is at (\\d+),(\\d+)")
(define is-from? #px"(\\S+) is ([-\\+]\\d+),([-\\+]\\d+) from (\\S+)")
(define is-between? #px"(\\S+) is between (\\S+) and (\\S+)")

(define (parse-line known unknown str)
  (match str
    [(pregexp is-at? (list _ node x y))
     (hash-set! known node (cons (string->number x) (string->number y)))]
    [(pregexp is-from? (list _ node dx dy source))
     (hash-set! unknown node (list 'is-from (string->number dx) (string->number dy) source))]
    [(pregexp is-between? (list _ node s1 s2))
     (hash-set! unknown node (list 'is-between s1 s2))]))

(define (solve known unknown node)
  (define current (hash-ref unknown node))
  (match current
    [(list 'is-between a b)
     (between (follow known unknown a) (follow known unknown b))]
    [(list 'is-from dx dy a)
     (delta dx dy (follow known unknown a))]))

(define (follow known unknown node)
  (if (hash-has-key? known node)
      (hash-ref known node)
      (solve known unknown node)))

;; Main Function
(define (part-A input)
  (define lines (string-split input "\n"))
  (define KNOWN (make-hash))
  (define UNKNOWN (make-hash))
  (for ([line lines]) (parse-line KNOWN UNKNOWN line))
  (follow KNOWN UNKNOWN "SHOVEL"))

(part-A test)
(part-A data)

(define (part-B input)
  input)

;(part-B test)
;(part-B data)