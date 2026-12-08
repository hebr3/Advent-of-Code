#lang racket

;; Test data
(define data (file->string "input/2026-08.txt"))

(define test "Seed: abcde
Password start: 60
Password length: 8")

;; Helper Functions
(define mask #rx"Seed: ([a-z]+)\nPassword start: ([0-9]+)\nPassword length: ([0-9]+)")

;; smallest n such that n(n+1)/2 > x
(define (calc-steps x [n 1])
  (if (< x (* n (+ n 1) 1/2))
      n
      (calc-steps x (add1 n))))

(define (reverse-string str)
  (list->string (reverse (string->list str))))

(define (extend-seed seed step)
  (define sub (substring seed step (add1 (* 2 step))))
  (define rev-sub (reverse-string sub))
  (string-append seed rev-sub))

(define (read-password seed start length)
  (substring seed start (+ start length)))

;; Main Function
(define (part-A input)
  (match-define (list _ seed start-str len-str) (regexp-match mask input))
  (define password-start (sub1 (string->number start-str))) ;; 0 indexed
  (define password-length (string->number len-str))
  (define seed-length (string-length seed))
  (define steps (calc-steps (+ seed-length password-start password-length)))
  (let ([seed* seed])
    (for ([step steps])
      (set! seed* (extend-seed seed* step)))
    (read-password seed* password-start password-length)))

(part-A test)
(part-A data)

(define (part-B input)
  input)

;(part-B test)
;(part-B data)