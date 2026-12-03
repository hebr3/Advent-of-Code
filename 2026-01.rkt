#lang racket

(define (input->data filename)
  (with-input-from-file filename
    (λ () (port->string (current-input-port)))))

;; Test data
(define data (input->data "input/2026-01.txt"))

(define test "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
")

;; Helper Functions
(define (str->nums str)
  (map string->number (string-split str "\n")))

(define (sort-count nums)
  (define G (group-by (λ (x) x) nums))
  (define s1 (sort G (λ (a b) (> (length a) (length b)))))
  (map car s1))


;; Main Function
(define (part-A input)
  (define nums (str->nums input))
  (define s (sort-count nums))
  (apply * (take s 3)))

(part-A test)
(part-A data)

(define (part-B input)
  (define nums (str->nums input))
  (define s (sort-count nums))
  (apply * (take (reverse s) 3)))

(part-B test)
(part-B data)