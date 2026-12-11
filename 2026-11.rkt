#lang racket

;; Test data
(define data (file->string "input/2026-11.txt"))

(define test "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359")

;; Helper Functions
(define rx-fn  #px"^acc = (-?\\d+|acc) ([-\\+]) (-?\\d+|acc)$")
(define rx-fnp #px"^acc = (-?\\d+|acc) ([-\\+]) (-?\\d+|acc) if (-?\\d+|acc) (>|<) (-?\\d+|acc)$")

(define (regex-line line)
  (or (regexp-match rx-fn line)
      (regexp-match rx-fnp line)
      (error 'parse-line "no match for ~a" line)))

(define (op->proc op)
  (if (string=? op "+") + -))
(define (cp->proc cp)
  (if (string=? cp ">") > <))

(define (make-fn op a b)
  (match (list a)
    [(list "acc") (λ (x) ((op->proc op) x (string->number b)))]
    [(list _)     (λ (x) ((op->proc op) (string->number a) x))]
    [_            (error 'make-fn "no match for ~a" (list op a))]))

(define (make-fnp op a b cp c d)
  (match (list a c)
    [(list "acc" "acc") (λ (x) (if ((cp->proc cp) x (string->number d)) ((op->proc op) x (string->number b)) x))]
    [(list "acc" _)     (λ (x) (if ((cp->proc cp) (string->number c) x) ((op->proc op) x (string->number b)) x))]
    [(list _ "acc")     (λ (x) (if ((cp->proc cp) x (string->number d)) ((op->proc op) (string->number a) x) x))]
    [(list _ _)         (λ (x) (if ((cp->proc cp) (string->number c) x) ((op->proc op) (string->number a) x) x))]
    [_                  (error 'make-fnp "no match for ~a" (list op a cp c))]))

(define (line->func line)
  (match (regex-line line)
    [(list _ a op b)
     (make-fn op a b)]
    [(list _ a op b c p d)
     (make-fnp op a b p c d)]))

;; Main Function
(define (part-A input)
  (for/fold ([acc 2026])
            ([line (string-split input #px"\r?\n")])
    ((line->func line) acc)))
  

(part-A test)
(part-A data)

(define (part-B input)
  input)
  
;(part-B test)
;(part-B data)