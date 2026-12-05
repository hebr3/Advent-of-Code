#lang racket

(define (input->data filename)
  (with-input-from-file filename
    (λ () (port->string (current-input-port)))))

;; Test data
(define data (input->data "input/2026-05.txt"))

(define test "[9] [*9] [/2] [1->9] [oct] [bksp]")

;; Helper Functions
(struct microwave [val presses] #:transparent)

(define (run m)
  (if (empty? (microwave-presses m))
      (microwave-val m)
      (run (microwave ((first (microwave-presses m)) m)
                     (rest (microwave-presses m))))))        

(define (append-func val)
  (λ (m) (+ (* 10 (microwave-val m)) val)))
(define (multiple-func val)
  (λ (m) (* (microwave-val m) val)))
(define (divide-func val)
  (λ (m) (quotient (microwave-val m) val)))
(define (replace-func a b)
  (λ (m) (string->number (string-replace (number->string (microwave-val m)) (number->string a) (number->string b)))))
(define (oct-func)
  (λ (m) (string->number (number->string (microwave-val m) 8))))
(define (bksp-func)
  (λ (m) (quotient (microwave-val m) 10)))
(define (nop-func)
  (λ (m) (microwave-val m)))

(define append-value #px"\\[(.)\\]")
(define multiple-value #px"\\[\\*(.)\\]")
(define divide-value #px"\\[\\/(.)\\]")
(define replace-value #px"\\[(.)->(.)\\]")
(define oct #px"\\[oct\\]")
(define bksp #px"\\[bksp\\]")

(define (parts->buttons part)
  (cond
    [(regexp-match append-value part)
     (append-func (string->number (second (regexp-match append-value part))))]
    [(regexp-match multiple-value part)
     (multiple-func (string->number (second (regexp-match multiple-value part))))]
    [(regexp-match divide-value part)
     (divide-func (string->number (second (regexp-match divide-value part))))]
    [(regexp-match replace-value part)
     (replace-func (string->number (second (regexp-match replace-value part)))
                   (string->number (third (regexp-match replace-value part))))]
    [(regexp-match oct part)
     (oct-func)]
    [(regexp-match bksp part)
     (bksp-func)]
    [else 'error]))

;; Main Function
(define (part-A input)
  (define parts (string-split input " "))
  (define buttons (cons (nop-func) (map parts->buttons parts)))
  (define three-presses (cartesian-product buttons buttons buttons))
  (define results
    (for/list ([presses three-presses])
      (run (microwave 0 presses))))
  (apply + (remove-duplicates results)))

(part-A test)
(part-A data)

(define (part-B input)
  input)

;(part-B test)
;(part-B data)