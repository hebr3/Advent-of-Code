#lang racket

(define (input->data filename)
  (with-input-from-file filename
    (λ () (port->string (current-input-port)))))

;; Test data
(define data (input->data "input/2026-03.txt"))

;; 1 square
(define test0 "#...#
.....
.....
.....
#...#")
(define test1 ".#..#
.....
.....
.#..#
.....
")
(define test2 ".....
.....
.##..
.##..
.....
")
(define test3 "#.###
.##.#
##.##
.#.#.
.##.#
")

;; 2 squares
(define test4 "#..#
.##.
.##.
#..#
")
(define test5 "#...#
.....
..#.#
.....
#.#.#
")
(define test6 "#...#..
.......
..#...#
.......
#...#..
.......
..#...#
")
(define test7 ".##..
.##.#
.....
#.##.
..##.
")

;; 5 squares
(define test8 "#.#.#
.....
#.#.#
.....
#.#.#
")

;; 30 squares
(define test9 "#####
#####
#####
#####
#####
")

;; 1 square
(define test10 "#...#
.....
.....
.....
#...#
")
(define test11 ".#...
....#
.....
#....
...#.
")
(define test12 "..#..
.....
#...#
.....
..#..
")
(define test13 "....#..
.......
#......
.......
......#
.......
..#....
")

;; 6 squares
(define test14 "#..#..#
.......
.......
#..#..#
.......
.......
#..#..#
")
(define test15 "..#....
....#..
.#....#
...#...
#....#.
..#....
....#..
")

;; 5 squares
(define test16 "#.###
.##.#
##.##
.#.#.
.##.#
")

;; 196 squares
(define test17 "#######
#######
#######
#######
#######
#######
#######
")

;; Helper Functions
(struct point [x y] #:transparent)
(define (point<? a b)
  (or (< (point-x a) (point-x b))
      (and (= (point-x a) (point-x b))
           (< (point-y a) (point-y b)))))

(define (input->points in)
  (define forest (map string->list (string-split in #px"\n")))
  (define S (mutable-set))
  (for ([row forest][i (in-naturals)])
    (for ([col row][j (in-naturals)])
      (when (char=? col #\#)
         (set-add! S (point j i)))))
  S)

(define (count-squares S)
  (define lst (sort (set->list S) point<?))
  (define (valid? a b)
    (and (= (point-y a) (point-y b))
         (< (point-x a) (point-x b))))
  (let ([found 0])
    (for* ([p1 lst][p2 lst] #:unless (eq? p1 p2))
      (when (valid? p1 p2)
        (match-let ([(point x1 y1) p1][(point x2 y2) p2])
          (define dx (- x2 x1))
          (define p3 (point x1 (+ y1 dx)))
          (define p4 (point x2 (+ y2 dx)))
          (when (and (set-member? S p3) (set-member? S p4))
              (set! found (add1 found))))))
    found))

(define (count-squares-B S)
  (define lst (sort (set->list S) point<?))
  (define (valid? a b)
    (and (<= (point-y a) (point-y b))
         (< (point-x a) (point-x b))))
  (let ([found 0])
    (for* ([p1 lst][p2 lst] #:unless (eq? p1 p2))
      (when (valid? p1 p2)
        (match-let ([(point x1 y1) p1][(point x2 y2) p2])
          (define dx (- x2 x1))
          (define dy (- y2 y1))
          (define p3 (point (- x1 dy) (+ y1 dx)))
          (define p4 (point (- x2 dy) (+ y2 dx)))
          (when (and (set-member? S p3) (set-member? S p4))
            (set! found (add1 found))))))
    found))

;; Main Function
(define (part-A input)
  (define points (input->points input))
  (count-squares points))


(part-A test0)
(part-A test1)
(part-A test2)
(part-A test3)
(part-A test4)
(part-A test5)
(part-A test6)
(part-A test7)
(part-A test8)
(part-A test9)
(part-A data)

(define (part-B input)
  (define points (input->points input))
  (count-squares-B points))

(part-B test10)
(part-B test11)
(part-B test12)
(part-B test13)
(part-B test14)
(part-B test15)
(part-B test16)
(part-B test17)
(part-B data)