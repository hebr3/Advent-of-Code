#lang racket
(require graph)
;; Test data
(define data (file->string "input/2026-10.txt"))

(define test "###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################")

;; Helper Functions
(define (neighbors p)
  (match-define (list x y) p)
  (list (list x (sub1 y))
        (list x (add1 y))
        (list (sub1 x) y)
        (list (add1 x) y)))

;; Main Function
(define (part-A input)
  (define lines (string-split input))

  (define robots '())
  (define shelters '())
  (define points
    (apply append
           (for/list ([line lines][y (in-naturals)])
             (for/list ([ch line][x (in-naturals)] #:when (member ch (list #\. #\@ #\S)))
               (when (char=? #\@ ch) (set! robots (cons (list x y) robots)))
               (when (char=? #\S ch) (set! shelters (cons (list x y) shelters)))
             (list x y)))))
  (define graph (undirected-graph points))

  (for ([point points])
    (match-define (list north south east west) (neighbors point))
    (when (member north points) (add-edge! graph point north))
    (when (member south points) (add-edge! graph point south))
    (when (member east points) (add-edge! graph point east))
    (when (member west points) (add-edge! graph point west)))

  (for/product ([robot robots][shelter shelters])
    (sub1 (length (fewest-vertices-path graph robot shelter)))))

(part-A test)
(part-A data)

(define (part-B input)
  input)
  
;(part-B test1)
;(part-B data)