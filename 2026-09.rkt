#lang racket

;; Test data
(define data (file->string "input/2026-09.txt"))

(define test1 "...#..
......
F...F.
L..7..
......
...#..")

(define result1 "F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ")

(define test2 "F-7
|#|
L-J")

(define result2 test2)

(define test3 "..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........")

(define result3 "F7F-.....7
|||F..|L..
..||FJL-..
...LJF-..J
L..7#L..-7
F..JF-.F7|
|F7#L..|||
|||F...JLJ
||||..---7
LJLJL----J")

;; Helper Functions
(struct pt [x y] #:transparent)
(struct board [w h open placed] #:transparent)
(define options (set 'NE 'NS 'NW 'SE 'SW 'EW))
(define open-north (set 'NS 'SE 'SW))
(define open-south (set 'NS 'NE 'NW))
(define open-east (set 'NW 'SW 'EW))
(define open-west (set 'NE 'SE 'EW))

(define (input->board input)
  (define open (make-hash))
  (define placed (make-hash))

  (define rows (string-split input))
  (for ([row rows][y (in-naturals)])
    (for ([ch row][x (in-naturals)])
      (match ch
        [#\. (hash-set! open (pt x y) options)]
        [#\F (hash-set! placed (pt x y) 'SE)]
        [#\- (hash-set! placed (pt x y) 'EW)]
        [#\7 (hash-set! placed (pt x y) 'SW)]
        [#\| (hash-set! placed (pt x y) 'NS)]
        [#\J (hash-set! placed (pt x y) 'NW)]
        [#\L (hash-set! placed (pt x y) 'NE)]
        [#\# (hash-set! placed (pt x y) 'WALL)]
        [_ 'not-required])))
  (board (string-length (first rows)) (length rows) open placed))

(define (build-nsew p)
  (define x (pt-x p))
  (define y (pt-y p))
  (list (pt x (sub1 y)) (pt x (add1 y)) (pt (add1 x) y) (pt (sub1 x) y)))               

(define (no-connection? p b)
  (match-define (board w h _ placed) b)
  (match-define (pt x y) p)
  (or (< x 0) (>= x w) (< y 0) (>= y h)
      (equal? 'WALL (hash-ref placed p #f))))

(define (clean-board b)
  (match-define (board w h open placed) b)
  (for ([point (hash->list open)])
    (match-define (cons (pt x y) possible) point)
    (match-define (list north south east west) (build-nsew (pt x y)))
    
    ;; Off the board or wall space
    (when (no-connection? north b)
      (set! possible (set-subtract possible open-south)))
    (when (no-connection? south b)
      (set! possible (set-subtract possible open-north)))
    (when (no-connection? east b)
      (set! possible (set-subtract possible open-west)))      
    (when (no-connection? west b) 
      (set! possible (set-subtract possible open-east)))
    
    (hash-set! open (pt x y) possible))
  (board w h open placed))

(define (apply-neighbor possible nb toward-me mine)
  (cond
    [(not nb) possible]
    [(set-member? toward-me nb) (set-intersect possible mine)]
    [else (set-subtract possible mine)]))

(define (shrink-board b)
  (match-define (board w h open placed) b)
  (for ([point (hash->list open)])
    (match-define (cons (pt x y) possible) point)
    (match-define (list north south east west) (build-nsew (pt x y)))
    ;; north: neighbor must open south (open-north), I open north (open-south)
    (set! possible (apply-neighbor possible (hash-ref placed north #f) open-north open-south))
    ;; south: neighbor opens north (open-south), I open south (open-north)
    (set! possible (apply-neighbor possible (hash-ref placed south #f) open-south open-north))
    ;; east:  neighbor opens west (open-east),  I open east (open-west)
    (set! possible (apply-neighbor possible (hash-ref placed east  #f) open-east  open-west))
    ;; west:  neighbor opens east (open-west),  I open west (open-east)
    (set! possible (apply-neighbor possible (hash-ref placed west  #f) open-west  open-east))
    (hash-set! open (pt x y) possible))
  (board w h open placed))

(define (update-board b)
  (let ([done #t])
    (match-define (board w h open placed) b)
    (for ([kv (hash->list open)])
      (match-define (cons p possible) kv)
      (when (= 1 (set-count possible))
        (hash-set! placed p (set-first possible))
        (hash-remove! open p)
        (set! done #f)))
    (if done
        b
        (update-board (shrink-board (board w h open placed))))))

(define (lookup-char v)
  (match v
    ['NE #\L]
    ['NS #\|]
    ['NW #\J]
    ['SE #\F]
    ['SW #\7]
    ['EW #\-]
    ['WALL #\#]
    [#f #\.]
    [_ (error 'should-not-reach)]))

(define (board->string b)
  (match-define (board w h open placed) b)
  (string-join
   (for/list ([y h])
     (list->string
      (for/list ([x w])
        (lookup-char (hash-ref placed (pt x y) #f)))))
   "\n"))

(define (score-board b)
  (match-define (board w h _ placed) b)
  (for/sum ([y h])
    (for/sum ([x w])
      (define pf (+ 1 y (* 1000 x)))
      (match (hash-ref placed (pt x y) #f)
        ['NS (* 2 pf)]
        ['SE (* 5 pf)]
        ['SW (* 7 pf)]
        ['EW (* 3 pf)]
        ['NE (* 11 pf)]
        ['NW (* 13 pf)]
        ['WALL 0]
        [#f 0]
        [_ (error 'should-not-reach)]))))

;; Main Function
(define (part-A input)
  (define b (input->board input))
;  (displayln b)
  (define b* (clean-board b))
;  (displayln b*)
  (define b** (update-board b*))
;  (displayln b**)
  (define b*** (board->string b**))
  (score-board b**))

(part-A test1)
(part-A result1)
(part-A test2)
(part-A result2)
(part-A test3)
(part-A result3)
(part-A data)

(define (part-B input)
  input)
  
;(part-B test1)
;(part-B data)