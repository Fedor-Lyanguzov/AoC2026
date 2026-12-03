#lang racket
(require racket/hash)
(require rackunit)
(define // quotient)
(define % remainder)
(define ((input type) in)
  (map string->list (port->list read-line (type in))))
(define input-string (input open-input-string))
(define input-file (input open-input-file))
(define (show . rest)
  (displayln (string-join (map ~a rest) " ")))
(define test-case1 (string-trim "
#.#.#
.....
#.#.#
.....
#.#.#
"))
(define test-case2 (string-trim "
#####
#####
#####
#####
#####
"))
(define test-case3 (string-trim "
..#....
....#..
.#....#
...#...
#....#.
..#....
....#..
"))
(define test-case4 (string-trim "
#.###
.##.#
##.##
.#.#.
.##.#
"))
(define test-case5 (string-trim "
#######
#######
#######
#######
#######
#######
#######
"))
(define test-case6 (string-trim "
#..#..#
.......
.......
#..#..#
.......
.......
#..#..#
"))

(define (field->hash field)
  (for/fold ([res (hash)])
            ([y (in-naturals)]
             [row (in-list field)])
    (hash-union res
                (for/hash ([x (in-naturals)]
                           [c (in-list row)]
                           #:when (equal? c #\#))
                  (values (cons x y) #t)))))

(define (task1 field)
  (let ([field (field->hash field)])
    (for*/sum
        ([p1 (in-hash-keys field)]
         [p2 (in-hash-keys field)]
         #:do ((match-define (cons (cons x1 y1) (cons x2 y2)) (cons p1 p2)))
         #:when (and (> x2 x1) (> y2 y1) (= (- x2 x1) (- y2 y1))))
      (if (and (hash-ref field (cons x2 y1) #f)
               (hash-ref field (cons x1 y2) #f))
          1
          0))))

(define (both-points-in field p1 p2)
  (and (hash-ref field p1 #f)
       (hash-ref field p2 #f)))

(define (both-other-points-in field p1 p2)
  (match-let ([(cons p3 p4) (other-points p1 p2)])
   (both-points-in field p3 p4)))

(define (other-points p1 p2)
  (cons (turn-left p1 p2) (turn-right p1 p2)))

(define (turn-left p1 p2)
  (match-let* ([(cons x1 y1) p1] [(cons x2 y2) p2] [dx (- x2 x1)] [dy (- y2 y1)])
    (let ([dx1 (/ (- dx dy) 2)]
          [dy1 (/ (+ dx dy) 2)])
      (cons (+ x1 dx1) (+ y1 dy1)))))

(define (turn-right p1 p2)
  (match-let* ([(cons x1 y1) p1] [(cons x2 y2) p2] [dx (- x2 x1)] [dy (- y2 y1)])
    (let ([dx2 (/ (+ dx dy) 2)]
          [dy2 (/ (- dy dx) 2)])
      (cons (+ x1 dx2) (+ y1 dy2)))))
        

(define (task2 f)
  (define field (field->hash f))
  (define points (hash-keys field))
  (let go 
    ([points1 points]
     [points2 (cdr points)]
     [res 0])
    (cond
      [(empty? (cdr points1)) (// res 2)]
      [(empty? points2) (go (cdr points1) (cddr points1) res)]
      [else
       (let*
           ([p1 (car points1)]
            [p2 (car points2)]
            [count (if (both-other-points-in field p1 p2) 1 0) ])
         (go points1 (cdr points2) (+ res count)))])))

(match-let ([(cons a b) (other-points (cons 2 0) (cons 3 3))])
  (check-equal? a '(1 . 2))
  (check-equal? b '(4 . 1)))
(match-let ([(cons a b) (other-points (cons 3 3) (cons 2 0))])
  (check-equal? a '(4 . 1))
  (check-equal? b '(1 . 2)))
(match-let ([(cons a b) (other-points (cons 0 0) (cons 1 1))])
  (check-equal? a '(0 . 1))
  (check-equal? b '(1 . 0)))
(match-let ([(cons a b) (other-points (cons 1 1) (cons 0 0))])
  (check-equal? a '(1 . 0))
  (check-equal? b '(0 . 1)))
(match-let ([(cons a b) (other-points (cons 1 0) (cons 0 1))])
  (check-equal? a '(0 . 0))
  (check-equal? b '(1 . 1)))
(match-let ([(cons a b) (other-points (cons 0 1) (cons 1 1))])
  (check-equal? a '(1/2 . 3/2))
  (check-equal? b '(1/2 . 1/2)))

(check-equal? (task1 (input-string test-case1)) 5)
(check-equal? (task1 (input-string test-case2)) 30)
(check-equal? (task2 (input-string test-case3)) 6)
(check-equal? (task2 (input-string test-case6)) 6)
(check-equal? (task2 (input-string test-case4)) 5)
(check-equal? (task2 (input-string test-case5)) 196)
(printf "Day 3 task 1: ~a~n" (task1 (input-file "03input")))
(printf "Day 3 task 2: ~a~n" (task2 (input-file "03input")))
