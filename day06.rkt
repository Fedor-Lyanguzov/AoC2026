#lang racket
(require racket/hash)
(require rackunit)
(define // quotient)
(define % remainder)
(define ((input type) in)
  (port->list read-line (type in)))
(define input-string (input open-input-string))
(define input-file (input open-input-file))
(define (show . rest)
  (displayln (string-join (map ~a rest) " ")))

(define test-case1 (string-trim "
7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
"))

(define (parse in)
  (for/fold ([all (hash)])
            ([y (in-list in)])
    (match-let*
        ([(list a b) (string-split y "-")]
         [a (string->number a)]
         [r (map string->number (string-split b ","))])
      (hash-union all (for/hash ([c (in-list r)]) (values (cons a c) #t))))))

(struct graph (vs es) #:transparent)

(define (graph-from-es es)
  (let* ([vs
          (for/fold ([v (hash)]) ([e (in-hash-keys es)])
            (match-let ([(cons a b) e])
              (hash-update (hash-update v a add1 0) b add1 0)))]
         [es
          (hash-union (hash 's (for/hash ([(v c) (in-hash vs)] #:when (< c 4)) (values v #t)))
                      (for/hash ([v1 (in-hash-keys vs)])
                        (let ([ves
                               (hash-union (if (< (hash-ref vs v1) 4) (hash 's #t) (hash))
                                           (for/hash ([v2 (in-hash-keys vs)] #:when (has-e es (cons v1 v2)))
                                             (values v2 #t)))])
                          (values v1 ves))))])
    (graph vs es)))

(define (graph-has-e g e)
  (match-let ([(cons a b) e])
    (hash-ref (hash-ref (graph-es g) a) b #f)))

(define (graph-corners g)
  (for/list ([(a b) (in-hash (graph-vs g))] #:when (= b 2)) a))

(define (has-e es e)
  (match-let ([(cons a b) e])
    (or (hash-ref es (cons a b) #f) (hash-ref es (cons b a) #f))))

(define (task1 in)
  (define all (graph-from-es (parse in)))
  (define start (car (graph-corners all)))
  (define n (sqrt (hash-count (graph-vs all))))
  (define second (hash-keys (hash-remove (hash-ref (graph-es all) start) 's)))
  (let go ([l 2] [res second] [used (for/hash ([x (in-list (cons start second))]) (values x #t))])
    (cond [(= l n) (list-ref res (// (length res) 2))]
          [else (let-values ([(res used) (next-level all res used)])
                  (go (add1 l) res used))])))

(define (next-level g res used)
  (let* ([res
          (let ([es (graph-es g)]
                [res (cons 's (append res (list 's)))])
            (for/fold ([r empty]) ([a (in-list res)] [b (in-list (cdr res))])
              (let* ([ea (hash-ref es a)]
                     [eb (hash-ref es b)]
                     [int (hash-intersect ea eb #:combine (λ (a b) (and a b)))]
                     [rem (hash-filter-keys int (λ (x) (not (or (equal? x 's) (hash-ref used x #f)))))])
                (let ([rr (caar (hash->list rem))])
                  (cond [(or (empty? r) (not (= rr (car r)))) (cons rr r)]
                        [else r])))))]
                      
         [used
          (hash-union used (for/hash ([x (in-list res)]) (values x #t)))])
    (values (reverse res) used)))

(define (make-field in)
  (define all (graph-from-es (parse in)))
  (define start (car (graph-corners all)))
  (define n (sqrt (hash-count (graph-vs all))))
  (define second (hash-keys (hash-remove (hash-ref (graph-es all) start) 's)))
  (let go
    ([r (list second (list start))]
     [l 2]
     [res second]
     [used (for/hash ([x (in-list (cons start second))]) (values x #t))])
    (cond [(= l (sub1 (* 2 n))) r]
          [else (let-values ([(res used) (next-level all res used)])
                  (go (cons res r) (add1 l) res used))])))

(define (task2 in p1 p2 p3 x)
  (let*
      ([n (sqrt (hash-count (graph-vs (graph-from-es (parse in)))))]
       [field (make-field in)]
       [c (coords n field)])
    (match-let ([(cons x y) (hash-ref c x)]) (~a (- 60 x) "," (- 66 y)))))

(define (coords n f)
  (let go ([r (hash)] [f f] [l empty] [x 0] [y 0] [c 0])
    (cond [(and (empty? l) (empty? f)) r]
          [(empty? l) (go r (cdr f) (car f) (if (< c n) c (sub1 n)) (if (< c n) 0 (- c n -1)) (add1 c))]
          [else (go (hash-set r (car l) (cons x y) ) f (cdr l) (sub1 x) (add1 y) c)])))


(check-equal? (task1 (input-string test-case1)) 6)
;(check-equal? (task2 (input-string test-case1) '(11 . 20) '(10 . 22) '(12 . 20) 7) "12,22")
(printf "Day 6 task 1: ~a~n" (task1 (input-file "06input")))
(printf "Day 6 task 2: ~a~n" (task2 (input-file "06input") '(47 . 30) '(29 . 59) '(56 . 35) 2026))
