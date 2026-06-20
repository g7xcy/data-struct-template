#lang racket

;; const :: a -> b -> a
(define ((const x) _)
  x)

;; flip :: (a -> b -> c) -> b -> a -> c
(define (flip f)
  (lambda (y x)
    (f x y)))


;; compose2 :: (c -> d) -> (a -> b -> c) -> a -> b -> d
(define ((compose2 g f) x y)
  (g (f x y)))


;; converge :: (b -> c -> d) -> (a -> b) -> (a -> c) -> a -> d
(define ((converge f u v) x)
  (f (u x) (v x)))


;; on :: (b -> b -> c) -> (a -> b) -> a -> a -> c
(define ((on g f) x y)
  (g (f x) (f y)))


;; both :: (a -> Boolean) -> (a -> Boolean) -> a -> Boolean
(define ((both p1 p2) x)
  (and (p1 x) (p2 x)))


;; either :: (a -> Boolean) -> (a -> Boolean) -> a -> Boolean
(define ((either p1 p2) x)
  (or (p1 x) (p2 x)))


;; complement :: (a -> Boolean) -> a -> Boolean
(define (complement p)
  (compose not p))

;; juxt :: (a -> b) ... -> a -> List
(define (juxt . fs)
  (lambda (x)
    (map (lambda (f) (f x)) fs)))


;; first* :: (a -> c) -> Pair a b -> Pair c b
(define ((first* f) p)
  (match p
    [(cons x y) (cons (f x) y)]))


;; second* :: (b -> c) -> Pair a b -> Pair a c
(define ((second* f) p)
  (match p
    [(cons x y) (cons x (f y))]))


;; bimap :: (a -> c) -> (b -> d) -> Pair a b -> Pair c d
(define ((bimap f g) p)
  (match p
    [(cons x y) (cons (f x) (g y))]))


(module+ test
  (require rackunit)

  ;; const
  (check-equal? ((const 'dragon) 'ignored) 'dragon)
  (check-equal? ((const 42) "anything") 42)

  ;; flip
  (check-equal? ((flip -) 3 10) 7)
  (check-equal? ((flip cons) '(2 3) 1) '(1 2 3))

  ;; compose2
  (check-equal? ((compose2 abs -) 3 10) 7)
  (check-equal? ((compose2 number->string +) 1 2) "3")
  (check-equal? ((compose2 length append) '(1 2) '(3 4 5)) 5)

  ;; converge
  (check-equal? ((converge list car cadr) '(10 20 30)) '(10 20))

  (define average
    (converge / (lambda (xs) (apply + xs)) length))

  (check-equal? (average '(2 4 6 8)) 5)

  ;; on
  (check-true ((on < string-length) "cat" "dragon"))
  (check-false ((on < string-length) "dragon" "cat"))

  (check-equal?
    (sort '("dragon" "cat" "a" "wyrm")
          (on < string-length))
    '("a" "cat" "wyrm" "dragon"))

  ;; both
  (check-true ((both positive? even?) 4))
  (check-false ((both positive? even?) -4))
  (check-false ((both positive? even?) 3))

  ;; either
  (check-true ((either zero? negative?) 0))
  (check-true ((either zero? negative?) -3))
  (check-false ((either zero? negative?) 3))

  ;; complement
  (check-true ((complement zero?) 3))
  (check-false ((complement zero?) 0))

  ;; juxt, 柯里化版本
  (check-equal?
    ((juxt car cadr length) '(10 20 30))
    '(10 20 3))

  (check-equal?
    ((juxt length reverse) '(1 2 3))
    '(3 (3 2 1)))

  (check-equal?
    ((juxt) 'anything)
    '())

  ;; first* / second* / bimap
  (check-equal?
    ((first* add1) '(1 . dragon))
    '(2 . dragon))

  (check-equal?
    ((second* string-length) '(dragon . "amber"))
    '(dragon . 5))

  (check-equal?
    ((bimap add1 string-length) '(1 . "dragon"))
    '(2 . 6))

  (check-equal?
    ((bimap add1 string-length) '(1 . "dragon"))
    ((second* string-length) ((first* add1) '(1 . "dragon")))))
