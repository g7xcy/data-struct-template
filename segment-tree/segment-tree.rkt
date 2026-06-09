#lang racket

(provide
  segment-tree?
  make-segment-tree
  segment-tree-query
  segment-tree-update!
  segment-tree-len)

;; ============================================================
;; Segment Tree
;;
;; provide:
;;
;; 1. make-leaf : A -> Node
;;
;; 2. merge : Node -> Node -> Node, where
;;   (merge a (merge b c)) = (merge (merge a b) c)
;;
;; ============================================================


;; segment-tree ::
;;   raw       : Vectorof (U Node #f)
;;   len       : Integer
;;   make-leaf : A -> Node
;;   merge     : Node -> Node -> Node
;;
;;   root = 1
;;   left-child  = (* 2 pos)
;;   right-child = (add1 (* 2 pos))
;;
(struct segment-tree (raw len make-leaf merge)
  #:transparent)

;; make-segment-tree :: Vectorof A -> (A -> Node) -> (Node -> Node -> Node) -> SegmentTree
(define (make-segment-tree vec make-leaf merge)
  (if (vector-empty? vec)
      (error 'make-segment-tree "empty vector")
      (let* ([vec-len (vector-length vec)]
             [st-len (* 4 vec-len)]
             [raw (make-vector st-len #f)]
             [build! (build! make-leaf merge vec raw)])
        (build! 1 0 (sub1 vec-len))
        (segment-tree raw vec-len make-leaf merge))))


;; build! :: (A -> Node)
;;        -> (Node -> Node -> Node)
;;        -> Vectorof A
;;        -> Vectorof (U Node #f)
;;        -> Integer
;;        -> Integer
;;        -> Integer
;;        -> Node
(define ((build! make-leaf merge vec raw) pos left right)
  (let build-rec ([pos pos]
                  [left left]
                  [right right])
    (if (= left right)
        (let ([node (make-leaf (vector-ref vec left))])
          (vector-set! raw pos node)
          node)
        (let* ([mid (quotient (+ left right) 2)]
               [left-child-pos (* 2 pos)]
               [right-child-pos (add1 left-child-pos)]
               [left-child-node (build-rec left-child-pos left mid)]
               [right-child-node (build-rec right-child-pos (add1 mid) right)]
               [current-node (merge left-child-node right-child-node)])
          (vector-set! raw pos current-node)
          current-node))))


;; segment-tree-query :: SegmentTree -> Integer -> Integer -> Node
(define (segment-tree-query st q-left q-right)
  (let ([len (segment-tree-len st)])
    (if (not (and
               (<= q-left q-right)
               (>= q-left 0)
               (< q-right len)))
        (error 'segment-tree-query "invalid query range")
        (query-rec st 1 0 (sub1 len) q-left q-right))))


;; query-rec :: SegmentTree
;;           -> Integer
;;           -> Integer
;;           -> Integer
;;           -> Integer
;;           -> Integer
;;           -> Node
(define (query-rec st pos left right q-left q-right)
  (let* ([merge (segment-tree-merge st)]
         [raw (segment-tree-raw st)])
    (if (and (<= q-left left) (<= right q-right))
        (vector-ref raw pos)
        (let* ([mid (quotient (+ left right) 2)]
               [left-child-pos (* 2 pos)]
               [right-child-pos (add1 left-child-pos)])
          (cond
            [(<= q-right mid) (query-rec st left-child-pos left mid q-left q-right)]
            [(< mid q-left) (query-rec st right-child-pos (add1 mid) right q-left q-right)]
            [else (merge
                    (query-rec st left-child-pos left mid q-left mid)
                    (query-rec st right-child-pos (add1 mid) right (add1 mid) q-right))])))))


;; segment-tree-update! :: SegmentTree -> Integer -> A -> Void
(define (segment-tree-update! st index new-val)
  (let ([len (segment-tree-len st)])
    (if (not (and
               (>= index 0)
               (< index len)))
        (error 'segment-tree-update! "invalid index")
        (update-rec! st 1 0 (sub1 len) index new-val))
    (void)))


;; update-rec! :: SegmentTree
;;             -> Integer
;;             -> Integer
;;             -> Integer
;;             -> Integer
;;             -> A
;;             -> Void
(define (update-rec! st pos left right index new-val)
  (let ([raw (segment-tree-raw st)]
        [make-leaf (segment-tree-make-leaf st)]
        [merge (segment-tree-merge st)])
    (if (= left right)
        (vector-set! raw pos (make-leaf new-val))
        (let* ([mid (quotient (+ left right) 2)]
               [left-child-pos (* 2 pos)]
               [right-child-pos (add1 left-child-pos)])
          (if (<= index mid)
              (update-rec! st left-child-pos left mid index new-val)
              (update-rec! st right-child-pos (add1 mid) right index new-val))
          (vector-set! raw pos
                       (merge (vector-ref raw left-child-pos)
                              (vector-ref raw right-child-pos)))))))


;; tests
(module+ test
  (require rackunit)

  ;; ============================================================
  ;; Test 1: range max/min
  ;; Node = (list max min)
  ;; ============================================================

  (define (max-min-leaf x)
    (list x x))

  (define (max-min-merge a b)
    (match-let ([(list a-max a-min) a]
                [(list b-max b-min) b])
      (list (max a-max b-max)
            (min a-min b-min))))

  (define st-max-min
    (make-segment-tree
      (list->vector '(4 2 5 1))
      max-min-leaf
      max-min-merge))

  (check-equal? (segment-tree-query st-max-min 0 3) '(5 1))
  (check-equal? (segment-tree-query st-max-min 1 2) '(5 2))
  (check-equal? (segment-tree-query st-max-min 3 3) '(1 1))

  (segment-tree-update! st-max-min 3 10)

  (check-equal? (segment-tree-query st-max-min 0 3) '(10 2))
  (check-equal? (segment-tree-query st-max-min 3 3) '(10 10))


  ;; ============================================================
  ;; Test 2: range sum
  ;; Node = Integer
  ;; ============================================================

  (define (sum-leaf x)
    x)

  (define (sum-merge a b)
    (+ a b))

  (define st-sum
    (make-segment-tree
      (list->vector '(1 2 3 4 5))
      sum-leaf
      sum-merge))

  (check-equal? (segment-tree-query st-sum 0 4) 15)
  (check-equal? (segment-tree-query st-sum 1 3) 9)
  (check-equal? (segment-tree-query st-sum 2 2) 3)

  (segment-tree-update! st-sum 2 10)

  (check-equal? (segment-tree-query st-sum 0 4) 22)
  (check-equal? (segment-tree-query st-sum 1 3) 16)
  (check-equal? (segment-tree-query st-sum 2 2) 10)


  ;; ============================================================
  ;; Test 3: range maximum
  ;; Node = Integer
  ;; ============================================================

  (define (max-leaf x)
    x)

  (define (max-merge a b)
    (max a b))

  (define st-max
    (make-segment-tree
      (list->vector '(-3 -8 -1 -4 -9))
      max-leaf
      max-merge))

  (check-equal? (segment-tree-query st-max 0 4) -1)
  (check-equal? (segment-tree-query st-max 0 1) -3)
  (check-equal? (segment-tree-query st-max 3 4) -4)

  (segment-tree-update! st-max 4 100)

  (check-equal? (segment-tree-query st-max 0 4) 100)
  (check-equal? (segment-tree-query st-max 3 4) 100)


  ;; ============================================================
  ;; Test 4: range gcd
  ;; Node = Integer
  ;; ============================================================

  (define (gcd-leaf x)
    x)

  (define (gcd-merge a b)
    (gcd a b))

  (define st-gcd
    (make-segment-tree
      (list->vector '(12 18 24 30 42))
      gcd-leaf
      gcd-merge))

  (check-equal? (segment-tree-query st-gcd 0 4) 6)
  (check-equal? (segment-tree-query st-gcd 1 3) 6)
  (check-equal? (segment-tree-query st-gcd 2 4) 6)

  (segment-tree-update! st-gcd 1 7)

  (check-equal? (segment-tree-query st-gcd 0 4) 1)
  (check-equal? (segment-tree-query st-gcd 1 1) 7)


  ;; ============================================================
  ;; Test 5: non-commutative merge, string concat
  ;; ============================================================

  (define (string-leaf x)
    x)

  (define (string-merge a b)
    (string-append a b))

  (define st-string
    (make-segment-tree
      (list->vector '("a" "b" "c" "d" "e"))
      string-leaf
      string-merge))

  (check-equal? (segment-tree-query st-string 0 4) "abcde")
  (check-equal? (segment-tree-query st-string 1 3) "bcd")
  (check-equal? (segment-tree-query st-string 2 4) "cde")

  (segment-tree-update! st-string 2 "X")

  (check-equal? (segment-tree-query st-string 0 4) "abXde")
  (check-equal? (segment-tree-query st-string 1 3) "bXd")


  ;; ============================================================
  ;; Test 6: invalid construction/query/update
  ;; ============================================================

  (check-exn
    exn:fail?
    (lambda ()
      (make-segment-tree
        (vector)
        sum-leaf
        sum-merge)))

  (check-exn
    exn:fail?
    (lambda ()
      (segment-tree-query st-sum -1 2)))

  (check-exn
    exn:fail?
    (lambda ()
      (segment-tree-query st-sum 3 1)))

  (check-exn
    exn:fail?
    (lambda ()
      (segment-tree-query st-sum 0 999)))

  (check-exn
    exn:fail?
    (lambda ()
      (segment-tree-update! st-sum -1 100)))

  (check-exn
    exn:fail?
    (lambda ()
      (segment-tree-update! st-sum 999 100))))
