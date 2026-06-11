#lang racket

(provide
  dlist?
  empty-dlist
  dlist-singleton
  list->dlist
  dlist->list
  dlist-append
  dlist-cons
  dlist-snoc)

(struct dlist (run)
  #:transparent)


;; empty-dlist :: DList A
(define empty-dlist
  (dlist identity))


;; dlist-singleton :: A -> DList A
(define (dlist-singleton x)
  (dlist
    (lambda (tail)
      (cons x tail))))


;; list->dlist :: List A -> DList A
(define (list->dlist xs)
  (if (null? xs)
      empty-dlist
      (dlist (lambda (tail) (append xs tail)))))


;; dlist->list :: DList A -> List A
(define (dlist->list dxs)
  ((dlist-run dxs) '()))


;; dlist-append :: DList A -> DList A -> DList A
(define (dlist-append dl1 dl2)
  (dlist
    (compose
      (dlist-run dl1)
      (dlist-run dl2))))


;; dlist-cons :: A -> DList A -> DList A
(define (dlist-cons x dxs)
  (dlist-append (dlist-singleton x) dxs))


;; dlist-snoc :: DList A -> A -> DList A
(define (dlist-snoc dxs x)
  (dlist-append dxs (dlist-singleton x)))


;; tests
(module+ test
  (require rackunit)

  ;; ------------------------------------------------------------
  ;; basic constructors
  ;; ------------------------------------------------------------

  (check-true (dlist? empty-dlist))

  (check-equal?
    (dlist->list empty-dlist)
    '())

  (check-equal?
    (dlist->list (dlist-singleton 1))
    '(1))

  (check-equal?
    (dlist->list (list->dlist '()))
    '())

  (check-equal?
    (dlist->list (list->dlist '(1 2 3)))
    '(1 2 3))


  ;; ------------------------------------------------------------
  ;; append
  ;; ------------------------------------------------------------

  (check-equal?
    (dlist->list
      (dlist-append
        (list->dlist '(1 2))
        (list->dlist '(3 4))))
    '(1 2 3 4))

  (check-equal?
    (dlist->list
      (dlist-append
        empty-dlist
        (list->dlist '(1 2 3))))
    '(1 2 3))

  (check-equal?
    (dlist->list
      (dlist-append
        (list->dlist '(1 2 3))
        empty-dlist))
    '(1 2 3))

  (check-equal?
    (dlist->list
      (dlist-append
        empty-dlist
        empty-dlist))
    '())


  ;; ------------------------------------------------------------
  ;; cons
  ;; ------------------------------------------------------------

  (check-equal?
    (dlist->list
      (dlist-cons 1 empty-dlist))
    '(1))

  (check-equal?
    (dlist->list
      (dlist-cons 1 (list->dlist '(2 3))))
    '(1 2 3))

  (check-equal?
    (dlist->list
      (dlist-cons 'a (list->dlist '(b c d))))
    '(a b c d))


  ;; ------------------------------------------------------------
  ;; snoc
  ;; ------------------------------------------------------------

  (check-equal?
    (dlist->list
      (dlist-snoc empty-dlist 1))
    '(1))

  (check-equal?
    (dlist->list
      (dlist-snoc (list->dlist '(1 2)) 3))
    '(1 2 3))

  (check-equal?
    (dlist->list
      (dlist-snoc (list->dlist '(a b c)) 'd))
    '(a b c d))


  ;; ------------------------------------------------------------
  ;; mixed operations
  ;; ------------------------------------------------------------

  (check-equal?
    (dlist->list
      (dlist-snoc
        (dlist-cons 1
                    (list->dlist '(2 3)))
        4))
    '(1 2 3 4))

  (check-equal?
    (dlist->list
      (dlist-cons
        0
        (dlist-snoc
          (list->dlist '(1 2 3))
          4)))
    '(0 1 2 3 4))

  (check-equal?
    (dlist->list
      (dlist-append
        (dlist-cons 1 (list->dlist '(2)))
        (dlist-snoc (list->dlist '(3)) 4)))
    '(1 2 3 4))


  ;; ------------------------------------------------------------
  ;; monoid laws, checked by observation through dlist->list
  ;; ------------------------------------------------------------

  (define a (list->dlist '(1 2)))
  (define b (list->dlist '(3 4)))
  (define c (list->dlist '(5 6)))

  ;; left identity
  (check-equal?
    (dlist->list (dlist-append empty-dlist a))
    (dlist->list a))

  ;; right identity
  (check-equal?
    (dlist->list (dlist-append a empty-dlist))
    (dlist->list a))

  ;; associativity
  (check-equal?
    (dlist->list
      (dlist-append
        (dlist-append a b)
        c))
    (dlist->list
      (dlist-append
        a
        (dlist-append b c)))))
