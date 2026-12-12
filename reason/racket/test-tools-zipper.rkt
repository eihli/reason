#lang racket
(require rackunit
         "tools.rkt"
         "zipper.rkt")

;; Relations used by the examples/tests. Defined here so the test file is
;; self-contained (they are not exported from tools.rkt).
(define-relation (conso head tail result) (== `(,head . ,tail) result))
(define-relation (appendo ab c abc)
  (conde ((== '() ab) (== c abc))
         ((fresh (a b bc) (conso a b ab) (conso a bc abc) (appendo b c bc)))))

(module+ test
  (test-case "init-loc starts at the root"
    (define l (init-loc (query (a b) (appendo a b '(1 2 3 4)))))
    (check-true (loc? l))
    (check-equal? (tre-idx (loc-tre l)) -1)
    (check-equal? (loc-ctx l) top)
    (check-true (pair? (tre-chs (loc-tre l)))))

  (test-case "down creates a child at the requested index"
    (define l (init-loc (query (a b) (appendo a b '(1 2 3 4)))))
    (define c (down l step 0))
    (check-true (loc? c))
    (check-equal? (ctx-idx (loc-ctx c)) 0)
    (check-equal? (tre-idx (loc-tre c)) 0))

  (test-case "exp-chc expands a choice into a list of choices/results"
    (define l (init-loc (query (a b) (appendo a b '(1 2 3 4)))))
    (define chc (car (tre-chs (loc-tre l))))
    (define expanded (exp-chc chc step))
    (check-true (list? expanded))
    (check-true (pair? expanded))))
