#lang racket

(require (prefix-in rm: racket/match)
         "strings.rkt"
         "utils.rkt"
         "microk-fo.rkt"
         "mk-fo.rkt"
         "tools.rkt")

(define (stream-take/pathing path-fn n s)
  (if (eqv? 0 n) '()
      (let ((s (mature/pathing path-fn s)))
        (if (pair? s)
            `(,(car s) . ,(lambda () (stream-take/pathing path-fn (and n (- n 1)) (cdr s))))
            '()))))


(define-relation (appendo a b ab)
  (conde
   ((== a '()) (== b ab))
   ((fresh (a1 a2 res)
           (== a `(,a1 . ,a2))
           (== ab `(,a1 . ,res))
           (appendo a2 b res)))))



(comment

 (let* ((_ (reset-var/fresh!))
        (path-fn (lambda (path) (print path) path))
        (q (query (a b) (appendo a b '(1 2 3 4)))))
   (let* ((r1 (stream-take/pathing path-fn 5 q))
          (_ (print r1))
          (r2 (cdr r1)))
     (r2)))

 )
