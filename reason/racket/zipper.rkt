#lang racket
(require
  (only-in racket/match match)
  "strings.rkt"
  "utils.rkt"
  "microk-fo.rkt"
  "mk-fo.rkt"
  "tools.rkt")

(provide
 init-loc
 exp-chc
 exp-chc-tre
 down
 (struct-out ctx)
 (struct-out tre)
 (struct-out loc)
 top)

(define-relation (conso head tail result) (== `(,head . ,tail) result))

(define-relation (appendo ab c abc)
                 (conde ((== '() ab) (== c abc))
                        ((fresh (a b bc) (conso a b ab) (conso a bc abc) (appendo b c bc)))))

(struct ctx (idx sbs chs prt) #:prefab)
(struct tre (idx chs xhs) #:prefab)
(struct loc (tre ctx) #:prefab)
(define top 'TOP)

(define (init-loc query)
  (let ([chs (stream->choices query)])
    (loc (tre -1 chs '()) top)))

(comment
 (init-loc (query (a b) (appendo a b '(1 2 3 4))))

 )

(define (exp-chc chc step)
  (let* ([exp-chs (stream->choices (step chc))])
    (cond
      [(null? exp-chs) '()]
      ;; If we only have 1 choice, and if that choice is not a result (state?)
      ;; then automatically "choose" it. Continue until we have a "real" choice
      ;; or a result.
      [(and (= 1 (length exp-chs)) (not (state? (car exp-chs))))
       (exp-chc (car exp-chs) step)]
      [else exp-chs])))

(define (exp-chc-tre chs step idx)
  (tre idx (exp-chc (list-ref chs idx) step) '()))

;; Because we're building this tree as we explore, we can't simply
;; "traverse" down to a child. We must "birth" the child as we travel.
(define (down lok step idx)
  (match lok
    [(loc (tre i chs xhs) pnt)
     (let*-values ([(xdx) (index-where xhs (lambda (xn) (= idx (tre-idx xn))))]
                   [(xc hs) (if (not xdx)
                                (values '() xhs)
                                (split-at xhs xdx))]
                   [(xtr) (if xdx
                              (list-ref xhs xdx)
                              (exp-chc-tre chs step idx))]
                   [(xtx) (ctx idx (append xc hs) chs pnt)])
       (loc xtr xtx))]))

(module+ main
  (split-at '(1 2 3 4 5) 2))
