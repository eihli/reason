#lang racket
;; Demo / smoke test for the reason miniKanren engine.
;;
;;   racket reason/racket/demo.rkt
;;
;; Sections:
;;   1. appendo            - the classic relation, all list splits
;;   2. pathing stepper    - choose which branch of the search tree to explore
;;   3. program synthesis  - infer a program from input/output string examples

(require "tools.rkt"
         "common.rkt"
         "microk-fo.rkt"
         "mk-syntax.rkt"
         "strings.rkt")

(define (show st) (walk* initial-var (state-sub st)))

;; ---------------------------------------------------------------
;; 1. appendo: every way to split (1 2 3 4)
;; ---------------------------------------------------------------
(define-relation (appendo a b ab)
  (conde
   ((== a '()) (== b ab))
   ((fresh (a1 a2 res)
           (== a `(,a1 . ,a2))
           (== ab `(,a1 . ,res))
           (appendo a2 b res)))))

(define (banner title) (printf "\n=== ~a ===\n" title))

(banner "1. appendo: all splits of (1 2 3 4)")
(for ([s (run* (a b) (appendo a b '(1 2 3 4)))])
  (printf "  a = ~a   b = ~a\n" (car s) (cadr s)))

;; ---------------------------------------------------------------
;; 2. Pathing stepper: pick branch 0 or 1 at each choice point
;;
;; `step/pathing` takes a path function that receives the current
;; choices and returns 0 (first branch) or 1 (second branch). This
;; lets a policy drive the search instead of the default interleaving.
;; ---------------------------------------------------------------
(define (take/pathing path-fn n s)
  (if (eqv? n 0)
      '()
      (let ([s (mature/pathing path-fn s)])
        (if (pair? s)
            (cons (car s) (take/pathing path-fn (and n (sub1 n)) (cdr s)))
            '()))))

(banner "2a. pathing stepper, always take branch 0")
(for ([s (take/pathing (lambda (p) 0) 5
                       (query (a b) (appendo a b '(1 2 3 4))))])
  (printf "  ~a\n" (show s)))

(banner "2b. pathing stepper, always take branch 1 (reversed order)")
(for ([s (take/pathing (lambda (p) 1) 5
                       (query (a b) (appendo a b '(1 2 3 4))))])
  (printf "  ~a\n" (show s)))

;; ---------------------------------------------------------------
;; 3. Program synthesis: find a program that lowercases every input
;;
;; Programs are drawn from a tiny grammar (a single or nested
;; operation applied to the argument), and the engine solves for the
;; one that satisfies all input/output examples.
;; ---------------------------------------------------------------
(define (make-string s)
  `(s . ,(map (lambda (c) (string->symbol (string c)))
              (string->list s))))
(define (unmake t)
  (list->string (map (lambda (c) (string-ref (symbol->string c) 0))
                     (cdr t))))

(define (op-grammar op)
  (conde [(== op 'lower)] [(== op 'upper)] [(== op 'reverse)]))

(banner "3a. synthesis: Eric -> eric, TAYLOR -> taylor")
(define sols
  (run 4 (prog)
       (fresh (op)
              (op-grammar op)
              (== prog `(lambda (,op (var ())))))
       (eval-expo `(app ,prog (s E r i c)) '() (make-string "eric"))
       (eval-expo `(app ,prog (s T a y l o r)) '() (make-string "taylor"))))
(for ([p sols]) (printf "  program: ~a\n" (car p)))

(banner "3b. synthesis: Eric -> cire, TAYLOR -> rolyat (reverse + lower)")
(define sols2
  (run 4 (prog)
       (fresh (op1 op2)
              (op-grammar op1)
              (op-grammar op2)
              (== prog `(lambda (,op1 (,op2 (var ()))))))
       (eval-expo `(app ,prog (s E r i c)) '() (make-string "cire"))
       (eval-expo `(app ,prog (s T a y l o r)) '() (make-string "rolyat"))))
(for ([p sols2]) (printf "  program: ~a\n" (car p)))

(printf "\nDone.\n")
