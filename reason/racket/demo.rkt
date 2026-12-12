#lang racket
;; Demo / smoke test for the reason miniKanren engine.
;;
;;   racket reason/racket/demo.rkt              ; scripted walkthrough
;;   racket reason/racket/demo.rkt --interactive ; drive the search by hand
;;
;; Sections:
;;   1. appendo            - the classic relation, all list splits
;;   2. pathing stepper    - choose which branch of the search tree to explore
;;   3. tree explorer      - walk one choice at a time, with undo
;;   4. content-aware toy policy - a policy that actually sees the branches

(require "tools.rkt"
         "common.rkt"
         "microk-fo.rkt"
         "mk-syntax.rkt"
         "strings.rkt")

(define (show st) (walk* initial-var (state-sub st)))
(define (banner title) (printf "\n=== ~a ===\n" title))

(define-relation (appendo a b ab)
  (conde
   ((== a '()) (== b ab))
   ((fresh (a1 a2 res)
           (== a `(,a1 . ,a2))
           (== ab `(,a1 . ,res))
           (appendo a2 b res)))))

;; ---------------------------------------------------------------
;; 1. appendo: every way to split (1 2 3 4)
;; ---------------------------------------------------------------
(banner "1. appendo: all splits of (1 2 3 4)")
(for ([s (run* (a b) (appendo a b '(1 2 3 4)))])
  (printf "  a = ~a   b = ~a\n" (car s) (cadr s)))

;; ---------------------------------------------------------------
;; 2. Pathing stepper
;;
;; NOTE ON THE EXISTING API: `step/pathing` calls its path function
;; with a *constant* 0 or 1 (the label of the branch being stepped),
;; not with the stream or the choices. So a "policy" here can only
;; reorder branches -- it cannot inspect anything to decide. That
;; makes it a scheduling knob, not a guidance mechanism. Section 4
;; shows what a real content-aware hook looks like.
;; ---------------------------------------------------------------
(define (take/pathing path-fn n s)
  (if (eqv? n 0)
      '()
      (let ([s (mature/pathing path-fn s)])
        (if (pair? s)
            (cons (car s) (take/pathing path-fn (and n (sub1 n)) (cdr s)))
            '()))))

(define (show-order label path-fn)
  (banner label)
  (for ([s (take/pathing path-fn 5
                         (query (a b) (appendo a b '(1 2 3 4))))])
    (printf "  ~a\n" (show s))))

;; Toy policies expressible with the current hook: pure branch schedulers.
(define (policy/left _) 0)        ;; exhaust branch 0 before branch 1 (DFS)
(define (policy/right _) 1)       ;; exhaust branch 1 first
(define (policy/alternate p) p)   ;; identity -> original interleaving

(show-order "2a. policy/left: depth-first on branch 0" policy/left)
(show-order "2b. policy/right: depth-first on branch 1" policy/right)
(show-order "2c. policy/alternate: original interleaving" policy/alternate)

;; A stateful toy policy: alternate every other decision, then go left.
(define (make-policy/every-nth n)
  (define count 0)
  (lambda (_)
    (set! count (add1 count))
    (if (zero? (modulo count n)) 1 0)))
(show-order "2d. stateful policy: take branch 1 every 3rd decision"
            (make-policy/every-nth 3))

;; ---------------------------------------------------------------
;; 3. Tree explorer: walk one choice at a time, with undo
;; ---------------------------------------------------------------
(banner "3. tree explorer (scripted walk: choices 1, 2, 1)")
(define qvars '(a b))
(define (ctx-depth ctx)
  (cond [(eq? ctx 'X-TOP) 0]
        [(explore-context? ctx) (add1 (ctx-depth (explore-context-parent ctx)))]
        [else 0]))

(define (print-node loc)
  (define tree (explore-loc-tree loc))
  (printf "-- depth ~a --\n" (ctx-depth (explore-loc-context loc)))
  (pprint-choices (explore-node-choices tree) qvars))

(define q0 (query (a b) (appendo a b '(1 2 3 4))))
(let* ([loc0 (init-explore q0)]
       [loc1 (explore-choice loc0 step 0)]
       [loc2 (explore-choice loc1 step 1)]
       [loc3 (explore-choice loc2 step 0)]
       [loc4 (explore-undo loc3)])
  (print-node loc0)
  (print-node loc1)
  (print-node loc2)
  (print-node loc3)
  (banner "3b. undo one level")
  (print-node loc4))

(banner "3c. a finished branch (walk until a result appears)")
(let loop ([loc (init-explore (query (a b) (appendo a b '(1 2))))])
  (cond
   [(explore-tree-finished? loc)
    ;; NB: explore-tree-finished? returns a boolean, not an index.
    (define choices (explore-node-choices (explore-loc-tree loc)))
    (printf "result: ~a\n" (show (findf state? choices)))]
   [else (loop (explore-choice loc step 0))]))

;; ---------------------------------------------------------------
;; 4. Content-aware toy policy
;;
;; The built-in path-fn hook cannot see the branches, so here we
;; bypass it: inspect the two sub-streams ourselves, choose a branch,
;; and set `mplus-pathed`'s path field before stepping.
;;
;; Toy heuristic: prefer whichever branch is already mature (a result
;; is ready); otherwise prefer the branch with at least as many
;; bindings, breaking ties toward branch 1. This is the shape a neural
;; policy would take: (policy s1 s2) -> 0 or 1.
;; ---------------------------------------------------------------
(define (progress s)
  (match s
    ((pause st _) (length (state-sub st)))
    (_ 0)))

(define (policy/greedy s1 s2)
  (cond [(and (pair? s1) (not (pair? s2))) 0]
        [(and (pair? s2) (not (pair? s1))) 1]
        [(>= (progress s2) (progress s1)) 1]
        [else 0]))

(define (step/inspect policy s)
  (match s
    ((mplus-pathed _ s1 s2)
     (define p (policy s1 s2))
     (step/pathing (lambda (_) p) (mplus-pathed p s1 s2)))
    (_ (step/pathing (lambda (_) 0) s))))

(define (take/inspect policy n s)
  (let loop ([s s] [acc '()] [n n])
    (cond [(zero? n) (reverse acc)]
          [(not s) (reverse acc)]
          [(pair? s) (loop (cdr s) (cons (car s) acc) (sub1 n))]
          [else (loop (step/inspect policy s) acc n)])))

(banner "4. content-aware greedy policy")
(for ([s (take/inspect policy/greedy 5
                       (query (a b) (appendo a b '(1 2 3 4))))])
  (printf "  ~a\n" (show s)))

;; ---------------------------------------------------------------
;; 5. Program synthesis: infer a program from input/output examples
;; ---------------------------------------------------------------
(define (make-string s)
  `(s . ,(map (lambda (c) (string->symbol (string c)))
              (string->list s))))

(define (op-grammar op)
  (conde [(== op 'lower)] [(== op 'upper)] [(== op 'reverse)]))

(banner "5a. synthesis: Eric -> eric, TAYLOR -> taylor")
(define sols
  (run 4 (prog)
       (fresh (op)
              (op-grammar op)
              (== prog `(lambda (,op (var ())))))
       (eval-expo `(app ,prog (s E r i c)) '() (make-string "eric"))
       (eval-expo `(app ,prog (s T a y l o r)) '() (make-string "taylor"))))
(for ([p sols]) (printf "  program: ~a\n" (car p)))

(banner "5b. synthesis: Eric -> cire, TAYLOR -> rolyat (reverse + lower)")
(define sols2
  (run 4 (prog)
       (fresh (op1 op2)
              (op-grammar op1)
              (op-grammar op2)
              (== prog `(lambda (,op1 (,op2 (var ()))))))
       (eval-expo `(app ,prog (s E r i c)) '() (make-string "cire"))
       (eval-expo `(app ,prog (s T a y l o r)) '() (make-string "rolyat"))))
(for ([p sols2]) (printf "  program: ~a\n" (car p)))

;; ---------------------------------------------------------------
;; Interactive mode: drive the tree by hand (u = undo, number = choice)
;; ---------------------------------------------------------------
(module+ main
  (when (member "--interactive" (vector->list (current-command-line-arguments)))
    (drive/stdio step (query (a b) (appendo a b '(1 2 3 4)))))
  (printf "\nDone.\n"))
