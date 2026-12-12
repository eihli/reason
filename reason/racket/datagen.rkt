#lang racket

(require (prefix-in rm: racket/match)
         "strings.rkt"
         "utils.rkt"
         "microk-fo.rkt"
         "mk-fo.rkt"
         "tools.rkt")


;; --------------------------------------------------
;; Zipper Structure
;; --------------------------------------------------
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Define explore state to maintain the data held at every step
;; when exploring
;; https://wiki.haskell.org/Zipper
(struct zip-ctx (index siblings parent) #:prefab)
(struct top-ctx () #:prefab)

(define (zip-ctx?-safe ctx)
  (or (zip-ctx? ctx)
      (top-ctx? ctx)))

(define (zip-ctx-index-safe ctx)
  (if (zip-ctx? ctx)
      (zip-ctx-index ctx)
      0))

(define (zip-ctx-siblings-safe ctx)
  (if (zip-ctx? ctx)
      (zip-ctx-siblings ctx)
      #f))

(define (zip-ctx-parent-safe ctx)
  (if (zip-ctx? ctx)
      (zip-ctx-parent ctx)
      #f))

(define (zip-loc-tree-safe loc)
  (if (zip-loc? loc)
      (zip-loc-tree loc)
      #f))

(define (zip-loc-context-safe loc)
  (if (zip-loc? loc)
      (zip-loc-context loc)
      #f))

(define (zip-tre-s-safe tre)
  (if (zip-tre? tre)
      (zip-tre-s tre)
      #f))

(struct zip-tre (s) #:prefab)
(struct zip-loc (tree context) #:prefab)
(define (zip-top? z)
  (top-ctx? (zip-loc-context z)))

(define (zip-up z)
  (if (zip-top? z)
      #f
      (let* ((ctx (zip-loc-context z))
             (i (zip-ctx-index-safe ctx))
             (tre (zip-loc-tree-safe z)))
        (zip-loc
         (zip-tre
          (if (= 0 i)
              (mplus (zip-tre-s-safe tre)
                     (car (zip-ctx-siblings-safe ctx)))
              (mplus (car (zip-ctx-siblings-safe ctx))
                     (zip-tre-s-safe tre))))
         (zip-ctx-parent-safe ctx)))))

(comment
 (zip-up (caar (run/zip 10 (a b) (appendo a b '(1 2 3 4)))))

 )

(define (flip i) (if (= i 0) 1 0))

(define (mature?/stream s)
  (or (not s) (pair? s)))
(define (mature? s)
  (or (not s) (pair? s)))

(define (mature z)
  (if (mature? (zip-tre-s-safe (zip-loc-tree-safe z))) z (mature (step/zip z))))

;; Advance a zipper along a user-supplied path. If the path is exhausted,
;; fall back to the default alternating `step/zip` behavior.
(define (mature/path z p)
  (cond
    [(mature? (zip-tre-s-safe (zip-loc-tree-safe z))) z]
    [(null? p) (mature z)]
    [else (mature (step/zip/path z p))]))

;; --------------------------------------------------
;; Zipper Utilities (for later)
;; --------------------------------------------------
(define (step/zip z)
  (let ((s (zip-tre-s-safe (zip-loc-tree-safe z))))
    (match s
      ((mplus s1 s2)
       (let* ((ctx (zip-loc-context z))
              (cur-idx (zip-ctx-index-safe ctx)))
         (let* ((s1 (if (= 0 cur-idx)
                        (if (mature? s1) s1 (zip-tre-s-safe
                                             (zip-loc-tree-safe
                                              (step/zip (zip-loc
                                                         (zip-tre s1)
                                                         ctx)))))
                        s1))
                (s2 (if (= 1 cur-idx)
                        (if (mature? s2) s2 (zip-tre-s-safe
                                             (zip-loc-tree-safe
                                              (step/zip (zip-loc
                                                         (zip-tre s2)
                                                         ctx)))))
                        s2)))
           (cond
             ((not s1) (zip-loc (zip-tre s2) (zip-ctx cur-idx `(,s1) ctx)))
             ((not s2) (zip-loc (zip-tre s1) (zip-ctx cur-idx `(,s2) ctx)))
             ((pair? s1) (zip-loc (zip-tre (cons (car s1) (mplus (cdr s1) s2)))
                                  (zip-ctx cur-idx `(,s2) ctx)))
             ((pair? s2) (zip-loc (zip-tre (cons (car s2) (mplus s1 (cdr s2))))
                                  (zip-ctx cur-idx `(,s1) ctx)))
             (else (zip-loc (zip-tre (mplus s1 s2))
                            (zip-ctx (flip cur-idx) `(,(if (= 0 (flip cur-idx)) s2 s1)) ctx)))))))
      ((bind s g)
       (let ((s (if (mature? s)
                    s
                    (zip-tre-s-safe
                     (zip-loc-tree-safe
                      (mature
                       (zip-loc (zip-tre s) (zip-loc-context z))))))))
         (cond ((not s) #f)
               ((pair? s)
                (step/zip (zip-loc (zip-tre (mplus (pause (car s) g)
                                                   (bind (cdr s) g)))
                                   (zip-loc-context z))))
               (else (zip-loc (zip-tre (bind s g))
                              (zip-loc-context z))))))
      ((pause st g)
       (zip-loc (zip-tre (start st g)) (zip-loc-context z)))
      (_ z))))

;; --------------------------------------------------
;; Zipper-Aware Stream Take
;; --------------------------------------------------
(define (stream-take/zip n z)
  (if (zero? n)
      '()
      (let* ((z (mature z))
             (ctx (zip-loc-context-safe z)))
        (if (pair? (zip-tre-s-safe (zip-loc-tree-safe z)))
            (cons z
                  (stream-take/zip (and n (- n 1))
                                   (zip-loc
                                    (zip-tre (cdr (zip-tre-s-safe (zip-loc-tree-safe z))))
                                    (zip-ctx (flip (zip-ctx-index-safe ctx))
                                             (zip-ctx-siblings-safe ctx)
                                             (zip-ctx-parent-safe ctx)))))
            '()))))


;; --------------------------------------------------
;; API: run/zip
;; --------------------------------------------------

(define-syntax run/zip
  (syntax-rules ()
    ((_ n body ...)
     (stream-take/zip n (zip-loc (zip-tre (query body ...)) (top-ctx))))))

;; --------------------------------------------------
;; API: run/zip/path
;; --------------------------------------------------
(define-syntax run/zip/path
  (syntax-rules ()
    ((_ path body ...)
     (let ((z (zip-loc (zip-tre (query body ...)) (top-ctx))))
       (step/zip/path z path)))))

(define-relation (appendo a b ab)
  (conde
   ((== a '()) (== b ab))
   ((fresh (a1 a2 res)
           (== a `(,a1 . ,a2))
           (== ab `(,a1 . ,res))
           (appendo a2 b res)))))

;; Traverse up a zipper and collect the path of choices (0 for s1, 1 for s2)
;; Returns a list of indices representing the path from root to current location
(define (zipper->path z)
  (let loop ([ctx (zip-loc-context z)]
             [path '()])
    (cond
      [(top-ctx? ctx) path]  ; We've reached the top, reverse for root-to-leaf order
      [else
       (let ([idx (zip-ctx-index-safe ctx)]
             [parent (zip-ctx-parent-safe ctx)])
         (loop parent (cons idx path)))])))  ; Accumulate indices as we go up

(comment

 ;;;; We can build an initial stream with `query`.
 (query (a b) (appendo a b '(1 2 3 4)))
    ;; '#s(pause
    ;;     #s(state () () () ())
    ;;     #s(conj
    ;;        #s(== (#s(var a 37) #s(var b 38)) #s(var #f 0))
    ;;        #s(relate
    ;;           #<procedure:...acket/mk-syntax.rkt:22:15>
    ;;           (#<procedure:appendo> appendo #s(var a 37) #s(var b 38) (1 2 3 4)))))

 ;;;; We can make progress into that stream with `step`.
 (step (query (a b) (appendo a b '(1 2 3 4))))
    ;; '#s(mplus
    ;;     #s(bind
    ;;        #f
    ;;        #s(relate
    ;;           #<procedure:...acket/mk-syntax.rkt:22:15>
    ;;           (#<procedure:appendo> appendo #s(var a 41) #s(var b 42) (1 2 3 4))))
    ;;     #s(pause
    ;;        #s(state ((#s(var #f 0) #s(var a 41) #s(var b 42))) () () ())
    ;;        #s(disj
    ;;           #s(conj #s(== #s(var a 41) ()) #s(== #s(var b 42) (1 2 3 4)))
    ;;           #s(conj
    ;;              #s(conj
    ;;                 #s(== #s(var a 41) (#s(var a1 43) . #s(var a2 44)))
    ;;                 #s(== (1 2 3 4) (#s(var a1 43) . #s(var res 45))))
    ;;              #s(relate
    ;;                 #<procedure:...acket/mk-syntax.rkt:22:15>
    ;;                 (#<procedure:appendo> appendo #s(var a2 44) #s(var b 42) #s(var res 45)))))))

 ;;;; At an `mplus`, we have a choice to make. Do we explore the first stream in the mplus,
 ;;;; or the second stream?
 (mplus-mplus-s1 (step (query (a b) (appendo a b '(1 2 3 4)))))
    ;; '#s(bind
    ;;     #f
    ;;     #s(relate
    ;;        #<procedure:...acket/mk-syntax.rkt:22:15>
    ;;        (#<procedure:appendo> appendo #s(var a 46) #s(var b 47) (1 2 3 4))))
 (mplus-mplus-s2 (step (query (a b) (appendo a b '(1 2 3 4)))))
    ;; '#s(pause
    ;;     #s(state ((#s(var #f 0) #s(var a 51) #s(var b 52))) () () ())
    ;;     #s(disj
    ;;        #s(conj #s(== #s(var a 51) ()) #s(== #s(var b 52) (1 2 3 4)))
    ;;        #s(conj
    ;;           #s(conj #s(== #s(var a 51) (#s(var a1 53) . #s(var a2 54))) #s(== (1 2 3 4) (#s(var a1 53) . #s(var res 55))))
    ;;           #s(relate
    ;;              #<procedure:...acket/mk-syntax.rkt:22:15>
    ;;              (#<procedure:appendo> appendo #s(var a2 54) #s(var b 52) #s(var res 55))))))

 ;;;; This choice is what we want to refer to as 0 or 1 in our "path".
 ;;;; Or... better yet... we can prune the stream and put it in DNF form.
 ;;;; This gets rid of the trivial streams.
 (prune/stream (step (query (a b) (appendo a b '(1 2 3 4)))))
    ;; '#s(pause
    ;;     #s(state ((#s(var #f 0) #s(var a 56) #s(var b 57))) () () ())
    ;;     #s(disj
    ;;        #s(conj #s(== #s(var a 56) ()) #s(== #s(var b 57) (1 2 3 4)))
    ;;        #s(conj
    ;;           #s(conj #s(== #s(var a 56) (#s(var a1 58) . #s(var a2 59))) #s(== (1 2 3 4) (#s(var a1 58) . #s(var res 60))))
    ;;           #s(relate
    ;;              #<procedure:...acket/mk-syntax.rkt:22:15>
    ;;              (#<procedure:appendo> appendo #s(var a2 59) #s(var b 57) (2 3 4))))))

 ;;;; Even better still, we can modify the stream to be in disjunctive normal form and then prune it.
    (prune/stream (dnf/stream (step (query (a b) (appendo a b '(1 2 3 4))))))
    ;; '#s(mplus
    ;;     #s(pause
    ;;        #s(state ((#s(var b 77) 1 2 3 4) (#s(var a 76)) (#s(var #f 0) #s(var a 76) #s(var b 77))) () () ())
    ;;        #s(conj #s(== #s(var a 76) ()) #s(== #s(var b 77) (1 2 3 4))))
    ;;     #s(pause
    ;;        #s(state
    ;;           ((#s(var res 80) 2 3 4)
    ;;            (#s(var a1 78) . 1)
    ;;            (#s(var a 76) #s(var a1 78) . #s(var a2 79))
    ;;            (#s(var #f 0) #s(var a 76) #s(var b 77)))
    ;;           ()
    ;;           ()
    ;;           ())
    ;;        #s(conj
    ;;           #s(conj #s(== #s(var a 76) (#s(var a1 78) . #s(var a2 79))) #s(== (1 2 3 4) (#s(var a1 78) . #s(var res 80))))
    ;;           #s(relate
    ;;              #<procedure:...acket/mk-syntax.rkt:22:15>
    ;;              (#<procedure:appendo> appendo #s(var a2 79) #s(var b 77) (2 3 4))))))
 (run/zip 1 (a b) (appendo a b '(1 2 3 4)))

 (map
  (lambda (z)
    (walk* initial-var (state-sub (car (zip-tre-s (zip-loc-tree z))))))
  (run/zip 100 (a b) (appendo a b '(1 2 3 4))))
 ;; => '((() (1 2 3 4)) ((1) (2 3 4)) ((1 2) (3 4)) ((1 2 3) (4)) ((1 2 3 4) ()))

 (zipper->path (car (run/zip 10 (a b) (appendo a b '(1 2 3 4)))))

 ;; => '(0 1)
 (zipper->path (cadr (run/zip 10 (a b) (appendo a b '(1 2 3 4)))))

 ;; => '(0 1 0 1 0 1)

 ;; => '(0 1 0 1 0 0 1 0 1 0 0 1 0 1 0 0 1 0 1 0 1 0)
 (car (run/zip 10 (a b) (appendo a b '(1 2 3 4))))

 )

(define (step/zip/path z p)
  (if (null? p)
      z
      (let ((s (zip-tre-s-safe (zip-loc-tree-safe z))))
        (match s
          ((mplus s1 s2)
           (let* ((ctx (zip-loc-context z))
                  (cur-idx (car p)))
         (let* ((s1 (if (= 0 cur-idx)
                        (if (mature? s1) s1 (zip-tre-s-safe
                                             (zip-loc-tree-safe
                                              (step/zip/path (zip-loc
                                                              (zip-tre s1)
                                                              ctx)
                                                             (cdr p)))))
                        s1))
                (s2 (if (= 1 cur-idx)
                        (if (mature? s2) s2 (zip-tre-s-safe
                                             (zip-loc-tree-safe
                                              (step/zip/path (zip-loc
                                                              (zip-tre s2)
                                                              ctx)
                                                             (cdr p)))))
                        s2)))
           (cond
             ((not s1) (zip-loc (zip-tre s2) (zip-ctx cur-idx `(,s1) ctx)))
             ((not s2) (zip-loc (zip-tre s1) (zip-ctx cur-idx `(,s2) ctx)))
             ((pair? s1) (zip-loc (zip-tre (cons (car s1) (mplus (cdr s1) s2)))
                                  (zip-ctx cur-idx `(,s2) ctx)))
             ((pair? s2) (zip-loc (zip-tre (cons (car s2) (mplus s1 (cdr s2))))
                                  (zip-ctx cur-idx `(,s1) ctx)))
             (else (zip-loc (zip-tre (mplus s1 s2))
                            (zip-ctx (flip cur-idx) `(,(if (= 0 (flip cur-idx)) s2 s1)) ctx)))))))
          ((bind s g)
           (let ((s (if (mature? s)
                        s
                        (zip-tre-s-safe
                         (zip-loc-tree-safe
                          (mature
                           (zip-loc (zip-tre s) (zip-loc-context z))))))))
             (cond ((not s) #f)
                   ((pair? s)
                    (step/zip/path (zip-loc (zip-tre (mplus (pause (car s) g)
                                                            (bind (cdr s) g)))
                                            (zip-loc-context z))
                                   p))
                   (else (zip-loc (zip-tre (bind s g))
                                  (zip-loc-context z))))))
          ((pause st g)
           (zip-loc (zip-tre (start st g)) (zip-loc-context z)))
          (_ z)))))

(define (stream-take/zip/path n z p)
  (if (zero? n)
      '()
      (let* ((z (mature/path z p))
             (ctx (zip-loc-context-safe z)))
        (if (pair? (zip-tre-s-safe (zip-loc-tree-safe z)))
            (cons z
                  (stream-take/zip/path
                   (and n (- n 1))
                   (zip-loc
                    (zip-tre (cdr (zip-tre-s-safe (zip-loc-tree-safe z))))
                    (zip-ctx (flip (zip-ctx-index-safe ctx))
                             (zip-ctx-siblings-safe ctx)
                             (zip-ctx-parent-safe ctx)))
                   (if (pair? p) (cdr p) '())))
            '()))))

(module+ main
  (define z (zip-loc (zip-tre (query (a b) (appendo a b '(1 2 3 4)))) (top-ctx)))
  (define rs (stream-take/zip/path 5 z '(1 0 1 1 1)))
  (for ([zz rs])
    (displayln (walk* initial-var (state-sub (car (zip-tre-s (zip-loc-tree zz))))))))
