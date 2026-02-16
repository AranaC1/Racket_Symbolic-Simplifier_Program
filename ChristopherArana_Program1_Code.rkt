#lang racket



;; Numeric computation helper
(define (compute op args)
  (cond
    [(eq? op '+) (foldl + 0 args)]
    [(eq? op '*) (foldl * 1 args)]
    [(eq? op '-)
     (cond
       [(= (length args) 1) (- (first args))]
       [else (foldl - (first args) (rest args))])]
    [(eq? op '/)
     (foldl / (first args) (rest args))]
    [else #f]))


;; Main recursive function
(define (fold-constants expr)
  (cond
    ;; Numbers stay unchanged
    [(number? expr) expr]

    ;; Symbols stay unchanged
    [(symbol? expr) expr]

    ;; Lists (expressions)
    [(list? expr)
     (let* ([op (car expr)]
            [args (map fold-constants (cdr expr))]) ; bottom-up / op = symbol / args is rest of the list
        
       (cond
         
         ;; Constant Folding - all arguments are numbers (ex. (+ 10 10))
         [(and (member op '(+ - * /))
               (andmap number? args))
          (compute op args)]

         
         ;; Addition Identity
         [(and (eq? op '+) (= (length args) 2))
          (cond
            [(equal? (first args) 0) (second args)]
            [(equal? (second args) 0) (first args)]
            [else (cons op args)])]

         
         ;; Multiplication Identity + Zero
         [(and (eq? op '*) (= (length args) 2))
          (cond
            ;; Zero Property
            [(or (equal? (first args) 0)
                 (equal? (second args) 0))
             0]

            ;; Identity
            [(equal? (first args) 1) (second args)]
            [(equal? (second args) 1) (first args)]

            [else (cons op args)])]

         
         ;; Double Negation
         [(and (eq? op '-)
               (= (length args) 1)
               (list? (first args))
               (eq? (car (first args)) '-)
               (= (length (first args)) 2))
          (second (first args))]

         ;; else rebuild expression if nothing applies
         [else (cons op args)]))]

    [else expr]))


;; Fixed-Point Optimizer
(define (simplify expr)
  (let loop ([current expr])
    (let ([next (fold-constants current)])
      (if (equal? next current)
          current
          (loop next)))))
