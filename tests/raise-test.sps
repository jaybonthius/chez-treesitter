(import (chezscheme) (tree-sitter) (check) (support))

;; A program may deliver a quit as a continuable raise from a timer, which
;; lands wherever the timer finds the code. A guard with no clause for it,
;; inside one that has one, re-raises by re-entering the raise's dynamic
;; extent, so a winder inside runs twice.
(define armed #f)

(timer-interrupt-handler
  (lambda ()
    (when armed
      (set! armed #f)
      (raise-continuable 'quit))))

(define (raised-during k thunk)
  (guard (c [(symbol? c) #t])
    (guard (c [(string? c) #f])
      (set! armed #t)
      (set-timer (+ 1 (mod (* k 7919) 997)))
      (thunk)
      (set! armed #f)
      #f)))

(test "a raise that lands inside a query compile and is re-raised by a guard frees the query once"
  (do ([k 0 (+ k 1)]) ((= k 2000))
    (raised-during k
      (lambda ()
        (do ([i 0 (+ i 1)]) ((= i 20))
          (make-query (json) "((string) @s (#match? @s \"^a+b\") (#match? @s \"c$\"))")))))
  (collect (collect-maximum-generation))
  (check (query? (make-query (json) "((string) @s (#match? @s \"^a\"))"))))

(define (resumed-during k thunk)
  (with-exception-handler
    (lambda (c) (if (symbol? c) 'carry-on (raise-continuable c)))
    (lambda ()
      (guard (c [(string? c) #f])
        (set! armed #t)
        (set-timer (+ 1 (mod (* k 7919) 997)))
        (thunk)
        (set! armed #f)
        #f))))

;; A handler that returns, as a warning's does, resumes the compile after
;; the guard has left and re-entered its extent.
(test "a raise inside a query compile that a handler returns from leaves the compile whole"
  (do ([k 0 (+ k 1)]) ((= k 3000))
    (resumed-during k
      (lambda ()
        (do ([i 0 (+ i 1)]) ((= i 20))
          (make-query (json) "((string) @s (#match? @s \"^a+b\") (#match? @s \"c$\"))"))))
    (when (= 0 (mod k 100)) (collect (collect-maximum-generation))))
  (collect (collect-maximum-generation))
  (check (query? (make-query (json) "((string) @s (#match? @s \"^a\"))"))))

(test-exit)
