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

(test-exit)
