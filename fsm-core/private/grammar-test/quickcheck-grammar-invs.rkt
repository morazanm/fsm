#lang racket/base

(require "quickcheck-cfg.rkt"
         "../grammar-getters.rkt"
         "quickcheck-reg-grammar.rkt")

(provide quickcheck-grammar-invs)

(define (quickcheck-grammar-invs a-grammar #:num-tests [tests 300] . inv-pairs)
  (define g-type (grammar-type a-grammar))
  (cond [(eq? g-type 'rg) (quickcheck-invs-rg a-grammar inv-pairs tests)]
        [(eq? g-type 'cfg) (quickcheck-invs-cfg a-grammar inv-pairs tests)]
        [(eq? g-type 'csg) (error "Not implemented for unrestricted grammars yet")]
        [else (error "This shouldn't be possible")]))
