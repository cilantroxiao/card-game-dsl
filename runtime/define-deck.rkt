#lang racket
;; define-deck: a deck type known at compile time as well as at run time.
;;
;;   (define-deck standard52 (make-deck-type 'standard52 ...))
;;
;; `standard52` then works anywhere as an ordinary expression (it stands for
;; the deck-type value), and define-game can also look it up while compiling,
;; to check a game's attributes, values and deal sizes before it runs.
;;
;; The description is evaluated twice: once at run time and once at compile
;; time. It is evaluated with the runtime's deck functions (make-deck-type,
;; product, times, entry) and Racket in scope, not the surrounding module's own
;; definitions, so it has to be self-contained.

(require "deck-type.rkt"
         (for-syntax racket/base racket/list syntax/parse "deck-type.rkt"))

(provide define-deck
         (for-syntax static-deck? static-deck-value static-deck-runtime-id))

(begin-for-syntax
  ;; value:      the deck type, built at compile time
  ;; runtime-id: the identifier holding the deck type at run time
  ;; As a macro, the name expands to runtime-id.
  (struct static-deck (value runtime-id)
    #:property prop:procedure
    (λ (self stx)
      (cond
        [(identifier? stx) (static-deck-runtime-id self)]
        [else (datum->syntax stx (cons (static-deck-runtime-id self) (cdr (syntax-e stx))) stx)]))))

(define-syntax (define-deck stx)
  (syntax-parse stx
    [(_ name:id deck-expr:expr)
     #:with (runtime-id) (generate-temporaries #'(name))
     ;; the description, with this module's bindings (see above)
     #:with desc (datum->syntax #'here (syntax->datum #'deck-expr) #'deck-expr)
     #'(begin
         (define runtime-id desc)
         (define-syntax name (static-deck desc (quote-syntax runtime-id))))]))
