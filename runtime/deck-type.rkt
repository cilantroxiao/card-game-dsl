#lang racket
;; Cards and deck types.
;;
;; A deck type has a name, an ordered list of attributes (each with its allowed
;; values), and a `contains` list of entries. Each entry says "this many cards
;; with exactly these attribute values". `product`, `times` and `entry` build
;; entries; make-deck-type checks every entry against the attributes.
;;
;; A card is an id plus an immutable hash of attribute values. Ids are unique
;; within one game, so two cards with identical attributes (two red 7s in Uno)
;; are still different cards.

(require "errors.rkt")

(provide (struct-out card)
         card-ref
         current-declared-attributes
         card->string
         (struct-out attribute-decl)
         (struct-out contains-entry)
         (struct-out deck-type)
         make-deck-type
         entry
         product
         times
         deck-type-size
         deck-type-attribute-names
         deck-type-attribute-values
         build-deck)

(struct card (id attrs) #:transparent)
(struct attribute-decl (name values) #:transparent)
(struct contains-entry (count assignment) #:transparent)
(struct deck-type (name attributes entries) #:transparent)

;; ---------------------------------------------------------------------------
;; Cards

;; #f, or (game-name . attribute names) while run-game runs a game that
;; declares #:uses; card-ref then only reads those attributes.
(define current-declared-attributes (make-parameter #f))

(define (card-ref c name)
  (unless (card? c) (raise-argument-error 'card-ref "card?" c))
  (define value
    (hash-ref (card-attrs c) name
              (λ ()
                (raise-card-game-error exn:card-game:unknown-attribute 'card-ref
                                       "~a has no attribute ~a" (card->string c) name))))
  (define declared (current-declared-attributes))
  (when (and declared (not (memq name (cdr declared))))
    (raise-card-game-error exn:card-game:undeclared-attribute 'card-ref
                           "~a reads attribute ~a, which its #:uses doesn't declare (declared attributes: ~a)"
                           (car declared) name
                           (if (null? (cdr declared)) "none" (string-join (map ~a (cdr declared)) ", "))))
  value)

;; "card 12 (rank=K suit=hearts)"
(define (card->string c)
  (define attrs (card-attrs c))
  (format "card ~a (~a)"
          (card-id c)
          (string-join (for/list ([k (in-list (sort (hash-keys attrs) symbol<?))])
                         (format "~a=~a" k (hash-ref attrs k)))
                       " ")))

;; ---------------------------------------------------------------------------
;; Building `contains`

;; (entry '((color . black) (value . wild)) [count]) -> contains-entry
(define (entry assignment [count 1])
  (unless (exact-positive-integer? count)
    (raise-definition-error 'entry "count must be a positive integer, got ~e" count))
  (unless (and (list? assignment)
               (andmap (λ (p) (and (pair? p) (symbol? (car p)))) assignment))
    (raise-definition-error 'entry "expected a list of (attribute . value) pairs, got ~e"
                            assignment))
  (define dup (check-duplicates (map car assignment) eq?))
  (when dup
    (raise-definition-error 'entry "attribute ~a is given more than once in ~e" dup assignment))
  (contains-entry count (make-immutable-hash assignment)))

;; (product '((suit hearts spades) (rank 2 3))) -> one entry per combination,
;; first attribute varying slowest.
(define (product domains)
  (check-domains 'product domains)
  (define (assignments ds)
    (if (null? ds)
        '(())
        (let ([rests (assignments (cdr ds))])
          (for*/list ([v (in-list (cdar ds))]
                      [rest (in-list rests)])
            (cons (cons (caar ds) v) rest)))))
  (map entry (assignments domains)))

;; (times n contains) -> the same entries with every count multiplied by n
(define (times n contains)
  (unless (exact-positive-integer? n)
    (raise-definition-error 'times "count must be a positive integer, got ~e" n))
  (for/list ([e (in-list (flatten-contains 'times contains))])
    (contains-entry (* n (contains-entry-count e)) (contains-entry-assignment e))))

;; contains may be an entry or an arbitrarily nested list of entries
(define (flatten-contains who x)
  (cond
    [(contains-entry? x) (list x)]
    [(list? x) (append-map (λ (y) (flatten-contains who y)) x)]
    [else (raise-definition-error who "expected a contains entry or a list of entries, got ~e" x)]))

;; domains: a list of (name value ...) lists, i.e. (name . values) pairs
(define (check-domains who domains)
  (unless (and (list? domains)
               (andmap (λ (d) (and (pair? d) (symbol? (car d)) (list? (cdr d)))) domains))
    (raise-definition-error who "expected a list of (attribute value ...) lists, got ~e" domains)))

;; ---------------------------------------------------------------------------
;; Deck types

;; (make-deck-type 'name '((attr value ...) ...) contains) -> deck-type
(define (make-deck-type name attributes contains)
  (unless (symbol? name)
    (raise-definition-error 'make-deck-type "deck-type name must be a symbol, got ~e" name))
  (check-domains 'make-deck-type attributes)
  (when (null? attributes)
    (raise-definition-error 'make-deck-type "deck-type ~a declares no attributes" name))
  (define decls
    (for/list ([a (in-list attributes)])
      (when (null? (cdr a))
        (raise-definition-error 'make-deck-type "attribute ~a of deck-type ~a has no values"
                                (car a) name))
      (define dup (check-duplicates (cdr a)))
      (when dup
        (raise-definition-error 'make-deck-type
                                "attribute ~a of deck-type ~a lists the value ~e more than once"
                                (car a) name dup))
      (attribute-decl (car a) (cdr a))))
  (define dup-name (check-duplicates (map attribute-decl-name decls) eq?))
  (when dup-name
    (raise-definition-error 'make-deck-type "deck-type ~a declares attribute ~a more than once"
                            name dup-name))
  (define entries
    (for/list ([e (in-list (flatten-contains 'make-deck-type contains))])
      (validate-entry name decls e)))
  (when (null? entries)
    (raise-definition-error 'make-deck-type "deck-type ~a contains no cards" name))
  (deck-type name decls entries))

(define (find-attribute decls name)
  (findf (λ (d) (eq? (attribute-decl-name d) name)) decls))

(define (validate-entry dt-name decls e)
  (define a (contains-entry-assignment e))
  (for ([(k v) (in-hash a)])
    (define d (find-attribute decls k))
    (unless d
      (raise-card-game-error exn:card-game:unknown-attribute 'make-deck-type
                             "deck-type ~a has no attribute ~a (its attributes are: ~a)"
                             dt-name k
                             (string-join (map (compose ~a attribute-decl-name) decls) ", ")))
    (unless (member v (attribute-decl-values d))
      (raise-card-game-error exn:card-game:unknown-attribute-value 'make-deck-type
                             "~e is not a value of attribute ~a in deck-type ~a"
                             v k dt-name)))
  (for ([d (in-list decls)])
    (unless (hash-has-key? a (attribute-decl-name d))
      (raise-definition-error 'make-deck-type
                              "a card in deck-type ~a is missing attribute ~a: ~e"
                              dt-name (attribute-decl-name d) a)))
  e)

(define (deck-type-size dt)
  (for/sum ([e (in-list (deck-type-entries dt))]) (contains-entry-count e)))

(define (deck-type-attribute-names dt)
  (map attribute-decl-name (deck-type-attributes dt)))

(define (deck-type-attribute-values dt name)
  (define d (find-attribute (deck-type-attributes dt) name))
  (unless d
    (raise-card-game-error exn:card-game:unknown-attribute 'deck-type-attribute-values
                           "deck-type ~a has no attribute ~a" (deck-type-name dt) name))
  (attribute-decl-values d))

;; All cards of the deck type in canonical order, with ids 0 .. size-1.
(define (build-deck dt)
  (define assignments
    (for*/list ([e (in-list (deck-type-entries dt))]
                [_ (in-range (contains-entry-count e))])
      (contains-entry-assignment e)))
  (for/list ([a (in-list assignments)]
             [i (in-naturals)])
    (card i a)))
