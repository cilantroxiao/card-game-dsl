#lang racket
;; Zones, players and game definitions.
;;
;; A zone declaration has a name, a visibility (hidden / owner / public) and a
;; scope: `shared` zones exist once (deck, discard), `per-player` zones exist
;; once per player (hand, pairs). A zone-ref names one concrete zone in a
;; running game: (zone-ref 'deck #f) or (zone-ref 'hand 2), where 2 is a
;; player index.

(require "errors.rkt" "deck-type.rkt")

(provide visibilities
         scopes
         (struct-out zone-decl)
         make-zone
         (struct-out zone-ref)
         (struct-out player)
         (struct-out game-def)
         make-game-def
         (struct-out uses)
         make-uses
         game-def-zone
         move-allowed?)

(define visibilities '(hidden owner public))
(define scopes '(shared per-player))

(struct zone-decl (name visibility scope) #:transparent)
(struct zone-ref (name owner) #:transparent)
(struct player (index name) #:transparent)
(struct game-def (name deck-type min-players max-players zones allowed-moves initial-zone
                  turn-limit vars uses)
  #:transparent)

;; ---------------------------------------------------------------------------
;; What a game's code uses
;;
;; (make-uses #:zones      '(deck hand pairs)
;;            #:moves      '((deck . hand) (hand . pairs))
;;            #:attributes '((rank) (color red blue))
;;            #:deals      '((7 deck hand)))
;;
;;   zones:      names of zones the code touches
;;   moves:      (from . to) zone-name pairs the code moves cards along.
;;               Moving a zone to itself (shuffle, reordering) needs no entry.
;;   attributes: one list per attribute the code reads: its name, then any
;;               literal values the code compares against (may be none)
;;   deals:      (count from to-zone-name) for each deal the code does
;;
;; Everything is plain quoted data, so a define-game macro can collect it from
;; the program text and emit this call. A deal also counts as using its two
;; zones and its from -> to move, and a move as using its two zones.
;;
;; check-game (check.rkt) checks the declaration against the game before it
;; starts. While the game runs, the runtime raises an undeclared-... error if
;; the code goes outside it.
;;
;; all-zones and all-moves are derived: every zone and move the declaration
;; implies, used by the runtime to enforce it.
(struct uses (zones moves attributes deals all-zones all-moves) #:transparent)

(define (make-uses #:zones [zones '()] #:moves [moves '()] #:attributes [attributes '()]
                   #:deals [deals '()])
  (define (bad what v)
    (raise-definition-error 'make-uses "~a must be ~a, got ~e" what
                            (case what
                              [("#:zones") "a list of zone names"]
                              [("#:moves") "a list of (from . to) zone-name pairs"]
                              [("#:attributes") "a list of (attribute value ...) lists"]
                              [else "a list of (count from to) lists"])
                            v))
  (unless (and (list? zones) (andmap symbol? zones)) (bad "#:zones" zones))
  (unless (and (list? moves)
               (andmap (λ (m) (and (pair? m) (symbol? (car m)) (symbol? (cdr m)))) moves))
    (bad "#:moves" moves))
  (unless (and (list? attributes)
               (andmap (λ (a) (and (list? a) (pair? a) (symbol? (car a)))) attributes))
    (bad "#:attributes" attributes))
  (unless (and (list? deals)
               (andmap (λ (d) (and (list? d) (= (length d) 3)
                                   (exact-nonnegative-integer? (first d))
                                   (symbol? (second d)) (symbol? (third d))))
                       deals))
    (bad "#:deals" deals))
  (define deal-moves (for/list ([d (in-list deals)]) (cons (second d) (third d))))
  (define all-moves (remove-duplicates (append moves deal-moves)))
  (define all-zones
    (remove-duplicates (append zones (append* (for/list ([m (in-list all-moves)])
                                                (list (car m) (cdr m)))))))
  (uses zones moves attributes deals all-zones all-moves))

;; (make-zone 'hand 'owner 'per-player) -> zone-decl
(define (make-zone name visibility scope)
  (unless (symbol? name)
    (raise-definition-error 'make-zone "zone name must be a symbol, got ~e" name))
  (unless (memq visibility visibilities)
    (raise-definition-error 'make-zone "visibility of zone ~a must be one of ~a, got ~e"
                            name visibilities visibility))
  (unless (memq scope scopes)
    (raise-definition-error 'make-zone "scope of zone ~a must be one of ~a, got ~e"
                            name scopes scope))
  (when (and (eq? visibility 'owner) (eq? scope 'shared))
    (raise-definition-error 'make-zone
                            "zone ~a is shared, so it has no owner; use hidden or public visibility"
                            name))
  (zone-decl name visibility scope))

;; (make-game-def name deck-type min-players max-players zones allowed-moves
;;                #:initial-zone 'deck #:turn-limit 50 #:vars '())
;;   zones:         list of zone-decls (from make-zone)
;;   allowed-moves: list of (from-zone-name . to-zone-name) pairs. Moving a zone
;;                  to itself (reordering it) is always allowed and needs no rule.
;;   initial-zone:  the shared zone that holds every card when the game starts
;;   turn-limit:    the game loop stops after this many turns
;;   vars:          game variables and their starting values, as
;;                  (name . value) pairs, e.g. '((current_color . #f))
;;   uses:          #f, or what the game's code uses (make-uses, below).
;;                  Without it nothing is checked or enforced.
(define (make-game-def name dt min-players max-players zones allowed-moves
                       #:initial-zone [initial-zone 'deck]
                       #:turn-limit [turn-limit 50]
                       #:vars [vars '()]
                       #:uses [declared #f])
  (unless (symbol? name)
    (raise-definition-error 'make-game-def "game name must be a symbol, got ~e" name))
  (unless (deck-type? dt)
    (raise-definition-error 'make-game-def "game ~a: expected a deck-type, got ~e" name dt))
  (unless (exact-positive-integer? min-players)
    (raise-definition-error 'make-game-def "game ~a: min players must be a positive integer, got ~e"
                            name min-players))
  (unless (and (exact-integer? max-players) (>= max-players min-players))
    (raise-definition-error 'make-game-def
                            "game ~a: max players must be an integer >= min players (~a), got ~e"
                            name min-players max-players))
  (unless (and (list? zones) (pair? zones) (andmap zone-decl? zones))
    (raise-definition-error 'make-game-def
                            "game ~a: expected a non-empty list of zones made with make-zone, got ~e"
                            name zones))
  (define zone-names (map zone-decl-name zones))
  (define dup (check-duplicates zone-names eq?))
  (when dup
    (raise-definition-error 'make-game-def "game ~a declares zone ~a more than once" name dup))
  (define (check-known! what z)
    (unless (memq z zone-names)
      (raise-card-game-error exn:card-game:unknown-zone 'make-game-def
                             "game ~a: ~a names unknown zone ~a (zones are: ~a)"
                             name what z (string-join (map ~a zone-names) ", "))))
  (unless (and (list? allowed-moves)
               (andmap (λ (m) (and (pair? m) (symbol? (car m)) (symbol? (cdr m)))) allowed-moves))
    (raise-definition-error 'make-game-def
                            "game ~a: allowed moves must be a list of (from . to) zone-name pairs, got ~e"
                            name allowed-moves))
  (for ([m (in-list allowed-moves)])
    (define what (format "allowed move ~a -> ~a" (car m) (cdr m)))
    (check-known! what (car m))
    (check-known! what (cdr m)))
  (check-known! "the initial zone" initial-zone)
  (define init-decl (findf (λ (z) (eq? (zone-decl-name z) initial-zone)) zones))
  (unless (eq? (zone-decl-scope init-decl) 'shared)
    (raise-definition-error 'make-game-def "game ~a: the initial zone ~a must be shared, not per-player"
                            name initial-zone))
  (unless (exact-positive-integer? turn-limit)
    (raise-definition-error 'make-game-def "game ~a: turn limit must be a positive integer, got ~e"
                            name turn-limit))
  (unless (and (list? vars) (andmap (λ (v) (and (pair? v) (symbol? (car v)))) vars))
    (raise-definition-error 'make-game-def
                            "game ~a: variables must be a list of (name . starting-value) pairs, got ~e"
                            name vars))
  (define dup-var (check-duplicates (map car vars) eq?))
  (when dup-var
    (raise-definition-error 'make-game-def "game ~a declares variable ~a more than once" name dup-var))
  (unless (or (not declared) (uses? declared))
    (raise-definition-error 'make-game-def "game ~a: #:uses must come from make-uses, got ~e"
                            name declared))
  (game-def name dt min-players max-players zones (remove-duplicates allowed-moves) initial-zone
            turn-limit vars declared))

;; zone-decl with that name, or #f
(define (game-def-zone def name)
  (findf (λ (z) (eq? (zone-decl-name z) name)) (game-def-zones def)))

(define (move-allowed? def from-name to-name)
  (and (member (cons from-name to-name) (game-def-allowed-moves def)) #t))
