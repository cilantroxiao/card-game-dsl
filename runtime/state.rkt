#lang racket
;; Game state: the players, the contents of every zone, whose turn it is, and
;; the game's variables.
;;
;; State is immutable. Every operation returns a new state and leaves the old
;; one untouched. Each zone holds an ordered list of cards; the front of the
;; list is the top of the zone.

(require "errors.rkt" "deck-type.rkt" "game.rkt")

(provide (struct-out game-state)
         new-game
         zone
         zone-refs
         check-zone-ref
         check-zone-use
         cards-in
         zone-cards
         zone-visible?
         all-cards
         visible-to?
         zone-ref->string
         get-var
         set-var)

;; zones:     immutable hash from zone-ref to list of cards (top first)
;; order:     player indices in seating order
;; current:   index of the player whose turn it is
;; direction: 1 (forward through `order`) or -1 (reversed)
;; skips:     how many players the next end-turn passes over
;; turn:      number of turns completed
;; vars:      immutable hash of game variables
;; choosers:  immutable hash from player index to that player's chooser; a
;;            player with no entry uses the default random chooser (choose.rkt)
(struct game-state (def players zones order current direction skips turn vars choosers)
  #:transparent)

;; (new-game def n-players [names] #:choosers [choosers]) -> game-state with
;; every card, in canonical order, in the game's initial zone and every other
;; zone empty. Player 0 goes first, play goes forward, and the variables have
;; their starting values.
;;   choosers: #f, or a list with one entry per player, each a chooser or #f
;;             (#f means the default random chooser)
(define (new-game def n-players [names #f] #:choosers [choosers #f])
  (unless (game-def? def) (raise-argument-error 'new-game "game-def?" def))
  (unless (exact-nonnegative-integer? n-players)
    (raise-argument-error 'new-game "exact-nonnegative-integer?" n-players))
  (define lo (game-def-min-players def))
  (define hi (game-def-max-players def))
  (unless (<= lo n-players hi)
    (raise-card-game-error exn:card-game:player-count 'new-game
                           "~a needs between ~a and ~a players, got ~a"
                           (game-def-name def) lo hi n-players))
  (when (and names (not (and (list? names) (= (length names) n-players) (andmap string? names))))
    (raise-argument-error 'new-game (format "(listof string?) of length ~a" n-players) names))
  (when (and choosers
             (not (and (list? choosers) (= (length choosers) n-players)
                       (andmap (λ (c) (or (not c) (procedure? c))) choosers))))
    (raise-argument-error 'new-game
                          (format "(listof (or/c procedure? #f)) of length ~a" n-players)
                          choosers))
  (define players
    (for/list ([i (in-range n-players)])
      (player i (if names (list-ref names i) (format "Player ~a" (add1 i))))))
  (define empty-zones
    (for/hash ([r (in-list (enumerate-zone-refs def players))])
      (values r '())))
  (game-state def
              players
              (hash-set empty-zones
                        (zone-ref (game-def-initial-zone def) #f)
                        (build-deck (game-def-deck-type def)))
              (range n-players)
              0
              1
              0
              0
              (for/hasheq ([v (in-list (game-def-vars def))])
                (values (car v) (cdr v)))
              (for/hasheqv ([c (in-list (or choosers '()))]
                            [i (in-naturals)]
                            #:when c)
                (values i c))))

;; Every concrete zone, in declaration order, per-player zones by player index.
(define (enumerate-zone-refs def players)
  (for*/list ([z (in-list (game-def-zones def))]
              [owner (in-list (if (eq? (zone-decl-scope z) 'shared)
                                  '(#f)
                                  (map player-index players)))])
    (zone-ref (zone-decl-name z) owner)))

(define (zone-refs st)
  (enumerate-zone-refs (game-state-def st) (game-state-players st)))

;; Raise a card-game error unless r names a zone that exists in st; return r.
(define (check-zone-ref who st r)
  (unless (zone-ref? r) (raise-argument-error who "zone-ref?" r))
  (unless (hash-has-key? (game-state-zones st) r)
    (define def (game-state-def st))
    (define decl (game-def-zone def (zone-ref-name r)))
    (define owner (zone-ref-owner r))
    (cond
      [(not decl)
       (raise-card-game-error exn:card-game:unknown-zone who
                              "~a has no zone named ~a" (game-def-name def) (zone-ref-name r))]
      [(and (eq? (zone-decl-scope decl) 'shared) owner)
       (raise-card-game-error exn:card-game:unknown-zone who
                              "zone ~a is shared, so it cannot belong to player ~e"
                              (zone-ref-name r) owner)]
      [(not owner)
       (raise-card-game-error exn:card-game:unknown-zone who
                              "every player has their own ~a zone; say whose" (zone-ref-name r))]
      [else
       (raise-card-game-error exn:card-game:unknown-player who
                              "there is no player ~e (players are numbered 0 to ~a)"
                              owner (sub1 (length (game-state-players st))))]))
  r)

;; Raise undeclared-zone if the game declares #:uses and r's zone isn't in it.
(define (check-zone-use who st r)
  (define u (game-def-uses (game-state-def st)))
  (when (and u (not (memq (zone-ref-name r) (uses-all-zones u))))
    (raise-card-game-error exn:card-game:undeclared-zone who
                           "~a uses zone ~a, which its #:uses doesn't declare (declared zones: ~a)"
                           (game-def-name (game-state-def st)) (zone-ref-name r)
                           (if (null? (uses-all-zones u)) "none" (string-join (map ~a (uses-all-zones u)) ", "))))
  r)

;; (zone st 'deck) or (zone st 'hand player-or-index) -> checked zone-ref
(define (zone st name [owner #f])
  (define r (check-zone-ref 'zone st (zone-ref name (if (player? owner) (player-index owner) owner))))
  (check-zone-use 'zone st r))

(define (cards-in st r)
  (check-zone-ref 'cards-in st r)
  (check-zone-use 'cards-in st r)
  (hash-ref (game-state-zones st) r))

;; For the runtime's own use (building a chooser's view): the cards in a zone
;; and whether a player may see it, without enforcing #:uses.
(define (zone-cards st r)
  (check-zone-ref 'zone-cards st r)
  (hash-ref (game-state-zones st) r))

(define (zone-visible? st r viewer)
  (check-zone-ref 'zone-visible? st r)
  (define v (if (player? viewer) (player-index viewer) viewer))
  (case (zone-decl-visibility (game-def-zone (game-state-def st) (zone-ref-name r)))
    [(public) #t]
    [(hidden) #f]
    [(owner) (and v (equal? v (zone-ref-owner r)))]))

;; Every card in the game, zone by zone.
(define (all-cards st)
  (define zones (game-state-zones st))
  (for*/list ([r (in-list (zone-refs st))]
              [c (in-list (hash-ref zones r))])
    c))

;; Can `viewer` (a player, a player index, or #f for nobody in particular)
;; see the cards in zone r?
(define (visible-to? st r viewer)
  (check-zone-ref 'visible-to? st r)
  (check-zone-use 'visible-to? st r)
  (zone-visible? st r viewer))

(define (zone-ref->string r)
  (if (zone-ref-owner r)
      (format "~a of player ~a" (zone-ref-name r) (zone-ref-owner r))
      (format "~a" (zone-ref-name r))))

;; ---------------------------------------------------------------------------
;; Game variables: only names the game declared can be read or set.

(define (get-var st name)
  (unless (game-state? st) (raise-argument-error 'get-var "game-state?" st))
  (hash-ref (game-state-vars st) name (λ () (undefined-var 'get-var st name))))

;; -> new state with the variable changed
(define (set-var st name value)
  (unless (game-state? st) (raise-argument-error 'set-var "game-state?" st))
  (unless (hash-has-key? (game-state-vars st) name)
    (undefined-var 'set-var st name))
  (struct-copy game-state st [vars (hash-set (game-state-vars st) name value)]))

(define (undefined-var who st name)
  (define def (game-state-def st))
  (define declared (map car (game-def-vars def)))
  (raise-card-game-error exn:card-game:undefined-name who
                         "~a has no game variable ~a (declared: ~a)"
                         (game-def-name def) name
                         (if (null? declared) "none" (string-join (map ~a declared) ", "))))
