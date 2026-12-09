#lang racket
;; What one player is allowed to see.
;;
;; Choosers never get the game state, only a view built for the choosing
;; player. A zone that player can see (visible-to?) shows its cards; any other
;; zone (hidden zones, other players' hands) shows only how many cards it holds.
;; Players, whose turn it is, the turn number and the game variables are
;; public.
;;
;; A card among a choice's options that the player can't see is shown to the
;; chooser as a hidden-card placeholder ("face-down card 2 of 5"); choose maps
;; the placeholder back to the real card.

(require "deck-type.rkt" "game.rkt" "state.rkt" "turns.rkt")

(provide (struct-out view)
         (struct-out hidden-zone)
         (struct-out hidden-card)
         make-view
         view-cards
         mask-options
         card-label
         option->string)

;; (Built with zone-cards and zone-visible?, which look at every zone for the
;; chooser without counting as the game's own use of a zone.)
;;
;; player:  the player this view is for
;; players: all players, in index order
;; current: whose turn it is
;; turn:    number of turns completed
;; zones:   list of (zone-ref . contents), in zone order, where contents is a
;;          list of cards (top first) or a hidden-zone
;; vars:    the game variables, as an immutable hash
(struct view (player players current turn zones vars) #:transparent)

;; A zone the player can't see into: just its size.
(struct hidden-zone (count) #:transparent)

;; A card option the player can't see: its position among the face-down
;; options of this choice (1-based) and how many face-down options there are.
(struct hidden-card (position total) #:transparent)

(define (make-view st who)
  (define p (if (player? who) who (list-ref (game-state-players st) who)))
  (view p
        (game-state-players st)
        (current-player st)
        (turn-number st)
        (for/list ([r (in-list (zone-refs st))])
          (define cs (zone-cards st r))
          (cons r (if (zone-visible? st r p) cs (hidden-zone (length cs)))))
        (game-state-vars st)))

;; contents of one zone in a view: a list of cards or a hidden-zone
(define (view-cards v r)
  (define entry (assoc r (view-zones v)))
  (unless entry (raise-argument-error 'view-cards "a zone-ref in this view" r))
  (cdr entry))

;; Replace every card option the player can't see with a hidden-card.
(define (mask-options st p options)
  (define where-is
    (for*/hasheqv ([r (in-list (zone-refs st))]
                   [c (in-list (zone-cards st r))])
      (values (card-id c) r)))
  (define (hidden? o)
    (and (card? o)
         (let ([r (hash-ref where-is (card-id o) #f)])
           (and r (not (zone-visible? st r p))))))
  (define total (for/sum ([o (in-list options)]) (if (hidden? o) 1 0)))
  (let loop ([os options] [k 0])
    (cond
      [(null? os) '()]
      [(hidden? (car os)) (cons (hidden-card (add1 k) total) (loop (cdr os) (add1 k)))]
      [else (cons (car os) (loop (cdr os) k))])))

;; "K hearts", "red 7": the card's attribute values, attributes in name order
(define (card-label c)
  (define a (card-attrs c))
  (string-join (for/list ([k (in-list (sort (hash-keys a) symbol<?))])
                 (format "~a" (hash-ref a k)))
               " "))

;; How an option is shown to people: players by name, cards by label,
;; face-down cards by position, anything else as itself.
(define (option->string o)
  (cond
    [(player? o) (player-name o)]
    [(card? o) (card-label o)]
    [(hidden-card? o) (format "face-down card ~a of ~a" (hidden-card-position o) (hidden-card-total o))]
    [else (format "~a" o)]))
