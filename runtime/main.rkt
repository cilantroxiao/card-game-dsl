#lang racket
;; Public API of the card-game runtime.
;;
;; Plain structs and functions only, so the Rhombus surface syntax can expand
;; into calls to these. Constructors that would skip validation (card,
;; deck-type, game-def, game-state) are deliberately not exported; use
;; build-deck, make-deck-type, make-game-def and new-game instead.

(require "errors.rkt"
         "deck-type.rkt"
         "decks.rkt"
         "game.rkt"
         "state.rkt"
         "move.rkt")

(provide
 ;; errors
 (except-out (all-from-out "errors.rkt") raise-card-game-error raise-definition-error)

 ;; cards and deck types
 card? card-id card-attrs card-ref card->string
 deck-type? deck-type-name deck-type-size
 deck-type-attribute-names deck-type-attribute-values
 make-deck-type entry product times build-deck
 standard52 uno

 ;; zones, players, game definitions
 make-zone zone-decl? zone-decl-name zone-decl-visibility zone-decl-scope
 (struct-out zone-ref)
 player? player-index player-name
 make-game-def game-def? game-def-name game-def-deck-type
 game-def-min-players game-def-max-players game-def-zones
 game-def-allowed-moves game-def-initial-zone move-allowed?

 ;; game state
 new-game game-state? game-state-def game-state-players
 zone zone-refs cards-in all-cards visible-to? zone-ref->string
 move)
