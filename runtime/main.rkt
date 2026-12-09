#lang racket
;; Public API of the card-game runtime.
;;
;; Plain structs and functions only, so the Rhombus surface syntax can expand
;; into calls to these. Constructors that would skip validation (card,
;; deck-type, game-def, game-state) are deliberately not exported; use
;; build-deck, make-deck-type, make-game-def and new-game instead.
;;
;; Note: shuffle, count and group-by replace Racket's functions of the same
;; name in any module that requires this one.

(require "errors.rkt"
         "deck-type.rkt"
         "decks.rkt"
         "game.rkt"
         "state.rkt"
         "move.rkt"
         "turns.rkt"
         "builtins.rkt"
         "loop.rkt"
         "view.rkt"
         "choose.rkt"
         "check.rkt"
         "define-deck.rkt"
         "define-game.rkt")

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
 game-def-allowed-moves game-def-initial-zone game-def-turn-limit game-def-vars
 game-def-uses move-allowed?

 ;; what a game's code uses, and the static check
 make-uses uses? uses-zones uses-moves uses-attributes uses-deals
 check-game (struct-out static-problem)

 ;; game state
 new-game game-state? game-state-def game-state-players
 zone zone-refs cards-in all-cards visible-to? zone-ref->string
 get-var set-var
 move

 ;; turns
 current-player others next-player skip-next reverse-order end-turn
 turn-order play-direction turn-number turn-limit-reached?

 ;; built-ins
 shuffle deal draw count top-of where group-by values-of

 ;; choose, choosers, and what a chooser sees
 choose set-chooser random-chooser scripted-chooser human-chooser
 make-view view? view-player view-players view-current view-turn view-zones view-vars view-cards
 (struct-out hidden-zone) (struct-out hidden-card)
 option->string

 ;; define-deck and define-game
 define-deck define-game
 game? game-definition game-setup game-turn game-end? game-winner play-game

 ;; game loop
 run-game
 game-result? game-result-state game-result-winners game-result-reason game-result-turns)
