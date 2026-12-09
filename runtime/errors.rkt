#lang racket
;; Errors raised by the card-game runtime.
;;
;; Every runtime error is an exn:card-game, so callers can catch them all at
;; once, and each kind of error has its own subtype so tests (and later the
;; surface language) can tell which rule was broken.

(provide (struct-out exn:card-game)
         (struct-out exn:card-game:definition)
         (struct-out exn:card-game:unknown-attribute)
         (struct-out exn:card-game:unknown-attribute-value)
         (struct-out exn:card-game:unknown-zone)
         (struct-out exn:card-game:unknown-player)
         (struct-out exn:card-game:player-count)
         (struct-out exn:card-game:move-not-allowed)
         (struct-out exn:card-game:empty-zone)
         (struct-out exn:card-game:card-not-in-zone)
         (struct-out exn:card-game:duplicate-card)
         (struct-out exn:card-game:not-enough-cards)
         (struct-out exn:card-game:undefined-name)
         (struct-out exn:card-game:no-options)
         (struct-out exn:card-game:bad-choice)
         (struct-out exn:card-game:static)
         (struct-out exn:card-game:undeclared)
         (struct-out exn:card-game:undeclared-zone)
         (struct-out exn:card-game:undeclared-move)
         (struct-out exn:card-game:undeclared-attribute)
         raise-card-game-error
         raise-definition-error)

(struct exn:card-game exn:fail ())

;; A deck-type, zone or game definition is malformed in a way not covered by a
;; more specific error below (missing attribute, empty contains, min > max ...).
(struct exn:card-game:definition exn:card-game ())

;; Spec §4 (static, checked at runtime for now): unknown attribute name / value.
(struct exn:card-game:unknown-attribute exn:card-game ())
(struct exn:card-game:unknown-attribute-value exn:card-game ())

;; Spec §4 (static, checked at runtime for now): unknown zone name.
(struct exn:card-game:unknown-zone exn:card-game ())
;; A per-player zone was named for a player who doesn't exist.
(struct exn:card-game:unknown-player exn:card-game ())
;; new-game was asked for a player count outside the game's min/max.
(struct exn:card-game:player-count exn:card-game ())

;; Spec §4 (static, also checked at runtime): move not allowed by the game's
;; movement rules. Also raised for a move from a zone to itself.
(struct exn:card-game:move-not-allowed exn:card-game ())

;; Spec §4 (dynamic): move card from an empty zone.
(struct exn:card-game:empty-zone exn:card-game ())
;; A move named a card that is not in the source zone.
(struct exn:card-game:card-not-in-zone exn:card-game ())
;; A move listed the same card twice (would otherwise duplicate it).
(struct exn:card-game:duplicate-card exn:card-game ())

;; deal or draw needed more cards than the zone has. A kind of empty-zone
;; error, so handlers for empty-zone catch it too.
(struct exn:card-game:not-enough-cards exn:card-game:empty-zone ())

;; Spec §4 (static, checked at runtime for now): undefined name. Raised for a
;; game variable the game didn't declare.
(struct exn:card-game:undefined-name exn:card-game ())

;; Spec §4 (dynamic): choose with no options.
(struct exn:card-game:no-options exn:card-game ())
;; A chooser gave an answer that isn't one of the options: a scripted answer
;; that matches none of them, a script that ran out, or no input left for a
;; human chooser.
(struct exn:card-game:bad-choice exn:card-game ())

;; Spec §4 static errors, found by check-game before a game starts. One
;; exception carries every problem found: `problems` is a list of
;; static-problem structs (check.rkt), each with a kind and a message.
(struct exn:card-game:static exn:card-game (problems))

;; The game's code used something its #:uses declaration doesn't list.
(struct exn:card-game:undeclared exn:card-game ())
(struct exn:card-game:undeclared-zone exn:card-game:undeclared ())
(struct exn:card-game:undeclared-move exn:card-game:undeclared ())
(struct exn:card-game:undeclared-attribute exn:card-game:undeclared ())

;; (raise-card-game-error exn-constructor who format-string arg ...)
(define (raise-card-game-error make-exn who fmt . args)
  (raise (make-exn (format "~a: ~a" who (apply format fmt args))
                   (current-continuation-marks))))

(define (raise-definition-error who fmt . args)
  (apply raise-card-game-error exn:card-game:definition who fmt args))
