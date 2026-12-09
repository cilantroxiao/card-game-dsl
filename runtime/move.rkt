#lang racket
;; move: the only operation that changes where cards are. Every built-in that
;; moves cards (shuffle, deal, draw) goes through it.

(require "errors.rkt" "deck-type.rkt" "game.rkt" "state.rkt")

(provide move)

;; (move st cards from to) -> new game-state
;;
;;   cards: a card or a list of cards, all of which must be in `from`.
;;   The cards are removed from `from` (the rest keep their order) and placed on
;;   top of `to` in the order given, so the first card listed ends up on top.
;;   If `from` and `to` are the same zone, this reorders it: the listed cards
;;   go to the top in the order given. That needs no rule in the game, since
;;   no card changes zone; shuffle is built on it.
;;   Moving an empty list is a no-op (after checking the zones and the rule).
;;
;; Errors, in the order they are checked:
;;   unknown-zone / unknown-player  from or to doesn't exist
;;   move-not-allowed               the game has no from -> to rule
;;   undeclared-zone/-move          the game declares #:uses and this isn't in it
;;   empty-zone                     from is empty
;;   duplicate-card                 a card is listed twice
;;   card-not-in-zone               a card isn't in from
(define (move st cards from to)
  (unless (game-state? st) (raise-argument-error 'move "game-state?" st))
  (check-zone-ref 'move st from)
  (check-zone-ref 'move st to)
  (define def (game-state-def st))
  (unless (or (equal? from to)
              (move-allowed? def (zone-ref-name from) (zone-ref-name to)))
    (raise-card-game-error exn:card-game:move-not-allowed 'move
                           "~a does not allow moving cards from ~a to ~a"
                           (game-def-name def) (zone-ref-name from) (zone-ref-name to)))
  ;; If the game declares #:uses, the zones and the move must be in it.
  (check-zone-use 'move st from)
  (check-zone-use 'move st to)
  (define u (game-def-uses def))
  (when (and u
             (not (equal? from to))
             (not (member (cons (zone-ref-name from) (zone-ref-name to)) (uses-all-moves u))))
    (raise-card-game-error exn:card-game:undeclared-move 'move
                           "~a moves cards from ~a to ~a, which its #:uses doesn't declare (declared moves: ~a)"
                           (game-def-name def) (zone-ref-name from) (zone-ref-name to)
                           (if (null? (uses-all-moves u))
                               "none"
                               (string-join (for/list ([m (in-list (uses-all-moves u))])
                                              (format "~a -> ~a" (car m) (cdr m)))
                                            ", "))))
  (define moving
    (cond
      [(card? cards) (list cards)]
      [(and (list? cards) (andmap card? cards)) cards]
      [else (raise-argument-error 'move "(or/c card? (listof card?))" cards)]))
  (define src (hash-ref (game-state-zones st) from))
  (cond
    [(null? moving) st]
    [(null? src)
     (raise-card-game-error exn:card-game:empty-zone 'move
                            "cannot move ~a from ~a: it is empty"
                            (card->string (first moving)) (zone-ref->string from))]
    [else (transfer st moving from to src)]))

(define (transfer st moving from to src)
  (define dup (check-duplicates moving #:key card-id))
  (when dup
    (raise-card-game-error exn:card-game:duplicate-card 'move
                           "~a is listed more than once" (card->string dup)))
  ;; Compare whole cards, not just ids, so a card with a real id but altered
  ;; attributes is rejected too.
  (define in-src (for/hasheqv ([c (in-list src)]) (values (card-id c) c)))
  (for ([c (in-list moving)])
    (unless (equal? (hash-ref in-src (card-id c) #f) c)
      (raise-card-game-error exn:card-game:card-not-in-zone 'move
                             "~a is not in ~a" (card->string c) (zone-ref->string from))))
  (define moving-ids (for/hasheqv ([c (in-list moving)]) (values (card-id c) #t)))
  (define zones (game-state-zones st))
  (define remaining (filter (λ (c) (not (hash-ref moving-ids (card-id c) #f))) src))
  (define new-zones
    (if (equal? from to)
        (hash-set zones from (append moving remaining))
        (hash-set (hash-set zones from remaining) to (append moving (hash-ref zones to)))))
  (struct-copy game-state st [zones new-zones]))
