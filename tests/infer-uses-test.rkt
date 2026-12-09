#lang racket
;; define-game filling in #:uses from the setup/turn/end-when/winner bodies.

(require rackunit syntax/macro-testing "../runtime/main.rkt" "../games/go-fish.rkt")

;; Expand a define-game form named g and return the game. A compile error
;; becomes an exception raised when this runs.
(define-syntax-rule (try-game clause ...)
  (convert-compile-time-error
   (let ()
     (define-game g clause ...)
     g)))

;; A game with a deck, hands, a shared discard and a per-player pile. Each test
;; supplies the players clause, an optional uses clause, and the four bodies.
(define-syntax-rule (table-game players-clause (other ...)
                                setup-clause turn-clause end-clause winner-clause)
  (try-game players-clause
            (deck standard52)
            (zones [deck hidden shared] [hand owner per-player]
                   [discard public shared] [pile public per-player])
            (allowed-moves [deck -> hand] [hand -> discard] [deck -> pile] [discard -> deck])
            other ...
            setup-clause turn-clause end-clause winner-clause))

(define-syntax-rule (compile-error form)
  (with-handlers ([exn:fail:syntax? values]) form #f))

(define (highlighted e) (map syntax->datum (exn:fail:syntax-exprs e)))
(define (highlights? e datum) (and (member datum (highlighted e)) #t))
(define (highlight-count e datum) (length (filter (λ (d) (equal? d datum)) (highlighted e))))
(define (highlights-call? e head)
  (for/or ([d (in-list (highlighted e))]) (and (pair? d) (eq? (car d) head))))

(define (declared g) (game-def-uses (game-definition g)))
(define (zones-of g) (list->set (uses-zones (declared g))))
(define (moves-of g) (list->set (uses-moves (declared g))))

;; ---------------------------------------------------------------------------
;; What gets inferred

(test-case "zones, moves, deals, attributes and values are read from the bodies"
  (define g
    (table-game (players 2 4) ()
                (setup (st)
                  (define deck (zone st 'deck))
                  (deal (shuffle st deck) 3 deck 'hand))
                (turn (st)
                  (define me (current-player st))
                  (let* ([h (zone st 'hand me)]
                         [st (move st (top-of st h) h (zone st 'discard))]   ; hand -> discard
                         [st (draw st 1 (zone st 'deck) me)]                 ; deck -> hand
                         [st (draw st 1 (zone st 'deck) me 'pile)])          ; deck -> pile
                    st))
                (end-when (st)
                  (for/or ([c (in-list (cards-in st (zone st 'pile (current-player st))))])
                    (equal? (card-ref c 'suit) 'hearts)))
                (winner (st)
                  (group-by 'rank (cards-in st (zone st 'discard)))
                  '())))
  (define u (declared g))
  (check-equal? (zones-of g) (set 'deck 'hand 'discard 'pile))
  (check-equal? (moves-of g) (set '(hand . discard) '(deck . hand) '(deck . pile)))
  (check-equal? (uses-deals u) '((3 deck hand)))
  (check-equal? (list->set (map car (uses-attributes u))) (set 'suit 'rank))
  (check-equal? (assoc 'suit (uses-attributes u)) '(suit hearts))
  (check-equal? (assoc 'rank (uses-attributes u)) '(rank)))

(test-case "values are found on either side of equal?, eq? and eqv?"
  (define g
    (table-game (players 2 4) ()
                (setup (st) st)
                (turn (st) st)
                (end-when (st)
                  (define c (top-of st (zone st 'deck)))
                  (or (eq? 'spades (card-ref c 'suit))
                      (eqv? (card-ref c 'rank) 7)))
                (winner (st) '())))
  (check-equal? (assoc 'suit (uses-attributes (declared g))) '(suit spades))
  (check-equal? (assoc 'rank (uses-attributes (declared g))) '(rank 7)))

(test-case "shuffling uses a zone but no move"
  (define g (table-game (players 2 4) ()
                        (setup (st) (define d (zone st 'deck)) (shuffle st d))
                        (turn (st) st) (end-when (st) #t) (winner (st) '())))
  (check-equal? (zones-of g) (set 'deck))
  (check-equal? (moves-of g) (set)))

(test-case "a deal with a computed count is a move but not a counted deal"
  (define g (table-game (players 2 4) ()
                        (setup (st) (deal st (add1 2) (zone st 'deck) 'hand))
                        (turn (st) st) (end-when (st) #t) (winner (st) '())))
  (check-equal? (uses-deals (declared g)) '())
  (check-equal? (moves-of g) (set '(deck . hand))))

(test-case "a move between two players' zones with the same name is inferred"
  ;; As in Go Fish's ask. hand -> hand isn't allowed in this game, so finding
  ;; the move makes a compile error.
  (define e (compile-error
             (table-game (players 2 4) ()
                         (setup (st) st)
                         (turn (st)
                           (define mine (zone st 'hand (current-player st)))
                           (define theirs (zone st 'hand (next-player st)))
                           (move st (top-of st theirs) theirs mine))
                         (end-when (st) #t)
                         (winner (st) '()))))
  (check-regexp-match #rx"the move hand -> hand \\(used in turn\\) is not one of g's allowed moves"
                      (exn-message e))
  (check-true (highlights-call? e 'move)))

(test-case "moving a zone to itself, written identically, isn't a move"
  (define g (table-game (players 2 4) ()
                        (setup (st) st)
                        (turn (st)
                          (define h (zone st 'hand (current-player st)))
                          (move st (top-of st h) h h))
                        (end-when (st) #t)
                        (winner (st) '())))
  (check-equal? (moves-of g) (set))
  (check-equal? (zones-of g) (set 'hand)))

(test-case "a name bound to two different zones isn't used"
  (define g (table-game (players 2 4) ()
                        (setup (st) st)
                        (turn (st)
                          (define z (zone st 'hand (current-player st)))
                          (move st (top-of st z) z (zone st 'discard)))
                        (end-when (st)
                          (define z (zone st 'discard))
                          (null? (cards-in st z)))
                        (winner (st) '())))
  ;; z means hand in one place and discard in another, so the move isn't inferred
  (check-equal? (moves-of g) (set))
  (check-equal? (zones-of g) (set 'hand 'discard)))

(test-case "zones computed at run time aren't inferred"
  (define g (table-game (players 2 4) ()
                        (setup (st) st)
                        (turn (st) (cards-in st (zone st (if (odd? (turn-number st)) 'discard 'deck))) st)
                        (end-when (st) #t)
                        (winner (st) '())))
  (check-false (declared g)))

(test-case "the uses clause and the bodies are merged without repeats"
  (define g (table-game (players 2 4)
                        ((uses #:zones (discard) #:moves ([hand -> discard]) #:attributes ([suit hearts])))
                        (setup (st) st)
                        (turn (st)
                          (define h (zone st 'hand (current-player st)))
                          (define c (top-of st h))
                          (if (equal? (card-ref c 'suit) 'hearts)
                              (move st c h (zone st 'discard))
                              st))
                        (end-when (st) #t)
                        (winner (st) '())))
  (define u (declared g))
  (check-equal? (uses-zones u) '(discard hand))
  (check-equal? (uses-moves u) '((hand . discard)))
  (check-equal? (uses-attributes u) '((suit hearts))))

(test-case "deals in the uses clause replace the ones found; those still count as moves"
  ;; 9 x 6 = 54 would be too many, but the clause says the deal is 2
  (define g (table-game (players 2 6)
                        ((uses #:deals ([2 deck hand])))
                        (setup (st) (deal st 9 (zone st 'deck) 'hand))
                        (turn (st) st) (end-when (st) #t) (winner (st) '())))
  (check-equal? (uses-deals (declared g)) '((2 deck hand)))
  (check-true (set-member? (moves-of g) '(deck . hand))))

(test-case "Go Fish infers the same declaration it used to spell out"
  (define u (game-def-uses go-fish))
  (check-equal? (list->set (uses-zones u)) (set 'deck 'hand 'pairs))
  (check-equal? (list->set (uses-moves u)) (set '(deck . hand) '(hand . hand) '(hand . pairs)))
  (check-equal? (uses-attributes u) '((rank)))
  (check-equal? (uses-deals u) '((7 deck hand))))

;; ---------------------------------------------------------------------------
;; Compile errors pointing into the bodies

(test-case "a misspelled zone in a body is highlighted where it's used"
  (define e (compile-error
             (table-game (players 2 4) ()
                         (setup (st) st)
                         (turn (st) (cards-in st (zone st 'hnad)) st)
                         (end-when (st) #t)
                         (winner (st) '()))))
  (check-regexp-match #rx"g has 1 problem" (exn-message e))
  (check-regexp-match #rx"zone hnad \\(used in turn\\) is not a zone of g" (exn-message e))
  (check-true (highlights? e 'hnad)))

(test-case "the same misspelling in two places is one problem, highlighted twice"
  (define e (compile-error
             (table-game (players 2 4) ()
                         (setup (st) (cards-in st (zone st 'dekc)) st)
                         (turn (st) (cards-in st (zone st 'dekc)) st)
                         (end-when (st) #t)
                         (winner (st) '()))))
  (check-regexp-match #rx"g has 1 problem" (exn-message e))
  (check-equal? (highlight-count e 'dekc) 2))

(test-case "a misspelled zone in a move is reported once, not again for the move"
  (define e (compile-error
             (table-game (players 2 4) ()
                         (setup (st) st)
                         (turn (st)
                           (define h (zone st 'hand (current-player st)))
                           (move st (top-of st h) h (zone st 'dsicard)))
                         (end-when (st) #t)
                         (winner (st) '()))))
  (check-regexp-match #rx"g has 1 problem" (exn-message e))
  (check-true (highlights? e 'dsicard)))

(test-case "an unknown attribute in a body"
  (define e (compile-error
             (table-game (players 2 4) ()
                         (setup (st) st)
                         (turn (st) (card-ref (top-of st (zone st 'deck)) 'colour) st)
                         (end-when (st) #t)
                         (winner (st) '()))))
  (check-regexp-match #rx"attribute colour is not an attribute of deck type standard52" (exn-message e))
  (check-true (highlights? e 'colour)))

(test-case "an unknown attribute value in a body"
  (define e (compile-error
             (table-game (players 2 4) ()
                         (setup (st) st)
                         (turn (st) st)
                         (end-when (st) (equal? (card-ref (top-of st (zone st 'deck)) 'suit) 'green))
                         (winner (st) '()))))
  (check-regexp-match #rx"green is not a value of attribute suit" (exn-message e))
  (check-true (highlights? e 'green)))

(test-case "a move in a body that isn't allowed"
  (define e (compile-error
             (table-game (players 2 4) ()
                         (setup (st) st)
                         (turn (st)
                           (define h (zone st 'hand (current-player st)))
                           (move st (top-of st h) h (zone st 'deck)))
                         (end-when (st) #t)
                         (winner (st) '()))))
  (check-regexp-match #rx"the move hand -> deck \\(used in turn\\) is not one of g's allowed moves" (exn-message e))
  (check-true (highlights-call? e 'move)))

(test-case "a deal in a body that's too large"
  (define e (compile-error
             (table-game (players 2 6) ()
                         (setup (st) (deal st 9 (zone st 'deck) 'hand))
                         (turn (st) st) (end-when (st) #t) (winner (st) '()))))
  (check-regexp-match #rx"dealing 9 cards to each of up to 6 players needs 54 cards" (exn-message e))
  (check-true (highlights-call? e 'deal)))

(test-case "problems in the uses clause and in bodies are reported together"
  (define e (compile-error
             (table-game (players 2 4)
                         ((uses #:attributes ([colour])))
                         (setup (st) st)
                         (turn (st) (cards-in st (zone st 'hnad)) st)
                         (end-when (st) #t)
                         (winner (st) '()))))
  (check-regexp-match #rx"g has 2 problems" (exn-message e))
  (check-true (highlights? e 'colour))
  (check-true (highlights? e 'hnad)))

;; ---------------------------------------------------------------------------
;; What the scan can't see is still caught while the game runs

;; a helper outside define-game, so its move isn't seen
(define (discard-top st)
  (define h (zone st 'hand (current-player st)))
  (move st (top-of st h) h (zone st 'discard)))

(test-case "a move made by a helper outside the bodies is caught while the game runs"
  (define g (table-game (players 2 2) ()
                        (setup (st) (deal st 1 (zone st 'deck) 'hand))
                        (turn (st) (cards-in st (zone st 'discard)) (discard-top st))
                        (end-when (st) #f)
                        (winner (st) '())))
  ;; inferred: zones deck and discard, the deal (which adds hand and deck -> hand),
  ;; but not hand -> discard
  (check-false (set-member? (moves-of g) '(hand . discard)))
  (check-exn exn:card-game:undeclared-move? (λ () (play-game g 2))))
