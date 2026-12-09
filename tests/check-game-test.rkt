#lang racket
;; check-game (spec section 4 static errors) and enforcing #:uses while a game runs.

(require rackunit "../runtime/main.rkt" "../games/go-fish.rkt")

;; A small game: deck, hands, a discard pile; deck -> hand and hand -> discard.
(define zones (list (make-zone 'deck 'hidden 'shared)
                    (make-zone 'hand 'owner 'per-player)
                    (make-zone 'discard 'public 'shared)))
(define allowed '((deck . hand) (hand . discard)))

;; Two turns: in the running-game tests each player acts once on the one card
;; they were dealt.
(define (game-using u #:max-players [most 4] #:turn-limit [limit 2])
  (make-game-def 'test standard52 2 most zones allowed #:uses u #:turn-limit limit))

;; the problems check-game reports, or '() if none
(define (problems-of def)
  (with-handlers ([exn:card-game:static? exn:card-game:static-problems])
    (check-game def)
    '()))
(define (kinds def) (map static-problem-kind (problems-of def)))
(define (message-of def)
  (with-handlers ([exn:card-game:static? exn-message]) (check-game def) ""))

;; ---------------------------------------------------------------------------
;; Definitions with no problems

(test-case "a correct declaration passes"
  (define def (game-using (make-uses #:zones '(deck hand)
                                     #:moves '((deck . hand) (hand . discard))
                                     #:attributes '((suit hearts) (rank))
                                     #:deals '((5 deck hand)))))
  (check-eq? (check-game def) def))

(test-case "Go Fish's declaration passes"
  (check-eq? (check-game go-fish) go-fish))

(test-case "a game with no declaration has nothing to check"
  (check-not-exn (λ () (check-game (game-using #f)))))

(test-case "moving a zone to itself needs no allowed move"
  (check-equal? (kinds (game-using (make-uses #:moves '((deck . deck))))) '()))

(test-case "a per-player zone to the same zone name is one player's to another's, and needs a rule"
  ;; hand is per-player and hand -> hand isn't allowed here
  (check-equal? (kinds (game-using (make-uses #:moves '((hand . hand))))) '(move-not-allowed)))

(test-case "dealing exactly the whole deck is fine"
  ;; 13 x 4 players = 52
  (check-equal? (kinds (game-using (make-uses #:deals '((13 deck hand))))) '())
  ;; 7 + 6 = 13 x 4 = 52
  (check-equal? (kinds (game-using (make-uses #:deals '((7 deck hand) (6 deck hand))))) '()))

;; ---------------------------------------------------------------------------
;; One broken definition per static error

(test-case "unknown zone"
  (define def (game-using (make-uses #:zones '(deck graveyard))))
  (check-equal? (kinds def) '(unknown-zone))
  (check-regexp-match #rx"zone graveyard \\(in #:uses zones\\) is not a zone of test; its zones are deck, hand, discard"
                      (message-of def))
  ;; also found in moves and deals
  (check-equal? (kinds (game-using (make-uses #:moves '((deck . graveyard))))) '(unknown-zone))
  (check-regexp-match #rx"from dealing 3 pile -> hand"
                      (message-of (game-using (make-uses #:deals '((3 pile hand)))))))

(test-case "unknown attribute name"
  (define def (game-using (make-uses #:attributes '((colour)))))
  (check-equal? (kinds def) '(unknown-attribute))
  (check-regexp-match #rx"attribute colour is not an attribute of deck type standard52; its attributes are suit, rank"
                      (message-of def)))

(test-case "unknown attribute value"
  (define def (game-using (make-uses #:attributes '((suit green) (rank 1 K)))))
  (check-equal? (kinds def) '(unknown-attribute-value unknown-attribute-value))
  (check-regexp-match #rx"green is not a value of attribute suit in deck type standard52; its values are hearts, diamonds, clubs, spades"
                      (message-of def))
  (check-regexp-match #rx"1 is not a value of attribute rank" (message-of def)))

(test-case "move not in the allowed moves"
  (define def (game-using (make-uses #:moves '((hand . deck)))))
  (check-equal? (kinds def) '(move-not-allowed))
  (check-regexp-match #rx"the move hand -> deck \\(in #:uses moves\\) is not one of test's allowed moves: deck -> hand, hand -> discard"
                      (message-of def))
  ;; a deal is a move too
  (check-equal? (kinds (game-using (make-uses #:deals '((5 deck discard))))) '(move-not-allowed)))

(test-case "cards dealt x max players > deck size"
  (define def (game-using (make-uses #:deals '((9 deck hand))) #:max-players 6))
  (check-equal? (kinds def) '(too-many-cards-dealt))
  (check-regexp-match #rx"dealing 9 cards to each of up to 6 players needs 54 cards, but deck type standard52 has only 52"
                      (message-of def))
  ;; several deals add up
  (check-regexp-match #rx"dealing 7 \\+ 7 = 14 cards to each of up to 4 players needs 56 cards"
                      (message-of (game-using (make-uses #:deals '((7 deck hand) (7 deck hand)))))))

;; ---------------------------------------------------------------------------
;; Several problems at once

(test-case "every problem is reported together"
  (define def (game-using (make-uses #:zones '(graveyard)
                                     #:moves '((hand . deck))
                                     #:attributes '((colour) (suit green))
                                     #:deals '((20 deck hand)))))
  (check-equal? (kinds def)
                '(unknown-zone move-not-allowed unknown-attribute unknown-attribute-value
                  too-many-cards-dealt))
  (define msg (message-of def))
  (check-regexp-match #rx"^check-game: test has 5 problems:" msg)
  (check-regexp-match #rx"1\\. zone graveyard" msg)
  (check-regexp-match #rx"2\\. the move hand -> deck" msg)
  (check-regexp-match #rx"3\\. attribute colour" msg)
  (check-regexp-match #rx"4\\. green is not a value" msg)
  (check-regexp-match #rx"5\\. dealing 20 cards" msg))

;; ---------------------------------------------------------------------------
;; run-game checks first

(test-case "run-game rejects a broken game before setup runs"
  (define setup-ran? #f)
  (define def (game-using (make-uses #:zones '(graveyard))))
  (check-exn exn:card-game:static?
             (λ () (run-game def 2 (λ (st) (set! setup-ran? #t) st) values (λ (st) #f) game-state-players)))
  (check-false setup-ran?))

(test-case "malformed declarations are rejected when they're made"
  (check-exn exn:card-game:definition? (λ () (make-uses #:zones '("deck"))))
  (check-exn exn:card-game:definition? (λ () (make-uses #:moves '(deck))))
  (check-exn exn:card-game:definition? (λ () (make-uses #:attributes '(rank))))
  (check-exn exn:card-game:definition? (λ () (make-uses #:deals '((7 deck)))))
  (check-exn exn:card-game:definition? (λ () (game-using 'everything))))

;; ---------------------------------------------------------------------------
;; The declaration is enforced while the game runs

(define (my-hand st) (zone st 'hand (current-player st)))
(define (deal-one st) (deal st 1 (zone st 'deck) 'hand))
(define (never st) #f)

(define (play def turn)
  (run-game def 2 deal-one turn never game-state-players #:seed 1))

;; a turn that discards the top card of the current player's hand
(define (discard-top st)
  (move st (top-of st (my-hand st)) (my-hand st) (zone st 'discard)))

(test-case "a game whose code does an undeclared move is stopped"
  ;; hand -> discard is allowed, but the declaration only lists deck -> hand
  (define def (game-using (make-uses #:zones '(deck hand discard)
                                     #:moves '((deck . hand))
                                     #:deals '((1 deck hand)))))
  (check-equal? (kinds def) '())   ; the declaration itself is fine
  (check-exn exn:card-game:undeclared-move? (λ () (play def discard-top)))
  (check-exn (λ (e) (regexp-match? #rx"test moves cards from hand to discard, which its #:uses doesn't declare \\(declared moves: deck -> hand\\)"
                                   (exn-message e)))
             (λ () (play def discard-top)))
  ;; declaring the move fixes it
  (define fixed (game-using (make-uses #:zones '(deck hand discard)
                                       #:moves '((deck . hand) (hand . discard))
                                       #:deals '((1 deck hand)))))
  (check-not-exn (λ () (play fixed discard-top))))

(test-case "a game whose code uses an undeclared zone is stopped"
  (define def (game-using (make-uses #:moves '((deck . hand)) #:deals '((1 deck hand)))))
  (check-exn exn:card-game:undeclared-zone?
             (λ () (play def (λ (st) (cards-in st (zone st 'discard)) st))))
  (check-exn (λ (e) (regexp-match? #rx"test uses zone discard, which its #:uses doesn't declare \\(declared zones: deck, hand\\)"
                                   (exn-message e)))
             (λ () (play def (λ (st) (cards-in st (zone st 'discard)) st)))))

(test-case "a game whose code reads an undeclared attribute is stopped"
  (define def (game-using (make-uses #:moves '((deck . hand))
                                     #:attributes '((rank))
                                     #:deals '((1 deck hand)))))
  (define (read-attr attr) (λ (st) (card-ref (top-of st (my-hand st)) attr) st))
  (check-not-exn (λ () (play def (read-attr 'rank))))
  (check-exn exn:card-game:undeclared-attribute? (λ () (play def (read-attr 'suit))))
  (check-exn (λ (e) (regexp-match? #rx"test reads attribute suit, which its #:uses doesn't declare \\(declared attributes: rank\\)"
                                   (exn-message e)))
             (λ () (play def (read-attr 'suit))))
  ;; outside a running game, card-ref reads anything
  (check-not-exn (λ () (card-ref (first (build-deck standard52)) 'suit))))

(test-case "shuffling needs no declared move"
  (define def (game-using (make-uses #:zones '(deck hand))))
  (check-not-exn
   (λ () (run-game def 2 (λ (st) (shuffle st (zone st 'deck))) values never game-state-players))))

(test-case "Go Fish plays within its declaration"
  (for ([seed (in-range 5)])
    (check-not-exn
     (λ () (play-go-fish 3 #:seed seed
                         #:choosers (for/list ([i (in-range 3)]) (random-chooser (+ seed i))))))))
