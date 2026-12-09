#lang racket
;; Example tests for choose, the three choosers, and what a chooser can see.

(require rackunit "../runtime/main.rkt" "harness.rkt")

;; Go Fish-shaped game, 3 players, 5 cards each, no shuffle, so the cards are
;; known. Dealing goes Ana, Bo, Cy, Ana, ... and each card lands on top:
;;   Ana: ids 12 9 6 3 0   = A♥ J♥ 8♥ 5♥ 2♥
;;   Bo:  ids 13 10 7 4 1  = 2♦ Q♥ 9♥ 6♥ 3♥
;;   Cy:  ids 14 11 8 5 2  = 3♦ K♥ 10♥ 7♥ 4♥
;;   deck: ids 15 16 ...   (15 = 4♦)
(define gf (go-fish-game standard52))
(define (dealt-game #:choosers [choosers #f])
  (define st (new-game gf 3 '("Ana" "Bo" "Cy") #:choosers choosers))
  (deal st 5 (zone st 'deck) 'hand))
(define st (dealt-game))
(define deck (zone st 'deck))
(define (hand i) (zone st 'hand i))
(define (pairs i) (zone st 'pairs i))
(define (ids cards) (map card-id cards))
(define (names ps) (map player-name ps))

;; ---------------------------------------------------------------------------
;; No options

(test-case "choosing from no options raises no-options without asking the chooser"
  (define asked? #f)
  (define s (set-chooser st 0 (λ (v options) (set! asked? #t) (first options))))
  (check-exn exn:card-game:no-options? (λ () (choose s 0 '())))
  (check-false asked?)
  (check-exn (λ (e) (regexp-match? #rx"Ana" (exn-message e))) (λ () (choose s 0 '()))))

(test-case "a no-options error doesn't use up a scripted answer"
  (define s (set-chooser st 0 (scripted-chooser '(Bo))))
  (check-exn exn:card-game:no-options? (λ () (choose s 0 '())))
  (check-equal? (player-name (choose s 0 (others s))) "Bo"))

;; ---------------------------------------------------------------------------
;; Random choosers

(define (random-picks seed)
  (define s (set-chooser st 0 (random-chooser seed)))
  (for/list ([_ (in-range 20)]) (choose s 0 (range 10))))

(test-case "random choosers with the same seed make the same choices"
  (check-equal? (random-picks 42) (random-picks 42))
  (check-not-equal? (random-picks 42) (random-picks 43))
  (for ([x (in-list (random-picks 7))])
    (check-true (and (memv x (range 10)) #t))))

(test-case "the default chooser is random, and repeatable with a seeded generator"
  (define (default-picks)
    (with-seed 9 (λ () (for/list ([_ (in-range 20)]) (choose st 0 (range 10))))))
  (check-equal? (default-picks) (default-picks))
  (for ([x (in-list (default-picks))])
    (check-true (and (memv x (range 10)) #t))))

;; ---------------------------------------------------------------------------
;; Scripted choosers

(test-case "scripted answers come back in order; symbols match player names"
  (define s (set-chooser st 0 (scripted-chooser '(Bo K 7))))
  (define target (choose s 0 (others s)))
  (check-true (player? target))
  (check-equal? (player-name target) "Bo")
  (check-equal? (choose s 0 '(Q K)) 'K)
  (check-equal? (choose s 0 '(5 7)) 7))

(test-case "an answer that matches no option is an error naming the answer, the choice and the options"
  (define s (set-chooser st 0 (scripted-chooser '(Zed))))
  (check-exn (λ (e)
               (and (exn:card-game:bad-choice? e)
                    (regexp-match? #rx"Zed" (exn-message e))
                    (regexp-match? #rx"choice 1 by Ana" (exn-message e))
                    (regexp-match? #rx"Bo, Cy" (exn-message e))))
             (λ () (choose s 0 (others s)))))

(test-case "running out of answers is an error naming the choice and the options"
  (define s (set-chooser st 0 (scripted-chooser '(Bo))))
  (choose s 0 (others s))
  (check-exn (λ (e)
               (and (exn:card-game:bad-choice? e)
                    (regexp-match? #rx"ran out" (exn-message e))
                    (regexp-match? #rx"choice 2 by Ana" (exn-message e))
                    (regexp-match? #rx"Bo, Cy" (exn-message e))))
             (λ () (choose s 0 (others s)))))

(test-case "each player uses their own chooser"
  (define s (dealt-game #:choosers (list (scripted-chooser '(Bo))
                                         (scripted-chooser '(Cy))
                                         (scripted-chooser '(Ana)))))
  (define everyone (game-state-players s))
  (check-equal? (player-name (choose s 1 everyone)) "Cy")
  (check-equal? (player-name (choose s 2 everyone)) "Ana")
  (check-equal? (player-name (choose s 0 everyone)) "Bo"))

(test-case "a chooser that answers something that isn't an option is caught"
  (define s (set-chooser st 0 (λ (v options) 'nonsense)))
  (check-exn exn:card-game:bad-choice? (λ () (choose s 0 '(a b c)))))

(test-case "choosers must be given per player"
  (check-exn exn:card-game:unknown-player? (λ () (set-chooser st 5 (random-chooser 1))))
  (check-exn exn:card-game:unknown-player? (λ () (choose st 5 '(a))))
  (check-exn exn:fail:contract? (λ () (new-game gf 3 #:choosers (list (random-chooser 1))))))

;; ---------------------------------------------------------------------------
;; Scripted choosers make a game deterministic

;; A Go Fish turn without pairs: ask someone for a rank you hold; take their
;; cards of that rank, or draw one.
(define (ask-turn s)
  (define me (current-player s))
  (define my-hand (zone s 'hand me))
  (define target (choose s me (others s)))
  (define rank (choose s me (values-of 'rank (cards-in s my-hand))))
  (define their-hand (zone s 'hand target))
  (define asked (where (cards-in s their-hand) (λ (c) (equal? (card-ref c 'rank) rank))))
  (if (pair? asked)
      (move s asked their-hand my-hand)
      (draw s 1 (zone s 'deck) me)))

(define ask-game
  (make-game-def 'ask standard52 2 6
                 (list (make-zone 'deck 'hidden 'shared)
                       (make-zone 'hand 'owner 'per-player))
                 '((deck . hand) (hand . hand))
                 #:turn-limit 3))

(define (play-ask-game choosers #:seed [seed #f])
  (define r (run-game ask-game 3
                      (λ (s) (deal s 5 (zone s 'deck) 'hand))
                      ask-turn
                      (λ (s) #f)
                      game-state-players
                      #:names '("Ana" "Bo" "Cy")
                      #:choosers choosers
                      #:seed seed))
  (define final (game-result-state r))
  (for/list ([i (in-range 3)]) (ids (cards-in final (zone final 'hand i)))))

(define (scripts)
  (list (scripted-chooser '(Bo 2))     ; Bo has the 2♦: Ana takes it
        (scripted-chooser '(Cy 3))     ; Cy has the 3♦: Bo takes it
        (scripted-chooser '(Ana 7))))  ; Ana has no 7: Cy draws the 4♦

(test-case "a game with scripted choosers plays out the same every time"
  (check-equal? (play-ask-game (scripts)) (play-ask-game (scripts)))
  (check-equal? (play-ask-game (scripts))
                '((13 12 9 6 3 0)
                  (14 10 7 4 1)
                  (15 11 8 5 2))))

(test-case "a game with default choosers is repeatable with run-game's seed"
  (check-equal? (play-ask-game #f #:seed 5) (play-ask-game #f #:seed 5)))

;; ---------------------------------------------------------------------------
;; What a chooser can see

;; Ana's 2♥ (id 0) goes to her public pairs zone.
(define st-pairs (move st (last (cards-in st (hand 0))) (hand 0) (pairs 0)))

;; a chooser that records what it was shown, then picks with `pick`
(define (recorder seen pick)
  (λ (v options) (set-box! seen (list v options)) (pick options)))

(define (seen-by who options [pick first])
  (define seen (box #f))
  (define answer (choose (set-chooser st-pairs who (recorder seen pick)) who options))
  (values (first (unbox seen)) (second (unbox seen)) answer))

(test-case "a chooser sees its own hand and public zones, and only the size of the rest"
  (define-values (v shown answer) (seen-by 0 (others st-pairs)))
  (check-equal? (player-name (view-player v)) "Ana")
  (check-equal? (ids (view-cards v (hand 0))) '(12 9 6 3))
  (check-equal? (ids (view-cards v (pairs 0))) '(0))
  (check-equal? (view-cards v (pairs 1)) '())
  (check-equal? (view-cards v (hand 1)) (hidden-zone 5))
  (check-equal? (view-cards v (hand 2)) (hidden-zone 5))
  (check-equal? (view-cards v deck) (hidden-zone 37))
  (check-false (game-state? v)))

(test-case "no card from a hidden zone appears anywhere in a view"
  (define-values (v shown answer) (seen-by 0 (others st-pairs)))
  (define seen-ids
    (for*/list ([z (in-list (view-zones v))]
                #:when (list? (cdr z))
                [c (in-list (cdr z))])
      (card-id c)))
  (for ([hidden-id (in-list (append (ids (cards-in st-pairs (hand 1)))
                                    (ids (cards-in st-pairs (hand 2)))
                                    (ids (cards-in st-pairs deck))))])
    (check-false (memv hidden-id seen-ids))))

(test-case "another player's view hides Ana's hand"
  (define-values (v shown answer) (seen-by 1 (others st-pairs)))
  (check-equal? (view-cards v (hand 0)) (hidden-zone 4))
  (check-equal? (ids (view-cards v (hand 1))) '(13 10 7 4 1))
  (check-equal? (ids (view-cards v (pairs 0))) '(0)))

(test-case "cards the chooser can't see are offered face down, and choose returns the real card"
  (define bo-cards (cards-in st-pairs (hand 1)))
  (define-values (v shown answer) (seen-by 0 bo-cards second))
  (check-equal? shown (for/list ([k (in-range 1 6)]) (hidden-card k 5)))
  (check-equal? answer (second bo-cards)))

(test-case "a mix of visible and face-down card options"
  (define options (list (first (cards-in st-pairs (hand 0)))
                        (first (cards-in st-pairs (hand 1)))
                        (first (cards-in st-pairs (hand 2)))))
  (define-values (v shown answer) (seen-by 0 options last))
  (check-equal? shown (list (first options) (hidden-card 1 2) (hidden-card 2 2)))
  (check-equal? answer (third options)))

(test-case "public cards are offered face up to everyone"
  (define-values (v shown answer) (seen-by 1 (cards-in st-pairs (pairs 0))))
  (check-equal? shown (cards-in st-pairs (pairs 0))))

(test-case "a script can pick a face-down card by its placeholder"
  (define s (set-chooser st-pairs 0 (scripted-chooser (list (hidden-card 2 5)))))
  (check-equal? (card-id (choose s 0 (cards-in s (hand 1)))) 10))

;; ---------------------------------------------------------------------------
;; Human chooser (with string ports standing in for the terminal)

(define (human-choice input who options)
  (define out (open-output-string))
  (define s (set-chooser st-pairs who (human-chooser (open-input-string input) out)))
  (define answer (choose s who options))
  (values answer (get-output-string out)))

(test-case "the human chooser prints numbered options and reads a number"
  (define-values (answer text) (human-choice "2\n" 0 '(red green blue)))
  (check-equal? answer 'green)
  (check-true (regexp-match? #rx"Ana, your choice" text))
  (check-true (regexp-match? #rx"1\\) red" text))
  (check-true (regexp-match? #rx"3\\) blue" text)))

(test-case "the human chooser shows players by name"
  (define-values (answer text) (human-choice "2\n" 0 (others st-pairs)))
  (check-equal? (player-name answer) "Cy")
  (check-true (regexp-match? #rx"1\\) Bo" text)))

(test-case "the human chooser asks again after bad input"
  (define-values (answer text) (human-choice "x\n0\n9\n3\n" 0 '(red green blue)))
  (check-equal? answer 'blue)
  (check-equal? (length (regexp-match* #rx"Please type a number from 1 to 3" text)) 3))

(test-case "the human chooser raises bad-choice when input runs out"
  (check-exn exn:card-game:bad-choice? (λ () (human-choice "" 0 '(red green blue))))
  (check-exn exn:card-game:bad-choice? (λ () (human-choice "x\n" 0 '(red green blue)))))

(test-case "the human chooser only prints what the player may see"
  (define-values (answer text) (human-choice "1\n" 0 '(red green blue)))
  ;; Ana's own cards and the public pairs are shown
  (check-true (regexp-match? #rx"A hearts" text))
  (check-true (regexp-match? #rx"2 hearts" text))
  ;; Bo's and Cy's hands and the deck are not
  (check-true (regexp-match? #rx"Bo's hand: 5 cards, hidden" text))
  (check-true (regexp-match? #rx"deck: 37 cards, hidden" text))
  (for ([label (in-list '("Q hearts" "2 diamonds" "K hearts" "3 diamonds" "4 diamonds"))])
    (check-false (regexp-match? (regexp-quote label) text) label)))

(test-case "the human chooser offers hidden cards face down"
  (define-values (answer text) (human-choice "1\n" 0 (cards-in st-pairs (hand 1))))
  (check-equal? answer (first (cards-in st-pairs (hand 1))))
  (check-true (regexp-match? #rx"1\\) face-down card 1 of 5" text))
  (check-false (regexp-match? #rx"Q hearts" text)))
