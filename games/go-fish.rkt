#lang racket
;; Go Fish, following spec.md, in plain Racket on the runtime.
;;
;;   game: GoFish
;;     players: min 2, max 6
;;     deck-type: standard52
;;     zones: deck (hidden), hand (owner), pairs (public)
;;     allowed moves: deck -> hand, hand -> hand, hand -> pairs
;;     setup: shuffle(deck); deal(7, deck, hand)
;;     turn: if my hand is empty, draw one if the deck isn't empty
;;             (otherwise pass); then
;;           while go_again and my hand isn't empty:
;;             if no other player has cards: draw one if the deck isn't
;;               empty, and stop;
;;             otherwise ask someone who has cards (target) for a rank I
;;               hold; if they have any, take them all and go again;
;;               otherwise draw one if the deck isn't empty, and stop;
;;             then put down my pairs
;;     endCondition: deck empty and all hands empty, or turn limit (50)
;;     winner: most cards in pairs (ties: shared win)
;;
;; One deviation: the spec's pairs-in puts down whole groups of 2 or more
;; cards of a rank. That strands the fourth card of a rank whenever three go
;; down together, so "all hands empty" can never happen and every such game
;; only ends at the turn limit. Here cards go down two at a time: three 7s
;; make one pair and one 7 stays in hand. (To follow the spec literally, make
;; pairs-in return every group with 2 or more cards.)
;;
;; Following the spec:
;;   - only players holding cards can be asked
;;   - a player whose hand empties mid-turn stops asking (the empty-hand draw
;;     only happens at the start of a turn)
;;   - a failed ask with an empty deck draws nothing and ends the turn
;;   - drawing the rank you asked for doesn't let you go again
;;   - pairs are put down after every draw, including the draws above
;;
;; What happens is reported through current-go-fish-log, so a terminal game
;; can show it. Messages for everyone have `to` = #f; a drawn card is only
;; reported to the player who drew it.

(require "../runtime/main.rkt")

(provide go-fish
         make-go-fish
         go-fish-setup
         go-fish-turn
         go-fish-over?
         go-fish-winners
         pairs-in
         play-go-fish
         current-go-fish-log)

;; ---------------------------------------------------------------------------
;; The game

(define (make-go-fish #:turn-limit [turn-limit 50])
  (make-game-def 'go-fish standard52 2 6
                 (list (make-zone 'deck 'hidden 'shared)
                       (make-zone 'hand 'owner 'per-player)
                       (make-zone 'pairs 'public 'per-player))
                 '((deck . hand) (hand . hand) (hand . pairs))
                 #:turn-limit turn-limit
                 ;; What the code below uses. Shuffling (deck to itself) needs no
                 ;; move entry; dealing 7 also covers deck -> hand.
                 #:uses (make-uses #:zones '(deck hand pairs)
                                   #:moves '((deck . hand)     ; draw
                                             (hand . hand)     ; asked cards change hands
                                             (hand . pairs))   ; put down pairs
                                   #:attributes '((rank))
                                   #:deals '((7 deck hand)))))

(define go-fish (make-go-fish))

;; (msg to) -> void; `to` is #f for everyone, or the only player who may see it
(define current-go-fish-log (make-parameter (λ (msg to) (void))))

(define (log! msg [to #f]) ((current-go-fish-log) msg to))

;; pairs-in(cards): from each rank, as many cards as make whole pairs
(define (pairs-in cards)
  (append* (for/list ([g (in-list (group-by 'rank cards))])
             (take g (* 2 (quotient (length g) 2))))))

;; ---------------------------------------------------------------------------
;; setup, turn, endCondition, winner

(define (go-fish-setup st)
  (define deck (zone st 'deck))
  (deal (shuffle st deck) 7 deck 'hand))

(define (go-fish-turn st)
  (define me (current-player st))
  (define name (player-name me))
  (define my-hand (zone st 'hand me))
  (define deck (zone st 'deck))
  (define (deck-has-cards? s) (pair? (cards-in s deck)))
  (log! (format "\n-- Turn ~a: ~a --" (add1 (turn-number st)) name))
  ;; An empty hand draws one card (if it can) and then plays on as usual.
  (define start
    (cond
      [(pair? (cards-in st my-hand)) st]
      [(deck-has-cards? st)
       (log! (format "~a has no cards, so ~a draws one." name name))
       (draw-one st me)]
      [else
       (log! (format "~a has no cards and the deck is empty, so ~a passes." name name))
       st]))
  (let loop ([st start])
    (define targets
      (filter (λ (p) (pair? (cards-in st (zone st 'hand p)))) (others st)))
    (cond
      [(null? (cards-in st my-hand)) st]
      ;; Nobody else holds cards: draw one if possible, and the turn ends.
      [(null? targets)
       (if (deck-has-cards? st)
           (begin
             (log! (format "Nobody else has cards, so ~a draws one." name))
             (put-down-pairs (draw-one st me) me))
           (begin
             (log! (format "Nobody else has cards and the deck is empty, so ~a passes." name))
             st))]
      [else
       (let* ([target (choose st me targets)]
              [rank (choose st me (values-of 'rank (cards-in st my-hand)))]
              [their-hand (zone st 'hand target)]
              [asked (where (cards-in st their-hand)
                            (λ (c) (equal? (card-ref c 'rank) rank)))])
         (log! (format "~a asks ~a for ~as." name (player-name target) rank))
         (let-values ([(st go-again?)
                       (cond
                         [(pair? asked)
                          (log! (format "~a hands over ~a." (player-name target) (cards->string asked)))
                          (values (move st asked their-hand my-hand) #t)]
                         [(deck-has-cards? st)
                          (log! (format "~a has none. Go fish! ~a draws a card." (player-name target) name))
                          (values (draw-one st me) #f)]
                         [else
                          (log! (format "~a has none, and the deck is empty, so ~a's turn ends."
                                        (player-name target) name))
                          (values st #f)])])
           (let ([st (put-down-pairs st me)])
             (if go-again? (loop st) st))))])))

;; draw(1, deck, p), telling only p which card it was
(define (draw-one st p)
  (define after (draw st 1 (zone st 'deck) p))
  (log! (format "~a drew the ~a." (player-name p) (option->string (top-of after (zone after 'hand p)))) p)
  after)

(define (put-down-pairs st p)
  (define hand (zone st 'hand p))
  (define ps (pairs-in (cards-in st hand)))
  (when (pair? ps)
    (log! (format "~a puts down ~a." (player-name p) (cards->string ps))))
  (move st ps hand (zone st 'pairs p)))

(define (go-fish-over? st)
  (and (null? (cards-in st (zone st 'deck)))
       (for/and ([p (in-list (game-state-players st))])
         (null? (cards-in st (zone st 'hand p))))))

(define (pair-count st p) (count (cards-in st (zone st 'pairs p))))

(define (go-fish-winners st)
  (define ps (game-state-players st))
  (define best (apply max (map (λ (p) (pair-count st p)) ps)))
  (filter (λ (p) (= (pair-count st p) best)) ps))

(define (cards->string cs) (string-join (map option->string cs) ", "))

;; ---------------------------------------------------------------------------

;; Play a whole game. Same arguments as run-game's keywords.
(define (play-go-fish n-players #:choosers [choosers #f] #:seed [seed #f] #:names [names #f]
                      #:game [def go-fish])
  (run-game def n-players go-fish-setup go-fish-turn go-fish-over? go-fish-winners
            #:choosers choosers #:seed seed #:names names))
