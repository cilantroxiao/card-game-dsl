#lang racket
;; check-game: the static errors of spec section 4, checked before a game starts.
;;
;; It checks a game's #:uses declaration (see make-uses in game.rkt) against
;; the game definition and its deck type:
;;   unknown-zone             a zone the code uses isn't one of the game's zones
;;   unknown-attribute        an attribute the code reads isn't in the deck type
;;   unknown-attribute-value  a literal value isn't a value of its attribute
;;   move-not-allowed         a move the code does (or a deal) isn't an allowed move
;;   too-many-cards-dealt     cards dealt x max players > deck size
;;
;; Every problem is collected, then all of them are reported together in one
;; exn:card-game:static, whose `problems` field lists them as static-problem
;; structs. A game without #:uses has nothing to check.
;;
;; (Undefined names are checked when a game variable is used, by get-var and
;; set-var.)

(require "errors.rkt" "deck-type.rkt" "game.rkt")

(provide check-game (struct-out static-problem))

;; kind:    one of the symbols above
;; message: a sentence describing it
;; subject: where in the #:uses declaration it comes from, so define-game can
;;          point at the source:
;;            (zones i)               the i-th zone
;;            (moves i) (moves i from) (moves i to)
;;                                    the i-th move, or one of its zones
;;            (attributes i)          the i-th attribute's name
;;            (values i j)            its j-th value
;;            (deals i) (deals i from) (deals i to)
;;            (deal-total)            all the deals together
(struct static-problem (kind message subject) #:transparent)

;; -> def, or raises exn:card-game:static
(define (check-game def)
  (unless (game-def? def) (raise-argument-error 'check-game "game-def?" def))
  (define u (game-def-uses def))
  (define problems (if u (find-problems def u) '()))
  (unless (null? problems)
    (raise (exn:card-game:static
            (format "check-game: ~a has ~a:\n~a"
                    (game-def-name def)
                    (if (= 1 (length problems)) "1 problem" (format "~a problems" (length problems)))
                    (string-join (for/list ([p (in-list problems)] [i (in-naturals 1)])
                                   (format "  ~a. ~a" i (static-problem-message p)))
                                 "\n"))
            (current-continuation-marks)
            problems)))
  def)

(define (find-problems def u)
  (define name (game-def-name def))
  (define dt (game-def-deck-type def))
  (define zone-names (map zone-decl-name (game-def-zones def)))
  (define allowed (game-def-allowed-moves def))
  (define (known-zone? z) (memq z zone-names))
  (define (shared? z)
    (eq? 'shared (zone-decl-scope (findf (λ (d) (eq? (zone-decl-name d) z)) (game-def-zones def)))))

  (define (unknown-zone z where subject)
    (static-problem 'unknown-zone
                    (format "zone ~a (~a) is not a zone of ~a; its zones are ~a"
                            z where name (join zone-names))
                    subject))

  ;; unknown zones in a move, or the move itself not being allowed.
  ;; subject: (moves i) or (deals i)
  (define (move-problems from to where subject)
    (define bad (filter (negate known-zone?) (remove-duplicates (list from to))))
    (cond
      [(pair? bad)
       (for/list ([z (in-list bad)])
         (unknown-zone z where (append subject (list (if (eq? z from) 'from 'to)))))]
      ;; A shared zone to itself is a reorder and needs no rule. A per-player
      ;; zone to itself (hand -> hand) is one player's zone to another's.
      [(or (and (eq? from to) (shared? from)) (member (cons from to) allowed)) '()]
      [else
       (list (static-problem 'move-not-allowed
                             (format "the move ~a -> ~a (~a) is not one of ~a's allowed moves: ~a"
                                     from to where name
                                     (join (for/list ([m (in-list allowed)])
                                             (format "~a -> ~a" (car m) (cdr m)))))
                             subject))]))

  (define zone-problems
    (for/list ([z (in-list (uses-zones u))] [i (in-naturals)] #:unless (known-zone? z))
      (unknown-zone z "in #:uses zones" (list 'zones i))))

  (define declared-move-problems
    (append* (for/list ([m (in-list (uses-moves u))] [i (in-naturals)])
               (move-problems (car m) (cdr m) "in #:uses moves" (list 'moves i)))))

  (define attribute-problems
    (append*
     (for/list ([a (in-list (uses-attributes u))] [i (in-naturals)])
       (define attr (car a))
       (cond
         [(not (memq attr (deck-type-attribute-names dt)))
          (list (static-problem 'unknown-attribute
                                (format "attribute ~a is not an attribute of deck type ~a; its attributes are ~a"
                                        attr (deck-type-name dt) (join (deck-type-attribute-names dt)))
                                (list 'attributes i)))]
         [else
          (let ([known (deck-type-attribute-values dt attr)])
            (for/list ([v (in-list (cdr a))] [j (in-naturals)] #:unless (member v known))
              (static-problem 'unknown-attribute-value
                              (format "~s is not a value of attribute ~a in deck type ~a; its values are ~a"
                                      v attr (deck-type-name dt) (join known))
                              (list 'values i j))))]))))

  (define deals (uses-deals u))

  (define deal-move-problems
    (append* (for/list ([d (in-list deals)] [i (in-naturals)])
               (move-problems (second d) (third d)
                              (format "from dealing ~a ~a -> ~a" (first d) (second d) (third d))
                              (list 'deals i)))))

  (define dealt-each (for/sum ([d (in-list deals)]) (first d)))
  (define most-players (game-def-max-players def))
  (define needed (* dealt-each most-players))
  (define size (deck-type-size dt))
  (define deal-size-problems
    (if (> needed size)
        (list (static-problem 'too-many-cards-dealt
                              (format "dealing ~a cards to each of up to ~a players needs ~a cards, but deck type ~a has only ~a"
                                      (if (= 1 (length deals))
                                          dealt-each
                                          (format "~a = ~a" (string-join (map (compose ~a first) deals) " + ")
                                                  dealt-each))
                                      most-players needed (deck-type-name dt) size)
                              (list 'deal-total)))
        '()))

  (append zone-problems declared-move-problems attribute-problems
          deal-move-problems deal-size-problems))

(define (join xs) (string-join (map ~a xs) ", "))
