#lang racket
;; define-game: a whole game definition in one form, checked while compiling.
;;
;;   (define-game go-fish
;;     (players 2 6)
;;     (deck standard52)
;;     (zones [deck hidden shared] [hand owner per-player] [pairs public per-player])
;;     (allowed-moves [deck -> hand] [hand -> hand] [hand -> pairs])
;;     (uses #:zones (deck hand pairs)                 ; optional
;;           #:moves ([deck -> hand] [hand -> pairs])
;;           #:attributes ([rank] [suit hearts])      ; name, then literal values
;;           #:deals ([7 deck hand]))                 ; [count from to-zone]
;;     (turn-limit 50)                                ; optional, default 50
;;     (vars [current_color #f])                      ; optional
;;     (initial-zone deck)                            ; optional, default deck
;;     (setup (st) body ...)                          ; state -> state
;;     (turn (st) body ...)                           ; state -> state
;;     (end-when (st) body ...)                       ; state -> boolean
;;     (winner (st) body ...))                        ; state -> list of players
;;
;; Clauses come in any order, each at most once. The bodies are ordinary Racket
;; that calls the runtime; each clause with (st) becomes (λ (st) body ...).
;;
;; `go-fish` is bound to a `game`: the game definition (made with
;; make-game-def) plus the four functions. (play-game g n ...) runs it.
;;
;; The game's #:uses declaration is the uses clause merged with what
;; infer-uses finds in the four bodies (zone, move, draw, deal and shuffle calls
;; with literal zone names; attributes and literal values read with card-ref,
;; values-of, group-by and equal?). Repeats are combined. If the uses clause
;; gives #:deals, those are the deals; otherwise every deal call found counts.
;; With no uses clause and nothing found, the game declares nothing.
;;
;; While compiling, define-game reports as compile errors, pointing at the bad
;; part of the source:
;;   - zones declared twice, allowed moves naming unknown zones, a bad player
;;     range, a missing or per-player initial zone
;;   - when the deck is a define-deck deck: everything check-game finds in the
;;     declaration (unknown zone, unknown attribute or value, move not allowed,
;;     too many cards dealt), highlighted wherever it appears, in the uses
;;     clause or in a body
;; All problems are reported together in one error, with every bad part
;; highlighted. If the deck is some other expression, check-game still runs
;; when the game starts (in run-game).

(require "game.rkt" "loop.rkt" "define-deck.rkt"
         ;; the functions infer-uses recognises in the bodies
         "move.rkt" "builtins.rkt" "state.rkt" "deck-type.rkt"
         (for-syntax racket/base racket/list racket/string syntax/parse
                     "errors.rkt" "game.rkt" "check.rkt" "infer-uses.rkt"))

(provide define-game
         (struct-out game)
         play-game)

;; definition: a game-def; the rest: the functions run-game takes
(struct game (definition setup turn end? winner))

(define (play-game g n-players #:seed [seed #f] #:names [names #f] #:choosers [choosers #f])
  (run-game (game-definition g) n-players
            (game-setup g) (game-turn g) (game-end? g) (game-winner g)
            #:seed seed #:names names #:choosers choosers))

;; ---------------------------------------------------------------------------

(begin-for-syntax
  (define-syntax-class zone-spec
    #:description "a zone [name visibility scope], e.g. [hand owner per-player]"
    #:datum-literals (hidden owner public shared per-player)
    (pattern [name:id (~and vis (~or* hidden owner public)) (~and scope (~or* shared per-player))]))

  (define-syntax-class move-spec
    #:description "a move [from -> to]"
    #:datum-literals (->)
    (pattern [from:id -> to:id]))

  (define-syntax-class attr-spec
    #:description "an attribute [name value ...]"
    (pattern [name:id value ...]))

  (define-syntax-class deal-spec
    #:description "a deal [count from to]"
    (pattern [count:nat from:id to:id]))

  (define-syntax-class var-spec
    #:description "a variable [name starting-value]"
    (pattern [name:id init:expr]))

  ;; One entry of the declaration, wherever it came from.
  ;;   datum:     a zone name, (from . to), an attribute name, (attr . value),
  ;;              or (count from to)
  ;;   stxs:      every piece of source it was found at
  ;;   from-stxs, to-stxs: for moves and deals, where their zones were written
  ;;   origin:    #f if it's in the uses clause, else e.g. "used in turn"
  (struct item (datum stxs from-stxs to-stxs origin))

  ;; Combine items with equal datums, keeping the first one's place and origin.
  (define (merge-items items)
    (for/fold ([acc '()] #:result (reverse acc))
              ([it (in-list items)])
      (define old (findf (λ (o) (equal? (item-datum o) (item-datum it))) acc))
      (if old
          (for/list ([o (in-list acc)])
            (if (eq? o old)
                (item (item-datum o)
                      (append (item-stxs o) (item-stxs it))
                      (append (item-from-stxs o) (item-from-stxs it))
                      (append (item-to-stxs o) (item-to-stxs it))
                      (item-origin o))
                o))
          (cons it acc))))

  ;; check-game says "(in #:uses zones)"; for something found in a body, say
  ;; where instead, e.g. "(used in turn)".
  (define (located msg it)
    (if (and it (item-origin it))
        (regexp-replace #rx"\\(in #:uses [a-z]+\\)" msg (format "(~a)" (item-origin it)))
        msg))

  ;; problems: list of (cons (listof syntax) message), in order.
  ;; One syntax error listing them all, highlighting every syntax listed.
  (define (raise-problems stx game-name problems)
    (define n (length problems))
    (define stxs (append* (map car problems)))
    (raise-syntax-error
     'define-game
     (format "~a has ~a:\n~a"
             game-name
             (if (= n 1) "1 problem" (format "~a problems" n))
             (string-join (for/list ([p (in-list problems)] [k (in-naturals 1)])
                            (format "  ~a. ~a" k (cdr p)))
                          "\n"))
     (if (null? stxs) stx (first stxs))
     #f
     (if (null? stxs) '() (rest stxs)))))

(define-syntax (define-game stx)
  (syntax-parse stx
    #:datum-literals (players deck zones allowed-moves uses turn-limit vars initial-zone
                      setup turn end-when winner)
    [(_ name:id
        (~alt
         (~once (~and players-clause (players lo:nat hi:nat)) #:name "the players clause")
         (~once (deck deck-e:expr) #:name "the deck clause")
         (~once (~and zones-clause (zones z:zone-spec ...+)) #:name "the zones clause")
         (~once (allowed-moves m:move-spec ...) #:name "the allowed-moves clause")
         (~optional (~and uses-clause
                          (uses (~alt (~optional (~seq #:zones (uz:id ...))
                                                 #:name "#:zones in the uses clause")
                                      (~optional (~seq #:moves (um:move-spec ...))
                                                 #:name "#:moves in the uses clause")
                                      (~optional (~seq #:attributes (ua:attr-spec ...))
                                                 #:name "#:attributes in the uses clause")
                                      (~optional (~seq #:deals (ud:deal-spec ...))
                                                 #:name "#:deals in the uses clause"))
                                ...))
                    #:name "the uses clause")
         (~optional (turn-limit limit:exact-positive-integer) #:name "the turn-limit clause")
         (~optional (vars v:var-spec ...) #:name "the vars clause")
         (~optional (initial-zone init:id) #:name "the initial-zone clause")
         (~once (setup (setup-st:id) setup-body ...+) #:name "the setup clause")
         (~once (turn (turn-st:id) turn-body ...+) #:name "the turn clause")
         (~once (end-when (end-st:id) end-body ...+) #:name "the end-when clause")
         (~once (winner (win-st:id) win-body ...+) #:name "the winner clause"))
        ...)

     (define game-name (syntax-e #'name))
     (define zone-ids (syntax->list #'(z.name ...)))
     (define zone-names (map syntax-e zone-ids))
     (define zone-scopes (syntax->datum #'(z.scope ...)))
     (define (zone-list) (string-join (map symbol->string zone-names) ", "))

     ;; -- Definition problems (these stop before check-game) -----------------
     (define problems '())
     (define (problem! stxs fmt . args)
       (set! problems (append problems
                              (list (cons (if (list? stxs) stxs (list stxs))
                                          (apply format fmt args))))))

     (for ([id (in-list zone-ids)] [i (in-naturals)])
       (when (memq (syntax-e id) (take zone-names i))
         (problem! id "zone ~a is declared more than once" (syntax-e id))))

     (for ([id (in-list (append* (map list
                                      (syntax->list #'(m.from ...))
                                      (syntax->list #'(m.to ...)))))])
       (unless (memq (syntax-e id) zone-names)
         (problem! id "zone ~a (in allowed-moves) is not one of the zones: ~a"
                   (syntax-e id) (zone-list))))

     (define lo-n (syntax-e #'lo))
     (define hi-n (syntax-e #'hi))
     (when (< lo-n 1)
       (problem! #'lo "a game needs at least 1 player, not ~a" lo-n))
     (when (< hi-n lo-n)
       (problem! #'players-clause "max players (~a) is less than min players (~a)" hi-n lo-n))

     (define init-name (if (attribute init) (syntax-e #'init) 'deck))
     (define init-stx (if (attribute init) #'init #'zones-clause))
     (define init-scope
       (for/first ([n (in-list zone-names)] [s (in-list zone-scopes)] #:when (eq? n init-name)) s))
     (cond
       [(not init-scope)
        (if (attribute init)
            (problem! init-stx "zone ~a (in initial-zone) is not one of the zones: ~a"
                      init-name (zone-list))
            (problem! init-stx "there is no zone named ~a to hold the cards at the start; add one, or name another zone with an initial-zone clause (zones: ~a)"
                      init-name (zone-list)))]
       [(eq? init-scope 'per-player)
        (problem! init-stx "the initial zone ~a must be shared, not per-player" init-name)])

     (unless (null? problems)
       (raise-problems stx game-name problems))

     ;; -- The uses declaration: the uses clause plus what the bodies show ----
     (define has-clause? (and (attribute uses-clause) #t))

     ;; from the uses clause
     (define uz-ids (or (attribute uz) '()))
     (define um-stxs (or (attribute um) '()))
     (define um-from (or (attribute um.from) '()))
     (define um-to (or (attribute um.to) '()))
     (define ua-names (or (attribute ua.name) '()))
     (define ua-values (or (attribute ua.value) '()))
     (define ud-stxs (or (attribute ud) '()))
     (define ud-counts (or (attribute ud.count) '()))
     (define ud-from (or (attribute ud.from) '()))
     (define ud-to (or (attribute ud.to) '()))

     (define explicit-zones
       (for/list ([id (in-list uz-ids)]) (item (syntax-e id) (list id) '() '() #f)))
     (define explicit-moves
       (for/list ([s (in-list um-stxs)] [f (in-list um-from)] [t (in-list um-to)])
         (item (cons (syntax-e f) (syntax-e t)) (list s) (list f) (list t) #f)))
     (define explicit-attrs
       (for/list ([n (in-list ua-names)]) (item (syntax-e n) (list n) '() '() #f)))
     (define explicit-values
       (append* (for/list ([n (in-list ua-names)] [vs (in-list ua-values)])
                  (for/list ([v (in-list vs)])
                    (item (cons (syntax-e n) (syntax->datum v)) (list v) '() '() #f)))))
     (define explicit-deals
       (for/list ([s (in-list ud-stxs)] [c (in-list ud-counts)] [f (in-list ud-from)] [t (in-list ud-to)])
         (item (list (syntax-e c) (syntax-e f) (syntax-e t)) (list s) (list f) (list t) #f)))

     ;; from the bodies
     (define seen
       (infer-uses (list (cons "used in setup" #'(setup-body ...))
                         (cons "used in turn" #'(turn-body ...))
                         (cons "used in end-when" #'(end-body ...))
                         (cons "used in winner" #'(win-body ...)))
                   (hash 'move #'move 'draw #'draw 'deal #'deal 'shuffle #'shuffle
                         'zone #'zone 'card-ref #'card-ref 'values-of #'values-of
                         'group-by #'group-by 'equal? #'equal? 'eq? #'eq? 'eqv? #'eqv?)))
     (define inferred-zones
       (for/list ([z (in-list (found-zones seen))])
         (item (first z) (list (second z)) '() '() (third z))))
     (define inferred-moves
       (for/list ([m (in-list (found-moves seen))])
         (item (cons (first m) (second m)) (list (third m)) (list (fourth m)) (list (fifth m))
               (sixth m))))
     (define inferred-deals
       (for/list ([d (in-list (found-deals seen))])
         (item (list (first d) (second d) (third d)) (list (fourth d)) (list (fifth d))
               (list (sixth d)) (seventh d))))
     (define inferred-attrs
       (for/list ([a (in-list (found-attributes seen))])
         (item (first a) (list (second a)) '() '() (third a))))
     (define inferred-values
       (for/list ([v (in-list (found-values seen))])
         (item (cons (first v) (second v)) (list (third v)) '() '() (fourth v))))

     ;; merged. Explicit #:deals replace the deals found; those still count as moves.
     (define explicit-deals? (and (attribute ud) #t))
     (define deal-items (if explicit-deals? explicit-deals inferred-deals))
     (define uncounted-deal-moves
       (if explicit-deals?
           (for/list ([d (in-list inferred-deals)])
             (item (cons (second (item-datum d)) (third (item-datum d)))
                   (item-stxs d) (item-from-stxs d) (item-to-stxs d) (item-origin d)))
           '()))
     (define zone-items (merge-items (append explicit-zones inferred-zones)))
     (define move-items (merge-items (append explicit-moves inferred-moves uncounted-deal-moves)))
     (define attr-items (merge-items (append explicit-attrs inferred-attrs)))
     (define value-items (merge-items (append explicit-values inferred-values)))
     (define (values-for a)
       (filter (λ (v) (eq? (car (item-datum v)) (item-datum a))) value-items))

     (define uses-zones (map item-datum zone-items))
     (define uses-moves (map item-datum move-items))
     (define uses-attributes
       (for/list ([a (in-list attr-items)])
         (cons (item-datum a) (map (λ (v) (cdr (item-datum v))) (values-for a)))))
     (define uses-deals (map item-datum deal-items))
     (define has-uses?
       (or has-clause? (pair? zone-items) (pair? move-items) (pair? attr-items) (pair? deal-items)))

     ;; a static-problem's subject -> (values syntax-to-highlight item-or-#f)
     (define (subject-source s)
       (define i (and (> (length s) 1) (second s)))
       (define side (and (> (length s) 2) (third s)))
       (define (side-stxs it)
         (case side
           [(from) (item-from-stxs it)]
           [(to) (item-to-stxs it)]
           [else (item-stxs it)]))
       (case (first s)
         [(zones) (let ([it (list-ref zone-items i)]) (values (item-stxs it) it))]
         [(moves) (let ([it (list-ref move-items i)]) (values (side-stxs it) it))]
         [(attributes) (let ([it (list-ref attr-items i)]) (values (item-stxs it) it))]
         [(values) (let ([it (list-ref (values-for (list-ref attr-items i)) side)])
                     (values (item-stxs it) it))]
         [(deals) (let ([it (list-ref deal-items i)]) (values (side-stxs it) it))]
         [(deal-total) (values (append-map item-stxs deal-items) #f)]
         [else (values (list stx) #f)]))

     ;; for an unknown-zone problem in a move or deal: the zone on that side
     (define (side-zone s)
       (define d (item-datum (if (eq? (first s) 'moves)
                                 (list-ref move-items (second s))
                                 (list-ref deal-items (second s)))))
       (if (eq? (first s) 'moves)
           (if (eq? (third s) 'from) (car d) (cdr d))
           (if (eq? (third s) 'from) (second d) (third d))))

     ;; -- check-game, now, if the deck is known while compiling ------------
     (define static
       (and (identifier? #'deck-e)
            (let ([v (syntax-local-value #'deck-e (λ () #f))])
              (and (static-deck? v) v))))

     (when (and static has-uses?)
       (let ([def (with-handlers ([exn:card-game?
                                   (λ (e) (raise-syntax-error 'define-game (exn-message e) stx))])
                    (make-game-def game-name (static-deck-value static) lo-n hi-n
                                   (map make-zone zone-names (syntax->datum #'(z.vis ...)) zone-scopes)
                                   (map cons (syntax->datum #'(m.from ...)) (syntax->datum #'(m.to ...)))
                                   #:initial-zone init-name
                                   #:turn-limit (if (attribute limit) (syntax-e #'limit) 50)
                                   #:uses (make-uses #:zones uses-zones
                                                     #:moves uses-moves
                                                     #:attributes uses-attributes
                                                     #:deals uses-deals)))])
         (with-handlers ([exn:card-game:static?
                          (λ (e)
                            (define ps (exn:card-game:static-problems e))
                            ;; zones reported as unknown on their own
                            (define reported
                              (for/list ([p (in-list ps)]
                                         #:when (eq? 'zones (first (static-problem-subject p))))
                                (item-datum (list-ref zone-items (second (static-problem-subject p))))))
                            ;; a move or deal into an already-reported zone adds nothing new
                            (define kept
                              (for/list ([p (in-list ps)]
                                         #:unless (let ([s (static-problem-subject p)])
                                                    (and (eq? (static-problem-kind p) 'unknown-zone)
                                                         (memq (first s) '(moves deals))
                                                         (memq (side-zone s) reported))))
                                p))
                            (raise-problems
                             stx game-name
                             (for/list ([p (in-list kept)])
                               (define-values (stxs it) (subject-source (static-problem-subject p)))
                               (cons stxs (located (static-problem-message p) it)))))])
           (check-game def))))

     ;; -- The definition ---------------------------------------------------
     (with-syntax ([init-e (datum->syntax #'name init-name)]
                   [limit-e (if (attribute limit) #'limit #'50)]
                   [uses-e (if has-uses?
                               #`(make-uses #:zones '#,uses-zones
                                            #:moves '#,uses-moves
                                            #:attributes '#,uses-attributes
                                            #:deals '#,uses-deals)
                               #'#f)])
       #'(define name
           (game (make-game-def 'name deck-e lo hi
                                (list (make-zone 'z.name 'z.vis 'z.scope) ...)
                                '((m.from . m.to) ...)
                                #:initial-zone 'init-e
                                #:turn-limit limit-e
                                #:vars (~? (list (cons 'v.name v.init) ...) '())
                                #:uses uses-e)
                 (λ (setup-st) setup-body ...)
                 (λ (turn-st) turn-body ...)
                 (λ (end-st) end-body ...)
                 (λ (win-st) win-body ...))))]))
