#lang racket
;; infer-uses: what a game's code uses, read from its source while compiling.
;;
;; define-game passes the setup, turn, end-when and winner bodies, unexpanded.
;; This scans them for:
;;   (zone _ 'name ...)              the zone `name`
;;   (shuffle _ z)                   the zone z
;;   (move _ _ from to)              the move from -> to, unless from and to
;;                                   are written identically (a reorder).
;;                                   Zones with the same name are still a
;;                                   move: hand -> hand between two players.
;;   (draw _ n from who ['zone])     the move from -> hand (or that zone)
;;   (deal _ 7 from 'zone)           a deal of 7 from -> zone (a computed
;;                                   count gives just the move)
;;   (card-ref _ 'attr), (values-of 'attr _), (group-by 'attr _)
;;                                   the attribute `attr`
;;   (equal? (card-ref _ 'attr) 'value), either order, also eq?/eqv?
;;                                   the value `value` of `attr`
;; where a zone (from, to, z) is either a (zone _ 'name ...) form or a name
;; bound to one with define or let, e.g. (define my-hand (zone st 'hand me)).
;; A name bound to two different zones anywhere in the bodies is ignored.
;;
;; Calls are recognised by binding (free-identifier=?), not just by name.
;; Helper functions defined outside the bodies, and zones computed at run time,
;; aren't seen; the runtime still catches what they use while the game runs.
;;
;; This module is used at compile time (define-game requires it for-syntax),
;; so a Rhombus macro could use it the same way.

(provide infer-uses (struct-out found))

;; Each list is in the order things appear in the bodies; `origin` is a string
;; like "used in turn".
;;   zones:      (list name name-stx origin)
;;   moves:      (list from to form-stx from-stx to-stx origin)
;;   deals:      (list count from to form-stx from-stx to-stx origin)
;;   attributes: (list name name-stx origin)
;;   values:     (list attribute value value-stx origin)
(struct found (zones moves deals attributes values) #:transparent)

;; bodies: list of (cons origin syntax)
;; ids:    hash from symbol (move draw deal shuffle zone card-ref values-of
;;         group-by equal? eq? eqv?) to the identifier with the runtime's binding
(define (infer-uses bodies ids)
  ;; is s a call to the function `key`?
  (define (is? s key)
    (define cs (children s))
    (and (pair? cs)
         (identifier? (car cs))
         (free-identifier=? (car cs) (hash-ref ids key))))

  ;; (zone e 'name ...) -> the identifier `name`, or #f
  (define (zone-form-name s)
    (and (is? s 'zone)
         (let ([cs (children s)])
           (and (>= (length cs) 3) (quoted-id (third cs))))))

  ;; every node, tagged with its body's origin
  (define tagged
    (append* (for/list ([b (in-list bodies)])
               (map (λ (n) (cons (car b) n)) (nodes (cdr b))))))

  ;; names bound to zone forms: symbol -> list of zone names
  (define bound (make-hasheq))
  (for ([t (in-list tagged)])
    (define cs (children (cdr t)))
    (define-values (id e)
      (cond
        [(and (= (length cs) 3) (identifier? (first cs)) (eq? (syntax-e (first cs)) 'define)
              (identifier? (second cs)))
         (values (second cs) (third cs))]
        [(and (= (length cs) 2) (identifier? (first cs)))
         (values (first cs) (second cs))]
        [else (values #f #f)]))
    (define z (and id (zone-form-name e)))
    (when z
      (hash-update! bound (syntax-e id)
                    (λ (names) (remove-duplicates (cons (syntax-e z) names)))
                    '())))

  ;; a zone expression -> (cons name stx-to-highlight), or #f
  (define (resolve e)
    (cond
      [(zone-form-name e) => (λ (id) (cons (syntax-e id) id))]
      [(identifier? e)
       (let ([names (hash-ref bound (syntax-e e) '())])
         (and (= (length names) 1) (cons (car names) e)))]
      [else #f]))

  (define zones
    (append*
     (for/list ([t (in-list tagged)])
       (define n (cdr t))
       (define cs (children n))
       (cond
         [(zone-form-name n) => (λ (id) (list (list (syntax-e id) id (car t))))]
         [(and (is? n 'shuffle) (= (length cs) 3) (resolve (third cs)))
          => (λ (z) (list (list (car z) (cdr z) (car t))))]
         [else '()]))))

  (define (move-of t)
    (define n (cdr t))
    (define cs (children n))
    (define origin (car t))
    ;; A move between two zones with the same name (one player's hand to
    ;; another's) is a real move and is recorded.
    (define (move from to)
      (and from to
           (list (car from) (car to) n (cdr from) (cdr to) origin)))
    (cond
      ;; (move _ _ z z), the same zone written twice, is a reorder: no entry
      [(and (is? n 'move) (= (length cs) 5)
            (not (equal? (syntax->datum (fourth cs)) (syntax->datum (fifth cs)))))
       (move (resolve (fourth cs)) (resolve (fifth cs)))]
      [(and (is? n 'draw) (memv (length cs) '(5 6)))
       (move (resolve (fourth cs))
             (if (= (length cs) 6)
                 (let ([id (quoted-id (sixth cs))]) (and id (cons (syntax-e id) id)))
                 (cons 'hand n)))]
      [(and (is? n 'deal) (= (length cs) 5)
            (not (exact-nonnegative-integer? (syntax-e (third cs)))))
       (move (resolve (fourth cs))
             (let ([id (quoted-id (fifth cs))]) (and id (cons (syntax-e id) id))))]
      [else #f]))

  (define (deal-of t)
    (define n (cdr t))
    (define cs (children n))
    (and (is? n 'deal) (= (length cs) 5)
         (exact-nonnegative-integer? (syntax-e (third cs)))
         (let ([from (resolve (fourth cs))]
               [to (quoted-id (fifth cs))])
           (and from to
                (list (syntax-e (third cs)) (car from) (syntax-e to) n (cdr from) to (car t))))))

  ;; (card-ref _ 'attr) -> the identifier attr, or #f
  (define (card-ref-attr s)
    (and (is? s 'card-ref)
         (let ([cs (children s)])
           (and (= (length cs) 3) (quoted-id (third cs))))))

  (define (attribute-of t)
    (define n (cdr t))
    (define cs (children n))
    (define id
      (cond
        [(card-ref-attr n)]
        [(and (or (is? n 'values-of) (is? n 'group-by)) (= (length cs) 3))
         (quoted-id (second cs))]
        [else #f]))
    (and id (list (syntax-e id) id (car t))))

  (define (value-of t)
    (define n (cdr t))
    (define cs (children n))
    (and (or (is? n 'equal?) (is? n 'eq?) (is? n 'eqv?))
         (= (length cs) 3)
         (let* ([left-attr (card-ref-attr (second cs))]
                [attr (or left-attr (card-ref-attr (third cs)))]
                [lit (literal (if left-attr (third cs) (second cs)))])
           (and attr lit (list (syntax-e attr) (car lit) (cdr lit) (car t))))))

  (found zones
         (filter-map move-of tagged)
         (filter-map deal-of tagged)
         (filter-map attribute-of tagged)
         (filter-map value-of tagged)))

;; ---------------------------------------------------------------------------
;; Walking syntax

;; the elements of a syntax list (or the proper part of an improper one)
(define (children s)
  (let loop ([e (syntax-e s)])
    (cond
      [(pair? e) (cons (car e) (loop (cdr e)))]
      [(syntax? e) (loop (syntax-e e))]
      [else '()])))

;; s and everything inside it, except the inside of quoted data
(define (nodes s)
  (define cs (children s))
  (cons s
        (if (and (pair? cs) (identifier? (car cs))
                 (memq (syntax-e (car cs)) '(quote quasiquote quote-syntax syntax)))
            '()
            (append-map nodes cs))))

;; 'x -> the identifier x, or #f
(define (quoted-id s)
  (define cs (children s))
  (and (= (length cs) 2)
       (identifier? (first cs))
       (eq? (syntax-e (first cs)) 'quote)
       (identifier? (second cs))
       (second cs)))

;; a literal -> (cons datum stx), or #f. 'x, 'K, 7, "s", #t ...
(define (literal s)
  (define cs (children s))
  (cond
    [(and (= (length cs) 2) (identifier? (first cs)) (eq? (syntax-e (first cs)) 'quote))
     (cons (syntax->datum (second cs)) (second cs))]
    [(let ([d (syntax-e s)]) (or (number? d) (string? d) (boolean? d) (char? d)))
     (cons (syntax-e s) s)]
    [else #f]))
