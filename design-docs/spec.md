# Card Game DSL — Spec

## 1. Core of the language
Keywords:
  game, zones, setup, turn, endCondition, winner,
  move ... from ... to ..., choose ... from ..., if, while, define

  game: name of game
  deck-type: type of deck
    default 
      deck-type standard52:
      attributes:
        suits: hearts, diamonds, clubs, spades
        value: 2..10, J, Q, K, A
        contains: suits x values
  attributes: attributes of cards in deck
  contains: enumerates cards per attribute and computes total cards in deck
  state: game-specific state
  players: min n, max m
  zones: list of possible card zones with visibility of cards in zone.
  allowed moves: possible moves between zones
  setup: initial actions take before turn loop.
  turn: one iteration of game loop
  endCondition: condition that is met to exit get game loop
  turnLimit: default 50, a game can override it
  winner: determined by game rules
  move (card) from (zone a) to (zone b)
  choose (target a) from (target b)
  my: current player
  others: all other players
  if
  while
  define

Built-ins:
 shuffle(deck): random reordering of zone
 deal(number, deck, hand): move n cards from deck to each players hands 
 cards-in(zone): list of cards in zone
 count(list): number
 top-of(zone): return top cards of zone
 where: filters a list of cards by condition
 group-by(attribute, cards): returns group of cards by attribute
 draw(n, deck, player): move n cards top-of(deck) to player.hand
 next-player(): get player who goes next
 skip-next(): the next player loses their turn
 reverse-order(): flip direction of play
 values-of(attribute, cards): list of values of card in hand
 names-of(attribute, cards): list of names of cards in hand

 ## 2. Example games
game: GoFish
  players: min 2, max 6
  deck-type: standard52
  zones: deck (hidden), hand (owner), pairs (public)
  allowed moves: deck -> hand, hand -> hand, hand -> pairs

  define pairs-in(cards):
    groups of group-by(rank, cards) with count >= 2

  setup:
    shuffle(deck)
    deal(7, deck, hand)

  turn:
    if count(cards-in(my.hand)) == 0 and count(cards-in(deck)) > 0:
      draw(1, deck, my)
    go_again = true
    while go_again and count(cards-in(my.hand)) > 0:
      targets = others where count(cards-in(player.hand)) > 0
      if count(targets) == 0:
        if count(cards-in(deck)) > 0:
          draw(1, deck, my)
        go_again = false
      else:
        target = choose player from targets
        rank   = choose rank from values-of(rank, cards-in(my.hand))
        asked  = cards-in(target.hand) where card.rank == rank
        if count(asked) > 0:
          move asked from target.hand to my.hand
        else:
          if count(cards-in(deck)) > 0:
            draw(1, deck, my)
          go_again = false
      move pairs-in(cards-in(my.hand)) from my.hand to my.pairs

  endCondition: count(cards-in(deck)) == 0 and all hands are empty, or turnLimit reached
  winner: player with the most cards in pairs (ties: shared win)

Simplified Uno with no house rules
game: Simplified Uno
  players: min 2, max 10
  deck-type: uno
  zones: deck (hidden), discard (public), hand (owner),
  allowed moves: deck -> hand, hand -> discard, discard -> deck, deck -> discard
  state:
    current_color: color

  deck-type uno:
    attributes:
      color: red, green, blue, yellow, black
      value: 0..9, skip, reverse, draw2, wild, wild4
    contains: 
      for color: 
        1 x value 0
        2 x 1..9, skip, reverse, draw2
      4 x (black, wild)
      4 x (black, wild4)
      108 cards (computed)

  define playable(card):
    card.color == current_color
    or card.value == top-of(discard).value
    or card.color == black
  
  define apply_effect(card):
    if card.value == skip: skip-next()
    if card.value == reverse: reverse-order()
    if card.value == draw2: 
      draw_with_refill(n, deck, player)
      skip-next()
    
    if card.color == black: 
      current_color = choose color from red, yellow, green, blue
      if card.value == wild4:
        draw_with_refill(n, deck, player)
        skip-next()
    else:
      current_color = card.color
  
  draw_with_refill(n, deck, player):
    if count(cards-in(deck)) < n:
      move cards-in(discard) where card != top-of(discard) from discard to deck
      shuffle(deck)
    move n cards top-of(deck) to player.hand

  setup:
    shuffle(deck)
    deal(7, deck, hand)
    move top-of(deck) from deck to discard
    current_color = top-of(discard).color
    if current_color == black:
      current_color = choose color from red, yellow, green, blue
  turn:
    options = cards-in(my.hand) where playable(card)
    if count(options) > 0:
      card = choose card from options
      move card from my.hand to discard
      apply_effect(card)
    else:
      draw_with_refill(1, deck, my)

  endCondition: a player has an empty hand, or turnLimit reached
  winner: player with fewest cards in hand


## 3. Rules every game must obey
- Cards are never created or destroyed (conservation)
- Each game declares which zone-to-zone moves are allowed
- A choose must always have at least one option
- The game must always end

## 4. Errors
Static (caught before running), each with a broken example:
  - unknown zone name
  - unknown attribute value
  - unknown attribute name
  - undefined name
  - move not allowed by the game's movement rules
  - cards dealt x max players > deck size
Dynamic (caught while running):
  - move card from an empty zone
  - choose with no options