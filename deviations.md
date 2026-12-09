### Deviations

- “Win conditions must actually be reachable" and "games must always end". I quickly found that these did not always hold, depending on the game. For Go Fish, players can ask unoptimally and in Uno, you can cycle through reshuffles of the discard pile back into the deck. Thus, I did not prove game termination and added a default turn limit of 50 turns, with the most \# of pairs winning in Go Fish and the fewest cards winning in Uno at that limit.   
- I kept the core and syntax in Racket with `define-game` form as the surface syntax. It’s less readable but Racket macros let games be checked at compile time.  
- “Players must always have a possible operation”. This is not proven statically. Each game handles player options in their game rules.  
- “Score” was not implemented as a game state, but it’s computed from zones such as cards in pairs for Go Fish or cards in hand for Uno.  
- “Card powers” were not added as properties, but rather their effects are handled by game rules.   
- Human Factors. The main human-factors feature is that players are only shown legal options and only what they're allowed to see. Also, games like Go Fish use domain-specific terms like suits.

### Added

- Allowed moves per game. The original proposal had games declare zones where cards could exist, but each game also declares which zone-to-zone moves are legal and checks any move against it at compile time and runtime.  
- Defining decks. Decks are defined with cards per attribute. Some such as Uno and standard52 are built in, and their card count is calculated rather than set.  
- Static checks: unknown zones, unknown card attributes, unknown card values, moves not in allowed moves, deal \> deck size, syntax errors.  
- Dynamic checks: no options, drawing from empty zone, card not in zone, not a legal option, undeclared move use.

### Unexplored

- I did not end up implementing Exploding Kittens or Poker because Exploding Kittens had cards that complicate card visibility and turn order. Poker requires chips, betting, and hand rankings as whole new game features to account for.  
- Z3/Lean. No solver was used to enforce checks.  
- Win conditions. When designing a game, it is not checked if it is actually “winnable”. I just guarantee game termination.  
- Frontend. There's no graphical interface, and `define-game` doesn't generate a player program automatically.