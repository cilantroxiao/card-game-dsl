## Domain

Turn based card games like Poker, Go Fish, Uno, or even Exploding Kittens.

## Data

- Cards and what their attributes are  
  - This could include a suit and number for standard playing cards.  
  - This could also include cards that have powers like the Reverse card in Uno, or the Exploding Kitten card in Exploding Kittens  
- State space of card  
  - Discrete position like in the deck, in owner’s hand, in the discard pile, or on the table  
- Card ownership  
- Visibility of card  
  - Visible to everyone, its owner, or no one  
- Players and their turn order  
- Game state  
  - score—for example in Poker this could be chip count per individual and in the pot. Or in Go Fish this could be the number of pairs made. 

## Operations

- Card operations:  
  - Move a card between state spaces  
    - Discard a card  
    - Play a card  
    - Draw a card  
    - Shuffle a card  
  - Compare card ranks  
- Individual turns per players  
  - Eg. end your turn  
- Win / Lose

## Semantic Properties

Core concept: all cards that start as part of the game also end as part of the game. Cards can change state spaces, visibility, and ownership but a new one can never be created and an existing one cannot be eliminated. Additionally, turns have a defined structure of operations.

Win conditions must actually be reachable, and they are achieved when cards exist in a certain combination of state spaces / ownership, like having the highest pair in poker at the end of the round in your hand. Similarly to win conditions, games must always end. Players must always have a possible operation on their turn, even if that is only ending their turn. The deck must also contain enough cards to support a number of players. These must be a fixed set.

Static errors could catch state spaces that do not exist, card suits and ranks that do not exist, card count violation depending on number of player. These would be caught when the program is compiled because they violate the “types” and “rules” of the card game.

A dynamic error could be an example could be a player trying to draw from an empty deck, which would be caught when it occurs.

## Human-factors

Poker uses notation for different hand combinations. As for other human factor considerations, I am not sure.

a sample program could could perhaps illustrate a loop where:  
	while (win \== false):  
		turn:   
			Draw 1 card  
			play card c in hand if c.suit \== clubs  
			Else discard 1 card  
		If hand is empty:  
			Win

I need to flesh out a stronger example.