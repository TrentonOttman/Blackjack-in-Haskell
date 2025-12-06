# CS503 Final Project | Blackjack Written in Haskell
* CS503 Section 001 - Trenton Ottman
* This file contains README, Test Plan, and Tests Results

## README

### Description
This project is a simple command line Blackjack game written in Haskell for CS503 Fall 2025. 
The implementation features a betting system, a reliable deck, proper ace handling, and shuffling.
No external dependencies are required. This is a pure Haskell implementation.

### Required Software and Compilation Instructions
* GHC 8.0 or later (I used GHCup https://www.haskell.org/ghcup/)

#### Main Blackjack Game
* Compile: `ghc -o blackjack blackjack.hs`
* Run: `./blackjack`

#### Test Code
* Run: `ghci blackjackTests.hs`
* Execute: `runAllTests`

### Organization of Code
* blackjack.hs contains all of the code necessary for the main game. The file begins with some key data structures (suit, rank, card, deck). Next randomness is implemented. This is important for shuffling the deck. Then, there are the functions for scoring hands. Next, there are card dealing functions for the player and dealer. At this point I decided to add betting so scoring and betting functions were implemented. playRound is the main game loop and involves the higher level logic of the blackjack game. Lastly, there are the playAgain, seed, and main function to handle the beginning of a round/game.
* blackjackTests.hs contains all of the test code I ran to test my game.
* testResults.txt contains the terminal output of running blackjackTests.hs
* README.md contains relevant information

## Test Plan
My methodology for testing the blackjack game was to think of each feature and create multiple test cases to confirm to functionality. Some key features I looked into were as follows:
* Deck (specifically card uniqueness)
* Shuffle
* Seeds
* Card and hand value
* Blackjack detection
* Bust detection
* Hand value comparisons
* Betting and payouts
* Dealer logic
* General edge cases

## Test Results
Test code can be found in blackjackTests.hs and full test results can be found in testResults.txt

RESULTS: 110/110 tests passed

## README Continued

### Gameplay
* Standard Blackjack rules
* Dealer hits when hand value < 17, stands when hand value is >= 17
* Betting, natural blackjacks pay 1.5x
* Natural blackjacks beats 3 card 21
* Expected ace handling (1 or 11 to prevent busting)
* Busts are automatically detected
* Ties are automatically detected and pushed

### Deck Management
* Random seed generated with a linear congruential generator with Borland C/C++ parameters
* Fisher-Yates shuffle algorithm
* Deck carries over between rounds (this was made with the intention to allow for card counting, though it is hard with only 1 deck)
* Automatic deck reshuffle when a round begins with fewer than 18 cards in the deck

### Input Validation
* Safe parsing of bets and seeds
* Retry prompts for incorrectly entered values

### Implementation Decisions
* $100 of starting money
* Automatically recieve another $100 if you loss all of the money
* Hand values are displayed when available

### Known Limitations
* Single player game
* No splitting
* No doubling down
* No insurance
* No surrender
* Decimal points are always rounded down when a natural blackjack pays out 1.5x
* Single deck

### Potential Enhancements
* Multiple decks
* Win/loss statistics
* Save/load game
* Multiplayer
* Splitting pairs
* Doubling down
* Insurance bets
