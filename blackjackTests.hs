-- Test Suite
-- Run with: ghci blackjackTests.hs
-- Then execute: runAllTests

import Data.List (nub, sort)

data Suit = Hearts | Diamonds | Clubs | Spades deriving (Show, Eq, Ord)

data Rank = Ace | Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King
  deriving (Enum, Eq, Show, Ord)

data Card = Card Rank Suit deriving (Eq, Ord)

instance Show Card where
  show (Card rank suit) = show rank ++ " of " ++ show suit

type Hand = [Card]

type Seed = Integer

type Money = Int

createDeck :: [Card]
createDeck = [Card rank suit | rank <- [Ace .. King], suit <- [Hearts, Diamonds, Clubs, Spades]]

createRand :: Seed -> (Integer, Seed)
createRand seed = (randomNumber, nextSeed)
  where
    a = 22695477
    c = 1
    m = 2 ^ 31
    nextSeed = ((seed * a) + c) `mod` m
    randomNumber = nextSeed

randInRange :: Seed -> Integer -> (Integer, Seed)
randInRange seed n = (result `mod` n, nextSeed)
  where
    (result, nextSeed) = createRand seed

swapElements :: [a] -> Int -> Int -> [a]
swapElements list a b =
  zipWith replace [0 ..] list
  where
    elemA = list !! a
    elemB = list !! b
    replace x y
      | x == a = elemB
      | x == b = elemA
      | otherwise = y

shuffleDeck :: Seed -> [Card] -> ([Card], Seed)
shuffleDeck seed deck = shuffle seed deck (length deck)
  where
    shuffle s d 0 = (d, s)
    shuffle s d i = shuffle newSeed newDeck (i - 1)
      where
        (randomNum, newSeed) = randInRange s (toInteger i)
        newDeck = swapElements d (fromInteger randomNum) (i - 1)

cardValue :: Card -> Int
cardValue (Card rank _) = case rank of
  Ace -> 11
  Two -> 2
  Three -> 3
  Four -> 4
  Five -> 5
  Six -> 6
  Seven -> 7
  Eight -> 8
  Nine -> 9
  Ten -> 10
  Jack -> 10
  Queen -> 10
  King -> 10

handValue :: Hand -> Int
handValue hand = accountForAces total numAces
  where
    total = sum (map cardValue hand)
    numAces = length (filter isAce hand)
    isAce (Card rank _) = rank == Ace

    accountForAces t 0 = t
    accountForAces t aces
      | t > 21 = accountForAces (t - 10) (aces - 1)
      | otherwise = t

isBlackjack :: Hand -> Bool
isBlackjack hand = length hand == 2 && handValue hand == 21

showHand :: Hand -> String
showHand [] = ""
showHand [card] = show card
showHand (card : rest) = show card ++ ", " ++ showHand rest

dealStart :: [Card] -> (Hand, Hand, [Card])
dealStart deck = (playerHand, dealerHand, restOfDeck)
  where
    playerHand = [deck !! 0, deck !! 2]
    dealerHand = [deck !! 1, deck !! 3]
    restOfDeck = drop 4 deck

data GameResult = PlayerWin | DealerWin | Tie deriving (Eq, Show)

determineWinnerPure :: Hand -> Hand -> GameResult
determineWinnerPure playerHand dealerHand
  | handValue playerHand > 21 = DealerWin
  | handValue dealerHand > 21 = PlayerWin
  | handValue playerHand > handValue dealerHand = PlayerWin
  | handValue playerHand < handValue dealerHand = DealerWin
  | otherwise = Tie

calculateMoney :: Money -> Int -> GameResult -> Bool -> Money
calculateMoney money bet result playerBlackjack
  | result == PlayerWin && playerBlackjack = money + (bet * 3 `div` 2)
  | result == PlayerWin = money + bet
  | result == DealerWin = money - bet
  | otherwise = money

data TestResult = Pass | Fail String deriving (Eq)

instance Show TestResult where
  show Pass = "✓ PASS"
  show (Fail msg) = "✗ FAIL: " ++ msg

runTest :: String -> Bool -> String -> TestResult
runTest name condition failMsg
  | condition = Pass
  | otherwise = Fail (name ++ ": " ++ failMsg)

testDeckSize :: TestResult
testDeckSize = runTest "Deck Size" (length createDeck == 52) "Deck should have 52 cards"

testDeckUnique :: TestResult
testDeckUnique = runTest "Deck Uniqueness" (length (nub createDeck) == 52) "All cards should be unique"

testDeckComposition :: TestResult
testDeckComposition = runTest "Deck Composition" condition "Should have 13 of each suit"
  where
    deck = createDeck
    countSuit suit = length [c | c@(Card _ s) <- deck, s == suit]
    condition = all (== 13) [countSuit Hearts, countSuit Diamonds, countSuit Clubs, countSuit Spades]

testShufflePreservesSize :: TestResult
testShufflePreservesSize = runTest "Shuffle Preserves Size" condition "Shuffled deck should have 52 cards"
  where
    (shuffled, _) = shuffleDeck 12345 createDeck
    condition = length shuffled == 52

testShufflePreservesCards :: TestResult
testShufflePreservesCards = runTest "Shuffle Preserves Cards" condition "Shuffled deck should contain same cards"
  where
    (shuffled, _) = shuffleDeck 12345 createDeck
    condition = sort shuffled == sort createDeck

testShuffleChangesOrder :: TestResult
testShuffleChangesOrder = runTest "Shuffle Changes Order" condition "Shuffled deck should have different order"
  where
    (shuffled, _) = shuffleDeck 12345 createDeck
    condition = shuffled /= createDeck

testDifferentSeedsDifferentShuffle :: TestResult
testDifferentSeedsDifferentShuffle = runTest "Different Seeds" condition "Different seeds produce different shuffles"
  where
    (shuffled1, _) = shuffleDeck 100 createDeck
    (shuffled2, _) = shuffleDeck 999 createDeck
    condition = shuffled1 /= shuffled2

testSameSeedSameShuffle :: TestResult
testSameSeedSameShuffle = runTest "Same Seed" condition "Same seed produces same shuffle"
  where
    (shuffled1, _) = shuffleDeck 42 createDeck
    (shuffled2, _) = shuffleDeck 42 createDeck
    condition = shuffled1 == shuffled2

testBasicHandValue :: TestResult
testBasicHandValue = runTest "Basic Hand Value" condition "Two + Three = 5"
  where
    hand = [Card Two Hearts, Card Three Diamonds]
    condition = handValue hand == 5

testFaceCardValue :: TestResult
testFaceCardValue = runTest "Face Card Value" condition "King + Queen = 20"
  where
    hand = [Card King Hearts, Card Queen Diamonds]
    condition = handValue hand == 20

testAceAs11 :: TestResult
testAceAs11 = runTest "Ace as 11" condition "Ace + Five = 16"
  where
    hand = [Card Ace Hearts, Card Five Diamonds]
    condition = handValue hand == 16

testAceAs1 :: TestResult
testAceAs1 = runTest "Ace as 1" condition "Ace + King + Five = 16 (not 26)"
  where
    hand = [Card Ace Hearts, Card King Diamonds, Card Five Clubs]
    condition = handValue hand == 16

testMultipleAces :: TestResult
testMultipleAces = runTest "Multiple Aces" condition "Ace + Ace + Nine = 21"
  where
    hand = [Card Ace Hearts, Card Ace Diamonds, Card Nine Clubs]
    condition = handValue hand == 21

testMultipleAcesAdjustment :: TestResult
testMultipleAcesAdjustment = runTest "Multiple Aces Adjustment" condition "Ace + Ace + Ace + Eight = 21"
  where
    hand = [Card Ace Hearts, Card Ace Diamonds, Card Ace Clubs, Card Eight Spades]
    condition = handValue hand == 21

testBustHand :: TestResult
testBustHand = runTest "Bust Hand" condition "King + Queen + Five = 25"
  where
    hand = [Card King Hearts, Card Queen Diamonds, Card Five Clubs]
    condition = handValue hand == 25

testNaturalBlackjack :: TestResult
testNaturalBlackjack = runTest "Natural Blackjack" condition "Ace + King = Blackjack"
  where
    hand = [Card Ace Hearts, Card King Diamonds]
    condition = isBlackjack hand

testNaturalBlackjackAceTen :: TestResult
testNaturalBlackjackAceTen = runTest "Blackjack Ace+Ten" condition "Ace + Ten = Blackjack"
  where
    hand = [Card Ace Hearts, Card Ten Diamonds]
    condition = isBlackjack hand

testNotBlackjackThreeCards :: TestResult
testNotBlackjackThreeCards = runTest "Not Blackjack (3 cards)" condition "Seven + Seven + Seven != Blackjack"
  where
    hand = [Card Seven Hearts, Card Seven Diamonds, Card Seven Clubs]
    condition = not (isBlackjack hand)

testNotBlackjackLessThan21 :: TestResult
testNotBlackjackLessThan21 = runTest "Not Blackjack (<21)" condition "Ten + Nine != Blackjack"
  where
    hand = [Card Ten Hearts, Card Nine Diamonds]
    condition = not (isBlackjack hand)

testAceValue :: TestResult
testAceValue = runTest "Ace Value" (cardValue (Card Ace Hearts) == 11) "Ace should be 11"

testNumberCardValue :: TestResult
testNumberCardValue = runTest "Number Card" (cardValue (Card Seven Hearts) == 7) "Seven should be 7"

testJackValue :: TestResult
testJackValue = runTest "Jack Value" (cardValue (Card Jack Hearts) == 10) "Jack should be 10"

testQueenValue :: TestResult
testQueenValue = runTest "Queen Value" (cardValue (Card Queen Hearts) == 10) "Queen should be 10"

testKingValue :: TestResult
testKingValue = runTest "King Value" (cardValue (Card King Hearts) == 10) "King should be 10"

testPlayerBust :: TestResult
testPlayerBust = runTest "Player Bust Detection" condition "Player with 22 should lose"
  where
    playerHand = [Card King Hearts, Card Queen Diamonds, Card Two Clubs]
    dealerHand = [Card Seven Hearts, Card Ten Diamonds]
    result = determineWinnerPure playerHand dealerHand
    condition = result == DealerWin && handValue playerHand == 22

testDealerBust :: TestResult
testDealerBust = runTest "Dealer Bust Detection" condition "Dealer with 23 should lose"
  where
    playerHand = [Card Seven Hearts, Card Ten Diamonds]
    dealerHand = [Card King Hearts, Card Queen Diamonds, Card Three Clubs]
    result = determineWinnerPure playerHand dealerHand
    condition = result == PlayerWin && handValue dealerHand == 23

testBothUnder21 :: TestResult
testBothUnder21 = runTest "Both Under 21" condition "No bust when both under 21"
  where
    playerHand = [Card Nine Hearts, Card Ten Diamonds]
    dealerHand = [Card Eight Hearts, Card Nine Diamonds]
    pValue = handValue playerHand
    dValue = handValue dealerHand
    condition = pValue <= 21 && dValue <= 21

testExactly21NotBust :: TestResult
testExactly21NotBust = runTest "Exactly 21 Not Bust" condition "21 is not a bust"
  where
    hand = [Card King Hearts, Card Ace Diamonds]
    condition = handValue hand == 21

testPlayerHigherWins :: TestResult
testPlayerHigherWins = runTest "Player Higher Wins" condition "20 beats 19"
  where
    playerHand = [Card King Hearts, Card Ten Diamonds]
    dealerHand = [Card Nine Hearts, Card Ten Clubs]
    result = determineWinnerPure playerHand dealerHand
    condition = result == PlayerWin && handValue playerHand == 20 && handValue dealerHand == 19

testDealerHigherWins :: TestResult
testDealerHigherWins = runTest "Dealer Higher Wins" condition "Dealer 20 beats Player 18"
  where
    playerHand = [Card Eight Hearts, Card Ten Diamonds]
    dealerHand = [Card King Hearts, Card Ten Clubs]
    result = determineWinnerPure playerHand dealerHand
    condition = result == DealerWin && handValue dealerHand == 20 && handValue playerHand == 18

testTieSameValue :: TestResult
testTieSameValue = runTest "Tie Same Value" condition "Both 18 = Tie"
  where
    playerHand = [Card Eight Hearts, Card Ten Diamonds]
    dealerHand = [Card Nine Hearts, Card Nine Clubs]
    result = determineWinnerPure playerHand dealerHand
    condition = result == Tie && handValue playerHand == handValue dealerHand

testBothBlackjackTie :: TestResult
testBothBlackjackTie = runTest "Both Blackjack Tie" condition "Both natural 21 = Tie"
  where
    playerHand = [Card Ace Hearts, Card King Diamonds]
    dealerHand = [Card Ace Clubs, Card Queen Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == Tie && isBlackjack playerHand && isBlackjack dealerHand

testPlayer21DealerLess :: TestResult
testPlayer21DealerLess = runTest "Player 21 Beats Lower" condition "Player 21 beats dealer 20"
  where
    playerHand = [Card King Hearts, Card Ace Diamonds]
    dealerHand = [Card King Clubs, Card Ten Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == PlayerWin && handValue playerHand == 21 && handValue dealerHand == 20

testDealer21PlayerLess :: TestResult
testDealer21PlayerLess = runTest "Dealer 21 Beats Lower" condition "Dealer 21 beats player 19"
  where
    playerHand = [Card Nine Hearts, Card Ten Diamonds]
    dealerHand = [Card King Hearts, Card Ace Clubs]
    result = determineWinnerPure playerHand dealerHand
    condition = result == DealerWin && handValue dealerHand == 21 && handValue playerHand == 19

testRegularWinPayout :: TestResult
testRegularWinPayout = runTest "Regular Win Payout" condition "$100 + $10 bet = $110"
  where
    newMoney = calculateMoney 100 10 PlayerWin False
    condition = newMoney == 110

testRegularLossPayout :: TestResult
testRegularLossPayout = runTest "Regular Loss Payout" condition "$100 - $10 bet = $90"
  where
    newMoney = calculateMoney 100 10 DealerWin False
    condition = newMoney == 90

testTiePayout :: TestResult
testTiePayout = runTest "Tie Payout" condition "$100 stays $100"
  where
    newMoney = calculateMoney 100 10 Tie False
    condition = newMoney == 100

testBlackjackPayout :: TestResult
testBlackjackPayout = runTest "Blackjack 1.5x Payout" condition "$100 + $15 for $10 bet = $115"
  where
    newMoney = calculateMoney 100 10 PlayerWin True
    condition = newMoney == 115

testBlackjackPayoutLargeBet :: TestResult
testBlackjackPayoutLargeBet = runTest "Blackjack Large Bet" condition "$100 + $75 for $50 bet = $175"
  where
    newMoney = calculateMoney 100 50 PlayerWin True
    condition = newMoney == 175

testDealStartCorrectCards :: TestResult
testDealStartCorrectCards = runTest "Deal Start Card Order" condition "Player gets 1st and 3rd, dealer gets 2nd and 4th"
  where
    (shuffled, _) = shuffleDeck 42 createDeck
    (playerHand, dealerHand, _) = dealStart shuffled
    condition =
      playerHand == [shuffled !! 0, shuffled !! 2]
        && dealerHand == [shuffled !! 1, shuffled !! 3]

testDealStartRemainingDeck :: TestResult
testDealStartRemainingDeck = runTest "Deal Start Remaining Deck" condition "48 cards remain after deal"
  where
    (shuffled, _) = shuffleDeck 42 createDeck
    (_, _, remaining) = dealStart shuffled
    condition = length remaining == 48

testDealStartNoOverlap :: TestResult
testDealStartNoOverlap = runTest "Deal No Card Overlap" condition "Dealt cards not in remaining deck"
  where
    (shuffled, _) = shuffleDeck 42 createDeck
    (playerHand, dealerHand, remaining) = dealStart shuffled
    dealtCards = playerHand ++ dealerHand
    condition = all (`notElem` remaining) dealtCards

testEmptyHand :: TestResult
testEmptyHand = runTest "Empty Hand" (handValue [] == 0) "Empty hand should be 0"

testSingleCard :: TestResult
testSingleCard = runTest "Single Card" (handValue [Card Five Hearts] == 5) "Single card value"

testAllAces :: TestResult
testAllAces = runTest "Four Aces" condition "Four aces = 14 (not 44)"
  where
    hand = [Card Ace Hearts, Card Ace Diamonds, Card Ace Clubs, Card Ace Spades]
    condition = handValue hand == 14

testMaxNonBust :: TestResult
testMaxNonBust = runTest "Maximum Non-Bust" condition "Hand totaling exactly 21"
  where
    hand = [Card Ten Hearts, Card Six Diamonds, Card Five Clubs]
    condition = handValue hand == 21

testMinimumBust :: TestResult
testMinimumBust = runTest "Minimum Bust" condition "Smallest possible bust is 22"
  where
    hand = [Card King Hearts, Card Queen Diamonds, Card Two Clubs]
    condition = handValue hand == 22

testAceSavesFromBust :: TestResult
testAceSavesFromBust = runTest "Ace Saves From Bust" condition "Ace + 6 + 5 = 12, not 22"
  where
    hand = [Card Ace Hearts, Card Six Diamonds, Card Five Clubs]
    condition = handValue hand == 12

testMultipleAcesPreventBust :: TestResult
testMultipleAcesPreventBust = runTest "Multiple Aces Prevent Bust" condition "Ace + Ace + Ace + 9 = 12"
  where
    hand = [Card Ace Hearts, Card Ace Diamonds, Card Ace Clubs, Card Nine Spades]
    condition = handValue hand == 12

testPlayerStandsOn20 :: TestResult
testPlayerStandsOn20 = runTest "Player Stands on 20" condition "Player 20 beats dealer 19"
  where
    playerHand = [Card King Hearts, Card Ten Diamonds]
    dealerHand = [Card Nine Hearts, Card Ten Clubs]
    result = determineWinnerPure playerHand dealerHand
    condition = result == PlayerWin

testDealerHitsTo17 :: TestResult
testDealerHitsTo17 = runTest "Dealer Hits to 17+" condition "Dealer with 16 should hit"
  where
    dealerHand = [Card Ten Hearts, Card Six Diamonds]
    condition = handValue dealerHand == 16 && handValue dealerHand < 17

testDealerStandsOn17 :: TestResult
testDealerStandsOn17 = runTest "Dealer Stands on 17" condition "Dealer with 17 should stand"
  where
    dealerHand = [Card Ten Hearts, Card Seven Diamonds]
    condition = handValue dealerHand == 17 && handValue dealerHand >= 17

testPlayerBustsLosesImmediately :: TestResult
testPlayerBustsLosesImmediately = runTest "Player Bust Loses Immediately" condition "Player bust loses even if dealer would bust"
  where
    playerHand = [Card King Hearts, Card Queen Diamonds, Card Five Clubs]
    dealerHand = [Card Ten Hearts, Card Six Diamonds]
    result = determineWinnerPure playerHand dealerHand
    condition = result == DealerWin && handValue playerHand > 21

testSoftHandBust :: TestResult
testSoftHandBust = runTest "Soft Hand Bust" condition "Ace can't save from 22+"
  where
    hand = [Card Ace Hearts, Card King Diamonds, Card Queen Clubs]
    condition = handValue hand == 21

testThreeCardBust :: TestResult
testThreeCardBust = runTest "Three Card Bust" condition "7 + 7 + 8 = 22"
  where
    hand = [Card Seven Hearts, Card Seven Diamonds, Card Eight Clubs]
    condition = handValue hand == 22

testFourCardBust :: TestResult
testFourCardBust = runTest "Four Card Bust" condition "5 + 5 + 6 + 6 = 22"
  where
    hand = [Card Five Hearts, Card Five Diamonds, Card Six Clubs, Card Six Spades]
    condition = handValue hand == 22

testFiveCardBust :: TestResult
testFiveCardBust = runTest "Five Card Bust" condition "Multiple small cards can bust"
  where
    hand = [Card Two Hearts, Card Three Diamonds, Card Four Clubs, Card Five Spades, Card Nine Hearts]
    condition = handValue hand == 23

testHighBust :: TestResult
testHighBust = runTest "High Bust Value" condition "Three face cards = 30"
  where
    hand = [Card King Hearts, Card Queen Diamonds, Card Jack Clubs]
    condition = handValue hand == 30

testBustBy1 :: TestResult
testBustBy1 = runTest "Bust By 1" condition "Exactly 22 is a bust"
  where
    hand = [Card Ten Hearts, Card Ten Diamonds, Card Two Clubs]
    condition = handValue hand == 22 && handValue hand > 21

testBustBy10 :: TestResult
testBustBy10 = runTest "Bust By 10" condition "31 is a large bust"
  where
    hand = [Card King Hearts, Card Queen Diamonds, Card Jack Clubs]
    condition = handValue hand == 30 && handValue hand > 21

testPlayerBust22Dealer20 :: TestResult
testPlayerBust22Dealer20 = runTest "Player 22 vs Dealer 20" condition "Player bust loses to dealer 20"
  where
    playerHand = [Card King Hearts, Card Queen Diamonds, Card Two Clubs]
    dealerHand = [Card Ten Hearts, Card Ten Diamonds]
    result = determineWinnerPure playerHand dealerHand
    condition = result == DealerWin

testPlayerBust25Dealer17 :: TestResult
testPlayerBust25Dealer17 = runTest "Player 25 vs Dealer 17" condition "Player bust loses to dealer 17"
  where
    playerHand = [Card King Hearts, Card Queen Diamonds, Card Five Clubs]
    dealerHand = [Card Ten Hearts, Card Seven Diamonds]
    result = determineWinnerPure playerHand dealerHand
    condition = result == DealerWin

testDealerBust22Player18 :: TestResult
testDealerBust22Player18 = runTest "Dealer 22 vs Player 18" condition "Dealer bust loses to player 18"
  where
    playerHand = [Card Ten Hearts, Card Eight Diamonds]
    dealerHand = [Card King Hearts, Card Queen Diamonds, Card Two Clubs]
    result = determineWinnerPure playerHand dealerHand
    condition = result == PlayerWin

testHand12 :: TestResult
testHand12 = runTest "Hand Value 12" condition "Ten + Two = 12"
  where
    hand = [Card Ten Hearts, Card Two Diamonds]
    condition = handValue hand == 12

testHand13 :: TestResult
testHand13 = runTest "Hand Value 13" condition "Ten + Three = 13"
  where
    hand = [Card Ten Hearts, Card Three Diamonds]
    condition = handValue hand == 13

testHand14 :: TestResult
testHand14 = runTest "Hand Value 14" condition "Ten + Four = 14"
  where
    hand = [Card Ten Hearts, Card Four Diamonds]
    condition = handValue hand == 14

testHand15 :: TestResult
testHand15 = runTest "Hand Value 15" condition "Ten + Five = 15"
  where
    hand = [Card Ten Hearts, Card Five Diamonds]
    condition = handValue hand == 15

testHand16 :: TestResult
testHand16 = runTest "Hand Value 16" condition "Ten + Six = 16"
  where
    hand = [Card Ten Hearts, Card Six Diamonds]
    condition = handValue hand == 16

testHand17 :: TestResult
testHand17 = runTest "Hand Value 17" condition "Ten + Seven = 17"
  where
    hand = [Card Ten Hearts, Card Seven Diamonds]
    condition = handValue hand == 17

testHand18 :: TestResult
testHand18 = runTest "Hand Value 18" condition "Ten + Eight = 18"
  where
    hand = [Card Ten Hearts, Card Eight Diamonds]
    condition = handValue hand == 18

testHand19 :: TestResult
testHand19 = runTest "Hand Value 19" condition "Ten + Nine = 19"
  where
    hand = [Card Ten Hearts, Card Nine Diamonds]
    condition = handValue hand == 19

testHand20 :: TestResult
testHand20 = runTest "Hand Value 20" condition "Ten + Ten = 20"
  where
    hand = [Card Ten Hearts, Card Ten Diamonds]
    condition = handValue hand == 20

testSoft17 :: TestResult
testSoft17 = runTest "Soft 17" condition "Ace + Six = 17"
  where
    hand = [Card Ace Hearts, Card Six Diamonds]
    condition = handValue hand == 17

testSoft18 :: TestResult
testSoft18 = runTest "Soft 18" condition "Ace + Seven = 18"
  where
    hand = [Card Ace Hearts, Card Seven Diamonds]
    condition = handValue hand == 18

testSoft19 :: TestResult
testSoft19 = runTest "Soft 19" condition "Ace + Eight = 19"
  where
    hand = [Card Ace Hearts, Card Eight Diamonds]
    condition = handValue hand == 19

testSoft20 :: TestResult
testSoft20 = runTest "Soft 20" condition "Ace + Nine = 20"
  where
    hand = [Card Ace Hearts, Card Nine Diamonds]
    condition = handValue hand == 20

testHardVsSoft17 :: TestResult
testHardVsSoft17 = runTest "Hard vs Soft 17" condition "Both equal 17"
  where
    hardHand = [Card Ten Hearts, Card Seven Diamonds]
    softHand = [Card Ace Hearts, Card Six Diamonds]
    condition = handValue hardHand == 17 && handValue softHand == 17

testThreeCardSoft :: TestResult
testThreeCardSoft = runTest "Three Card Soft Hand" condition "Ace + 2 + 5 = 18"
  where
    hand = [Card Ace Hearts, Card Two Diamonds, Card Five Clubs]
    condition = handValue hand == 18

testTie17 :: TestResult
testTie17 = runTest "Tie at 17" condition "Both 17 = Tie"
  where
    playerHand = [Card Ten Hearts, Card Seven Diamonds]
    dealerHand = [Card Jack Clubs, Card Seven Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == Tie && handValue playerHand == 17

testTie18 :: TestResult
testTie18 = runTest "Tie at 18" condition "Both 18 = Tie"
  where
    playerHand = [Card Ten Hearts, Card Eight Diamonds]
    dealerHand = [Card Jack Clubs, Card Eight Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == Tie && handValue playerHand == 18

testTie19 :: TestResult
testTie19 = runTest "Tie at 19" condition "Both 19 = Tie"
  where
    playerHand = [Card Ten Hearts, Card Nine Diamonds]
    dealerHand = [Card Jack Clubs, Card Nine Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == Tie && handValue playerHand == 19

testTie20 :: TestResult
testTie20 = runTest "Tie at 20" condition "Both 20 = Tie"
  where
    playerHand = [Card Ten Hearts, Card Ten Diamonds]
    dealerHand = [Card Jack Clubs, Card Queen Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == Tie && handValue playerHand == 20

testTie21NonBlackjack :: TestResult
testTie21NonBlackjack = runTest "Tie at 21 (Non-Blackjack)" condition "Both 21 with 3+ cards = Tie"
  where
    playerHand = [Card Seven Hearts, Card Seven Diamonds, Card Seven Clubs]
    dealerHand = [Card Five Hearts, Card Six Diamonds, Card Ten Clubs]
    result = determineWinnerPure playerHand dealerHand
    condition = result == Tie && handValue playerHand == 21 && not (isBlackjack playerHand)

testTieLowValue :: TestResult
testTieLowValue = runTest "Tie at Low Value" condition "Both 14 = Tie"
  where
    playerHand = [Card Ten Hearts, Card Four Diamonds]
    dealerHand = [Card Nine Clubs, Card Five Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == Tie && handValue playerHand == 14

testTieSoftHands :: TestResult
testTieSoftHands = runTest "Tie with Soft Hands" condition "Both soft 18 = Tie"
  where
    playerHand = [Card Ace Hearts, Card Seven Diamonds]
    dealerHand = [Card Ace Clubs, Card Seven Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == Tie && handValue playerHand == 18

testTieMultipleCards :: TestResult
testTieMultipleCards = runTest "Tie with Multiple Cards" condition "Different paths to same value"
  where
    playerHand = [Card Five Hearts, Card Five Diamonds, Card Five Clubs]
    dealerHand = [Card Ten Hearts, Card Five Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == Tie && handValue playerHand == 15

testPlayer21Dealer20Close :: TestResult
testPlayer21Dealer20Close = runTest "Player 21 vs Dealer 20" condition "Player wins by 1"
  where
    playerHand = [Card Ace Hearts, Card King Diamonds]
    dealerHand = [Card King Hearts, Card Queen Clubs]
    result = determineWinnerPure playerHand dealerHand
    condition = result == PlayerWin && handValue playerHand - handValue dealerHand == 1

testPlayer20Dealer19Close :: TestResult
testPlayer20Dealer19Close = runTest "Player 20 vs Dealer 19" condition "Player wins by 1"
  where
    playerHand = [Card King Hearts, Card Queen Diamonds]
    dealerHand = [Card King Clubs, Card Nine Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == PlayerWin && handValue playerHand - handValue dealerHand == 1

testPlayer19Dealer18Close :: TestResult
testPlayer19Dealer18Close = runTest "Player 19 vs Dealer 18" condition "Player wins by 1"
  where
    playerHand = [Card King Hearts, Card Nine Diamonds]
    dealerHand = [Card King Clubs, Card Eight Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == PlayerWin && handValue playerHand - handValue dealerHand == 1

testDealer21Player20Close :: TestResult
testDealer21Player20Close = runTest "Dealer 21 vs Player 20" condition "Dealer wins by 1"
  where
    playerHand = [Card King Hearts, Card Queen Diamonds]
    dealerHand = [Card Ace Hearts, Card King Clubs]
    result = determineWinnerPure playerHand dealerHand
    condition = result == DealerWin && handValue dealerHand - handValue playerHand == 1

testDealer20Player19Close :: TestResult
testDealer20Player19Close = runTest "Dealer 20 vs Player 19" condition "Dealer wins by 1"
  where
    playerHand = [Card King Hearts, Card Nine Diamonds]
    dealerHand = [Card King Clubs, Card Queen Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == DealerWin && handValue dealerHand - handValue playerHand == 1

testDealer19Player18Close :: TestResult
testDealer19Player18Close = runTest "Dealer 19 vs Player 18" condition "Dealer wins by 1"
  where
    playerHand = [Card King Hearts, Card Eight Diamonds]
    dealerHand = [Card King Clubs, Card Nine Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == DealerWin && handValue dealerHand - handValue playerHand == 1

testPlayer21Dealer17BigWin :: TestResult
testPlayer21Dealer17BigWin = runTest "Player 21 vs Dealer 17" condition "Player wins by 4"
  where
    playerHand = [Card Ace Hearts, Card King Diamonds]
    dealerHand = [Card Ten Hearts, Card Seven Clubs]
    result = determineWinnerPure playerHand dealerHand
    condition = result == PlayerWin && handValue playerHand - handValue dealerHand == 4

testDealer21Player17BigWin :: TestResult
testDealer21Player17BigWin = runTest "Dealer 21 vs Player 17" condition "Dealer wins by 4"
  where
    playerHand = [Card Ten Hearts, Card Seven Diamonds]
    dealerHand = [Card Ace Hearts, Card King Clubs]
    result = determineWinnerPure playerHand dealerHand
    condition = result == DealerWin && handValue dealerHand - handValue playerHand == 4

testPlayer18Dealer17 :: TestResult
testPlayer18Dealer17 = runTest "Player 18 vs Dealer 17" condition "Player wins by 1"
  where
    playerHand = [Card Ten Hearts, Card Eight Diamonds]
    dealerHand = [Card Ten Clubs, Card Seven Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == PlayerWin

testDealer18Player17 :: TestResult
testDealer18Player17 = runTest "Dealer 18 vs Player 17" condition "Dealer wins by 1"
  where
    playerHand = [Card Ten Hearts, Card Seven Diamonds]
    dealerHand = [Card Ten Clubs, Card Eight Spades]
    result = determineWinnerPure playerHand dealerHand
    condition = result == DealerWin

testAceConverts11to1 :: TestResult
testAceConverts11to1 = runTest "Ace Converts 11→1" condition "Ace+King+5 = 16"
  where
    hand = [Card Ace Hearts, Card King Diamonds, Card Five Clubs]
    condition = handValue hand == 16

testDoubleAceConversion :: TestResult
testDoubleAceConversion = runTest "Double Ace Conversion" condition "Ace+Ace+King = 12"
  where
    hand = [Card Ace Hearts, Card Ace Diamonds, Card King Clubs]
    condition = handValue hand == 12

testTripleAceConversion :: TestResult
testTripleAceConversion = runTest "Triple Ace Conversion" condition "Ace+Ace+Ace+King = 13"
  where
    hand = [Card Ace Hearts, Card Ace Diamonds, Card Ace Clubs, Card King Spades]
    condition = handValue hand == 13

testAceStaysEleven :: TestResult
testAceStaysEleven = runTest "Ace Stays Eleven" condition "Ace+9 = 20"
  where
    hand = [Card Ace Hearts, Card Nine Diamonds]
    condition = handValue hand == 20

testAceWithTwoCards :: TestResult
testAceWithTwoCards = runTest "Ace With Two Cards" condition "Ace+5+3 = 19"
  where
    hand = [Card Ace Hearts, Card Five Diamonds, Card Three Clubs]
    condition = handValue hand == 19

testAceWithThreeCards :: TestResult
testAceWithThreeCards = runTest "Ace With Three Cards" condition "Ace+2+3+4 = 20"
  where
    hand = [Card Ace Hearts, Card Two Diamonds, Card Three Clubs, Card Four Spades]
    condition = handValue hand == 20

testMultipleAcesLowCards :: TestResult
testMultipleAcesLowCards = runTest "Multiple Aces Low Cards" condition "Ace+Ace+2+3 = 17"
  where
    hand = [Card Ace Hearts, Card Ace Diamonds, Card Two Clubs, Card Three Spades]
    condition = handValue hand == 17

testAceFlipFlop :: TestResult
testAceFlipFlop = runTest "Ace Flip Flop" condition "Ace+6+4 = 21"
  where
    hand = [Card Ace Hearts, Card Six Diamonds, Card Four Clubs]
    condition = handValue hand == 21

testSoftSeventeen :: TestResult
testSoftSeventeen = runTest "Soft Seventeen" condition "Ace+6 = 17"
  where
    hand = [Card Ace Hearts, Card Six Diamonds]
    condition = handValue hand == 17

testAceDoesntSaveFromBust :: TestResult
testAceDoesntSaveFromBust = runTest "Ace Doesn't Save From Bust" condition "Ace already as 1 can't help"
  where
    hand = [Card Ace Hearts, Card King Diamonds, Card Queen Clubs, Card Two Spades]
    condition = handValue hand == 23

testSmallBetWin :: TestResult
testSmallBetWin = runTest "Small Bet Win" condition "$100 + $1 = $101"
  where
    newMoney = calculateMoney 100 1 PlayerWin False
    condition = newMoney == 101

testLargeBetWin :: TestResult
testLargeBetWin = runTest "Large Bet Win" condition "$100 + $100 = $200"
  where
    newMoney = calculateMoney 100 100 PlayerWin False
    condition = newMoney == 200

testSmallBetLoss :: TestResult
testSmallBetLoss = runTest "Small Bet Loss" condition "$100 - $1 = $99"
  where
    newMoney = calculateMoney 100 1 DealerWin False
    condition = newMoney == 99

testBlackjackOddBet :: TestResult
testBlackjackOddBet = runTest "Blackjack Odd Bet" condition "$100 + $15 for $11 bet = $116"
  where
    newMoney = calculateMoney 100 11 PlayerWin True
    condition = newMoney == 116

allTests :: [(String, TestResult)]
allTests =
  [ ("Deck Size", testDeckSize),
    ("Deck Uniqueness", testDeckUnique),
    ("Deck Composition", testDeckComposition),
    ("Shuffle Preserves Size", testShufflePreservesSize),
    ("Shuffle Preserves Cards", testShufflePreservesCards),
    ("Shuffle Changes Order", testShuffleChangesOrder),
    ("Different Seeds Different Shuffle", testDifferentSeedsDifferentShuffle),
    ("Same Seed Same Shuffle", testSameSeedSameShuffle),
    ("Basic Hand Value", testBasicHandValue),
    ("Face Card Value", testFaceCardValue),
    ("Ace as 11", testAceAs11),
    ("Ace as 1", testAceAs1),
    ("Multiple Aces", testMultipleAces),
    ("Multiple Aces Adjustment", testMultipleAcesAdjustment),
    ("Bust Hand", testBustHand),
    ("Natural Blackjack", testNaturalBlackjack),
    ("Blackjack Ace+Ten", testNaturalBlackjackAceTen),
    ("Not Blackjack (3 cards)", testNotBlackjackThreeCards),
    ("Not Blackjack (<21)", testNotBlackjackLessThan21),
    ("Ace Value", testAceValue),
    ("Number Card Value", testNumberCardValue),
    ("Jack Value", testJackValue),
    ("Queen Value", testQueenValue),
    ("King Value", testKingValue),
    ("Player Bust Detection", testPlayerBust),
    ("Dealer Bust Detection", testDealerBust),
    ("Both Under 21", testBothUnder21),
    ("Exactly 21 Not Bust", testExactly21NotBust),
    ("Player Higher Wins", testPlayerHigherWins),
    ("Dealer Higher Wins", testDealerHigherWins),
    ("Tie Same Value", testTieSameValue),
    ("Both Blackjack Tie", testBothBlackjackTie),
    ("Player 21 Beats Lower", testPlayer21DealerLess),
    ("Dealer 21 Beats Lower", testDealer21PlayerLess),
    ("Regular Win Payout", testRegularWinPayout),
    ("Regular Loss Payout", testRegularLossPayout),
    ("Tie Payout", testTiePayout),
    ("Blackjack 1.5x Payout", testBlackjackPayout),
    ("Blackjack Large Bet", testBlackjackPayoutLargeBet),
    ("Deal Start Card Order", testDealStartCorrectCards),
    ("Deal Start Remaining Deck", testDealStartRemainingDeck),
    ("Deal No Card Overlap", testDealStartNoOverlap),
    ("Empty Hand", testEmptyHand),
    ("Single Card", testSingleCard),
    ("Four Aces", testAllAces),
    ("Maximum Non-Bust", testMaxNonBust),
    ("Minimum Bust", testMinimumBust),
    ("Ace Saves From Bust", testAceSavesFromBust),
    ("Multiple Aces Prevent Bust", testMultipleAcesPreventBust),
    ("Player Stands on 20", testPlayerStandsOn20),
    ("Dealer Hits to 17+", testDealerHitsTo17),
    ("Dealer Stands on 17", testDealerStandsOn17),
    ("Player Bust Loses Immediately", testPlayerBustsLosesImmediately),
    ("Soft Hand Bust", testSoftHandBust),
    ("Three Card Bust", testThreeCardBust),
    ("Four Card Bust", testFourCardBust),
    ("Five Card Bust", testFiveCardBust),
    ("High Bust Value", testHighBust),
    ("Bust By 1", testBustBy1),
    ("Bust By 10", testBustBy10),
    ("Player 22 vs Dealer 20", testPlayerBust22Dealer20),
    ("Player 25 vs Dealer 17", testPlayerBust25Dealer17),
    ("Dealer 22 vs Player 18", testDealerBust22Player18),
    ("Hand Value 12", testHand12),
    ("Hand Value 13", testHand13),
    ("Hand Value 14", testHand14),
    ("Hand Value 15", testHand15),
    ("Hand Value 16", testHand16),
    ("Hand Value 17", testHand17),
    ("Hand Value 18", testHand18),
    ("Hand Value 19", testHand19),
    ("Hand Value 20", testHand20),
    ("Soft 17", testSoft17),
    ("Soft 18", testSoft18),
    ("Soft 19", testSoft19),
    ("Soft 20", testSoft20),
    ("Hard vs Soft 17", testHardVsSoft17),
    ("Three Card Soft Hand", testThreeCardSoft),
    ("Tie at 17", testTie17),
    ("Tie at 18", testTie18),
    ("Tie at 19", testTie19),
    ("Tie at 20", testTie20),
    ("Tie at 21 (Non-Blackjack)", testTie21NonBlackjack),
    ("Tie at Low Value", testTieLowValue),
    ("Tie with Soft Hands", testTieSoftHands),
    ("Tie with Multiple Cards", testTieMultipleCards),
    ("Player 21 vs Dealer 20", testPlayer21Dealer20Close),
    ("Player 20 vs Dealer 19", testPlayer20Dealer19Close),
    ("Player 19 vs Dealer 18", testPlayer19Dealer18Close),
    ("Dealer 21 vs Player 20", testDealer21Player20Close),
    ("Dealer 20 vs Player 19", testDealer20Player19Close),
    ("Dealer 19 vs Player 18", testDealer19Player18Close),
    ("Player 21 vs Dealer 17", testPlayer21Dealer17BigWin),
    ("Dealer 21 vs Player 17", testDealer21Player17BigWin),
    ("Player 18 vs Dealer 17", testPlayer18Dealer17),
    ("Dealer 18 vs Player 17", testDealer18Player17),
    ("Ace Converts 11->1", testAceConverts11to1),
    ("Double Ace Conversion", testDoubleAceConversion),
    ("Triple Ace Conversion", testTripleAceConversion),
    ("Ace Stays Eleven", testAceStaysEleven),
    ("Ace With Two Cards", testAceWithTwoCards),
    ("Ace With Three Cards", testAceWithThreeCards),
    ("Multiple Aces Low Cards", testMultipleAcesLowCards),
    ("Ace Flip Flop", testAceFlipFlop),
    ("Soft Seventeen", testSoftSeventeen),
    ("Ace Doesn't Save From Bust", testAceDoesntSaveFromBust),
    ("Small Bet Win", testSmallBetWin),
    ("Large Bet Win", testLargeBetWin),
    ("Small Bet Loss", testSmallBetLoss),
    ("Blackjack Odd Bet", testBlackjackOddBet)
  ]

runAllTests :: IO ()
runAllTests = do
  putStrLn "\n=========================================="
  putStrLn "  TRENTON'S BLACKJACK TEST SUITE"
  putStrLn "=========================================="
  putStrLn ""

  let results = map snd allTests
  let passes = length [r | r <- results, r == Pass]
  let failures = [r | r@(Fail _) <- results]

  mapM_ printTest allTests

  putStrLn "\n=========================================="
  putStrLn $ "RESULTS: " ++ show passes ++ "/" ++ show (length allTests) ++ " tests passed"
  putStrLn "=========================================="

  if null failures
    then putStrLn "✓ ALL TESTS PASSED!"
    else do
      putStrLn "\n✗ FAILURES:"
      mapM_ (putStrLn . ("  " ++) . show) failures
  putStrLn ""

printTest :: (String, TestResult) -> IO ()
printTest (name, result) = putStrLn $ show result ++ " " ++ name