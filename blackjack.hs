data Suit = Hearts | Diamonds | Clubs | Spades deriving (Show)

data Rank = Ace | Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King deriving (Enum, Eq, Show)

data Card = Card Rank Suit

instance Show Card where
  show (Card rank suit) = show rank ++ " of " ++ show suit

createDeck :: [Card]
createDeck = [Card rank suit | rank <- [Ace .. King], suit <- [Hearts, Diamonds, Clubs, Spades]]

type Seed = Integer

-- Linear Congruential Generator, parameters from Borland C/C++
createRand :: Seed -> (Integer, Seed)
createRand seed = (randomNumber, nextSeed)
  where
    a = 22695477
    c = 1
    m = 2 ^ 31
    nextSeed = ((seed * a) + c) `mod` m
    randomNumber = nextSeed

-- Create a random number in range [0, n-1]
randInRange :: Seed -> Integer -> (Integer, Seed)
randInRange seed n = (result `mod` n, nextSeed)
  where
    (result, nextSeed) = createRand seed

-- Swap elements at index a and b, helper for shuffling the deck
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

-- Fisher-Yates shuffle
shuffleDeck :: Seed -> [Card] -> ([Card], Seed)
shuffleDeck seed deck = shuffle seed deck (length deck)
  where
    shuffle s d 0 = (d, s)
    shuffle s d i = shuffle newSeed newDeck (i - 1)
      where
        (randomNum, newSeed) = randInRange s (toInteger i)
        newDeck = swapElements d (fromInteger randomNum) (i - 1)

type Hand = [Card]

-- Pretty print a hand
showHand :: Hand -> String
showHand [] = ""
showHand [card] = show card
showHand (card : rest) = show card ++ ", " ++ showHand rest

-- Get card value given card, helper for hand value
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

-- Calculate hand value, use ace as 1 if it busts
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

-- Determine if a hand is a natural blackjack
isBlackjack :: Hand -> Bool
isBlackjack hand = length hand == 2 && handValue hand == 21

-- Begin the game, deal 1st and 3rd card to player, 2nd and 4th to dealer
dealStart :: [Card] -> (Hand, Hand, [Card])
dealStart deck = (playerHand, dealerHand, restOfDeck)
  where
    playerHand = [deck !! 0, deck !! 2]
    dealerHand = [deck !! 1, deck !! 3]
    restOfDeck = drop 4 deck

-- User turn logic
playerTurn :: Hand -> [Card] -> IO (Hand, [Card])
playerTurn hand deck = do
  putStrLn $ "Your hand: " ++ showHand hand ++ " (Value: " ++ show (handValue hand) ++ ")"

  if handValue hand > 21
    then return (hand, deck)
    else do
      putStrLn "Hit or Stand? (enter h/s): "
      choice <- getLine

      case choice of
        "h" -> do
          let newCard = deck !! 0
          let newHand = hand ++ [newCard]
          let newDeck = drop 1 deck
          putStrLn $ "You drew: " ++ show newCard
          playerTurn newHand newDeck
        "s" -> return (hand, deck)
        _ -> do
          putStrLn "Invalid input, try again"
          playerTurn hand deck

-- Dealer turn logic
dealerTurn :: Hand -> [Card] -> IO (Hand, [Card])
dealerTurn hand deck = do
  putStrLn $ "Dealer's hand: " ++ showHand hand ++ " (Value: " ++ show (handValue hand) ++ ")"

  if handValue hand > 21
    then return (hand, deck)
    else
      if handValue hand < 17
        then do
          putStrLn "Dealer hits..."
          let newCard = deck !! 0
          let newHand = hand ++ [newCard]
          let newDeck = drop 1 deck
          putStrLn $ "Dealer drew: " ++ show newCard
          dealerTurn newHand newDeck
        else do
          putStrLn "Dealer stands"
          return (hand, deck)

-- Determine the winner of the hands
determineWinner :: Hand -> Hand -> Int -> Money -> IO Money
determineWinner playerHand dealerHand bet money
  | handValue playerHand > 21 = do
      putStrLn "You Bust! Dealer wins!"
      return (money - bet)
  | handValue dealerHand > 21 = do
      putStrLn "Dealer Busts! You win!"
      return (money + bet)
  | handValue playerHand > handValue dealerHand = do
      putStrLn "You win!"
      return (money + bet)
  | handValue playerHand < handValue dealerHand = do
      putStrLn "You lose!"
      return (money - bet)
  | otherwise = do
      putStrLn "Tie!"
      return money

type Money = Int

-- Helper to verify the bet is valid
promptBet :: Money -> IO Int
promptBet money = do
  putStrLn $ "Your money: $" ++ show money
  putStrLn "Enter your bet: "
  betInput <- getLine
  case reads betInput :: [(Int, String)] of
    [(bet, "")] ->
      if bet > money || bet < 0
        then do
          putStrLn "Invalid bet! Try again."
          promptBet money
        else return bet
    _ -> do
      putStrLn "Invalid input! Please enter a number."
      promptBet money

-- Main game loop
playRound :: Seed -> Money -> [Card] -> IO ()
playRound seed money deck = do
  putStrLn "\n*+* Trenton's Blackjack *+*\n"
  (currentDeck, newSeed) <-
    if length deck < 18
      then do
        putStrLn "[Shuffling deck...]"
        return (shuffleDeck seed createDeck)
      else return (deck, seed)
  bet <- promptBet money
  let (playerHand, dealerHand, remainingDeck) = dealStart currentDeck

  if isBlackjack playerHand
    then do
      putStrLn $ "Your hand: " ++ showHand playerHand ++ " (Value: 21)"
      putStrLn "Blackjack!"
      putStrLn $ "Dealer reveals: " ++ showHand dealerHand

      if isBlackjack dealerHand
        then do
          putStrLn "Dealer also has Blackjack! Tie!"
          playAgain newSeed money remainingDeck
        else do
          putStrLn "You win with Blackjack! (1.5x payout)"
          playAgain newSeed (money + (bet * 3 `div` 2)) remainingDeck
    else do
      putStrLn $ "Dealer's hand: [Hidden], " ++ show (dealerHand !! 1)

      (newPlayerHand, deckAfterPlayer) <- playerTurn playerHand remainingDeck

      if handValue newPlayerHand > 21
        then do
          putStrLn "\nResults:"
          newMoney <- determineWinner newPlayerHand dealerHand bet money
          playAgain newSeed newMoney deckAfterPlayer
        else do
          putStrLn "\nDealer's Turn"
          (newDealerHand, finalDeck) <- dealerTurn dealerHand deckAfterPlayer
          putStrLn "\nResults:"
          newMoney <- determineWinner newPlayerHand newDealerHand bet money
          playAgain newSeed newMoney finalDeck

-- Play again
playAgain :: Seed -> Money -> [Card] -> IO ()
playAgain seed money deck = do
  let newMoney = if money == 0 then 100 else money
  if money == 0
    then putStrLn "You're broke! Don't worry I'll bail you out. Here's $100"
    else putStrLn $ "New money: " ++ show newMoney
  promptPlayAgain seed newMoney deck

-- Helper to prompt y/n
promptPlayAgain :: Seed -> Money -> [Card] -> IO ()
promptPlayAgain seed money deck = do
  putStrLn "\nPlay again? (enter y/n): "
  entered <- getLine
  case entered of
    "y" -> playRound seed money deck
    "n" -> putStrLn "Thanks for playing!"
    _ -> do
      putStrLn "Invalid input! Try again."
      promptPlayAgain seed money deck

-- Helper to verify the seed is valid
promptSeed :: IO Integer
promptSeed = do
  putStrLn "Enter a seed: "
  seedInput <- getLine
  case reads seedInput :: [(Integer, String)] of
    [(seed, "")] -> return seed
    _ -> do
      putStrLn "Invalid input! Please enter a number."
      promptSeed

-- Obtain seed and run the game with $100
main :: IO ()
main = do
  putStrLn "Welcome to Trenton's Blackjack!"
  putStrLn "There is 1 deck and it's reshuffled if there are less than 18 cards left at the end of a round."
  seed <- promptSeed
  let (initialDeck, newSeed) = shuffleDeck seed createDeck
  playRound newSeed 100 initialDeck