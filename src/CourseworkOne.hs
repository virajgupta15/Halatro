module CourseworkOne where
import Halatro.Constants
import Halatro.Types

import Data.List (group, sort, subsequences, sortOn, (\\), maximumBy)
import Data.Ord (comparing)
--------------------------------------------------------------------------------
-- Part 1: check whether a played hand is a certain hand type

-- Functions for checking each of the hand types
contains :: Hand -> HandType -> Bool
contains h handType
    |handType == Pair = any (>= 2) frequency
    |handType == TwoPair = contains h FourOfAKind || (length (filter (>= 2) frequency) == 2)
    |handType == ThreeOfAKind = any (>= 3) frequency

    |handType == Straight =
      let sortedHand = sort (map rank h)
      in (sortedHand == [head sortedHand .. last sortedHand]) && length sortedHand ==5 || sortedHand == [Two, Three, Four, Five, Ace]

    |handType == Flush = elem 5 $ countSuit h
    |handType == FullHouse = 2 `elem` frequency && 3 `elem` frequency
    |handType == FourOfAKind = 4 `elem` frequency
    |handType == StraightFlush = contains h Straight && contains h Flush  -- straight flush is both a straight and a flush
    |handType == RoyalFlush = contains h Flush && sort (map rank h) == [Ten, Jack, Queen, King, Ace]
    |handType == HighCard = not (or [contains h x | x <- [Pair .. RoyalFlush]]) -- only true when there are no other better hand types 
    |otherwise = null h  -- just in case...
    where frequency = countRank h  -- pre compute the how many times each rank in a hand occurs in the hand as its used multiple times in the above

countRank :: Hand -> [Int]
countRank h = map length $ group (sort [rank c | c <- h])

countSuit :: Hand -> [Int]
countSuit h = map length $ group (sort [suit card | card <- h])

--------------------------------------------------------------------------------
-- Part 2: identify the highest value hand type in a played hand

bestHandType :: Hand -> HandType
bestHandType [] = None
bestHandType h = head (filter (contains h) [RoyalFlush, StraightFlush .. None])
--------------------------------------------------------------------------------
-- Part 3: score a played hand

 -- returns a list containing the the number of Occurences of each cards ranks - this is unsorted making it different to countRank in part 1
countRankOccurrences :: Hand -> [Int]
countRankOccurrences h = map (\x -> length $ filter (== rank x) handRanks ) h
    where handRanks = map rank h

whichCardsScore :: Hand -> [Card]
whichCardsScore h
    | null h = []  -- return empty list for empty hand
    | any handContains [RoyalFlush, Straight, FullHouse, StraightFlush, Flush] = h  -- all 5 card played hands
    | handContains FourOfAKind = zipRankFreq 4
    | handContains ThreeOfAKind = zipRankFreq 3
    | handContains TwoPair || contains h Pair = zipRankFreq 2
    | handContains HighCard = [maximum $ sortOn rank h]
    | otherwise = []
    where
      -- Helper function to extract all cards that appear 'n' times in the hand (for pairs, three-of-a-kinds, etc.)
      zipRankFreq n = [c | (count, c) <- zip (countRankOccurrences h) h, count == n]
      handContains = contains h  -- precompute to save time


-- calculate the score of the played hand
scoreHand :: Hand -> Int
scoreHand h = (fst scoreChipsMult + sum ( [rankScore (rank x) | x <- whichCardsScore h] )) * snd scoreChipsMult
    where scoreChipsMult = handTypeValues $ bestHandType h
--------------------------------------------------------------------------------
-- Part 4: find the highest scoring hand of 5 cards out of n>=5 cards

-- finds all subsequences of the card list and filters by length (must have 5 cards)
highestScoringHand :: [Card] -> Hand
highestScoringHand c = snd $ maximum [(scoreHand h, h) | h <- filter (\h -> length h <= 5) (subsequences c)]
-- maximum will sort the tuples by their first element (score)

--------------------------------------------------------------------------------
-- Part 5: implement an AI for maximising score across 3 hands and 3 discards

simpleAI :: [Move] -> [Card] -> Move
simpleAI _ c = Move Play $ take 5 $ reverse $ sortOn rank c

sensibleAI :: [Move] -> [Card] -> Move
sensibleAI _ c = Move Play (highestScoringHand c)  -- just play the highest scoring hand


-- MY AI 

-- Count the number of Discard or Play moves in the moves log
countAction :: [Move] -> PlayOrDiscard -> Int  
countAction m a = length (filter (\(Move action _) -> action == a) m)


-- Returns list of the form [(num Occurences, suit), ...] where each pair is for a specific suit
suitsOccurences :: [Card] -> [(Int, Suit)] 
suitsOccurences c = [(countExactSuit c su, su ) | su <- [Diamonds, Hearts, Clubs, Spades]]
  where countExactSuit cards s = length (filter (== s) (map suit cards))


-- Outputs the most most common suit in the hand - first creates a list of pairs of form [(suit, count), ...]
mostCommonSuit :: [Card] -> Suit 
mostCommonSuit c = snd $ maximum $ suitsOccurences c

-- Returns how many cards of each suit remain in the deck
suitsLeftInDeck :: [Move] -> [Card] -> [(Suit, Int)]  
suitsLeftInDeck m h =
  [(s, 13 - (playedCount s + handCount s)) | s <- [Diamonds, Hearts, Clubs, Spades]]
  where
    playedCount s = length [card | (Move _ cardList) <- m, card <- cardList, suit card == s] -- Counts the occurrences of a suit in the moves
    handCount s = length [su | (Card _ su) <- h, su == s] -- Counts the occurrences of a suit in the hand


-- To improve score further, I've considered the cases where there is an equal number of the same suit in the hand (split decision). 
-- Hence it chooses the best suit to try and optimise for a flush by checking to see how many cards of each suit remain in the deck.

-- Function to determine the best suit to prioritize for a flush
bestFlushSuit :: [Move] -> [Card] -> Suit
bestFlushSuit moves hand =
    let
        suitCounts = suitsOccurences hand  -- [(count, suit)] format
        maxCount = maximum (map fst suitCounts)  -- Find the highest count of a suit in hand
        tiedSuits = [s | (count, s) <- suitCounts, count == maxCount]  -- Suits that have this max count for a split decision
    in
        if length tiedSuits == 1 then head tiedSuits  -- If only one suit has the most occurrences, choose it
            else
                let suitsRemaining = suitsLeftInDeck moves hand  -- [(suit, count)]
                -- Find the best suit among the tied suits by checking which has the most remaining cards in the deck
                    bestSuit = maximumBy (comparing (`lookup` suitsRemaining)) tiedSuits
                    -- lookup checks the value related to the key in the tuple (suit, count) - It's the most efficient way to perform this (O(n))
                in bestSuit


-- Main AI Program

myAI :: [Move] -> [Card] -> Move
myAI m c
  -- Play a strong hand
  | scoreHand bestHand >= 180 || any (contains c) [RoyalFlush .. Flush] =
    Move Play (bestHand ++ take (5 - handLength) (discardNonSuited \\ bestHand))
  -- if playing a hand with less than 5 cards, fill in the remaining space with a card you would otherwise discard
  -- Discard non-matching suit cards to maximise flush potential
  | shouldDiscard = Move Discard discardNonSuited
  -- Default fallback strategy
  | otherwise = sensibleAI m c
    where
      shouldDiscard = not (contains c Flush) && countAction m Discard < 3  -- Check if you should discard based on flush optimisation
      handLength = length $ highestScoringHand c
      discardNonSuited = take 5 $ sortOn rank $ filter (\card -> suit card /= bestFlushSuit m c) c  -- for the case when you have  -- discarding cards of the suits that we are not optimising for in the flush
      bestHand = highestScoringHand c

