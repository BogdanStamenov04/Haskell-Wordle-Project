module WordleFunctions  where

import BasicFunctions

type LettersToUse = [Char]

type ForbiddenLetters = [(Int,[Char])]
forbiddenLettersStart::Int->ForbiddenLetters
forbiddenLettersStart len = foldr (\x acc-> (x,[]):acc) [] [0 .. (len-1)]

data StateOfLetter = Grey | Green | Yellow | Error
      deriving (Eq,Show)


type WordleType = [(Char, [Int])] 


getThroughLetter :: Char->WordleType->[Int]
getThroughLetter x [] = []
getThroughLetter x ((letter,positions):t) 
      | x == letter = positions
      | otherwise = getThroughLetter x t

wordToWordleTypeHelper :: String -> Int -> WordleType-> WordleType
wordToWordleTypeHelper [] _ x = x
wordToWordleTypeHelper (h:t) n list
      | any (\(x, _) -> h == x) list =  wordToWordleTypeHelper t (n + 1) (map (\(x, positions) -> if (h == x) then (x, positions ++ [n]) else (x, positions)) list)
      | otherwise =wordToWordleTypeHelper t (n + 1) (list ++ [(h, [n])])

wordToWordleType :: String -> WordleType
wordToWordleType word = wordToWordleTypeHelper word 0 []


putStates :: [Int]->[Int] ->[StateOfLetter]->[StateOfLetter]
putStates list [] currentStates = putAll Grey list currentStates
putStates l1 l2 currentStates =  
      let   sec = [y | y <- l1, y `elem` l2]
            list1 = [y | y <- l1, not (y `elem` l2)]
            list2 = [y | y <- l2, not (y `elem` l1)]
            states = putAll Green sec currentStates
      in    if not (null sec)
            then putStates list1 list2 states
            else putStates (takeLastk list1 (length list1 - length list2)) [] 
                     (putAll Yellow (take (length list2) list1) currentStates)

stateOfWordleTypes :: WordleType -> WordleType -> [StateOfLetter]->[StateOfLetter]
stateOfWordleTypes [] _ currentStates= currentStates
stateOfWordleTypes ((letter,positions):t)  list currentStates = stateOfWordleTypes  t list (putStates positions targetPositions currentStates)
      where 
            targetPositions = (getThroughLetter letter list)

statesOfWord :: String -> String ->[StateOfLetter]
statesOfWord playWord targetWord = stateOfWordleTypes (wordToWordleType playWord) (wordToWordleType targetWord) []

addForbiddenLettersToPosition ::Char -> Int ->ForbiddenLetters->ForbiddenLetters
addForbiddenLettersToPosition letter 0 ((position,letters):t)
      | letter `elem` letters = ((position,letters):t)
      | otherwise = ((position, (letters ++ [letter])):t)
addForbiddenLettersToPosition letter  n ((position,letters):t) =
      let updatedTail = addForbiddenLettersToPosition letter (n - 1) t
      in ((position, letters) : updatedTail)

addForbiddenLetters :: String->Int->[StateOfLetter]->LettersToUse->ForbiddenLetters->ForbiddenLetters
addForbiddenLetters [] _ _ _ forbiddenLetters = forbiddenLetters
addForbiddenLetters (letter:rest) position (state:t1) lettersToUse forbiddenLetters
      | state == Yellow = addForbiddenLetters rest (position+1) t1 lettersToUse (addForbiddenLettersToPosition letter position forbiddenLetters)
      | state == Green  = addForbiddenLetters rest (position+1) t1 lettersToUse (foldr (\x acc-> addForbiddenLettersToPosition x position acc) forbiddenLetters [a | a <-allLetters, a/=letter])
      | state == Grey && letter `elem` lettersToUse = addForbiddenLetters rest (position+1) t1  lettersToUse (addForbiddenLettersToPosition letter position forbiddenLetters)
      | otherwise     = addForbiddenLetters rest (position+1) t1 lettersToUse (foldr (\x acc-> addForbiddenLettersToPosition letter x acc) forbiddenLetters [0..((length forbiddenLetters)-1)])

updateForbiddenLetters :: String ->String -> LettersToUse-> ForbiddenLetters ->ForbiddenLetters
updateForbiddenLetters playWord targetWord lettersToUse forbiddenLetters = addForbiddenLetters playWord 0 (statesOfWord playWord targetWord) lettersToUse forbiddenLetters 

addLettersToUse::String->[StateOfLetter]-> LettersToUse->LettersToUse
addLettersToUse [] _ lettersToUse = lettersToUse
addLettersToUse word states lettersToUse = (multisetDiff (map (\x -> word !! x) [pos | pos<-[0.. ((length states)-1)], (states !! pos == Yellow) || (states !! pos == Green)]) lettersToUse) ++ lettersToUse

updateLettersToUse::String->String ->LettersToUse ->LettersToUse
updateLettersToUse playWord targetWord lettersToUse = addLettersToUse playWord (statesOfWord playWord targetWord) lettersToUse 

validateGoodGuessWordleType :: WordleType->ForbiddenLetters->Bool
validateGoodGuessWordleType [] _ = True
validateGoodGuessWordleType ((letter,positions):t1) forbiddenLetters = (not (any (\(position,letters)-> (letter `elem` letters) && (position `elem` positions)) forbiddenLetters)) && validateGoodGuessWordleType t1 forbiddenLetters

validateGoodGuess :: String -> ForbiddenLetters-> LettersToUse -> Bool
validateGoodGuess word forbiddenLetters lettersToUse =  (validateGoodGuessWordleType (wordToWordleType word) forbiddenLetters) && (null (multisetDiff lettersToUse word))

validateGuessLength :: String -> Int -> Bool
validateGuessLength word len = (length word) == len

validateGuessInWordList :: String ->[String] -> Bool
validateGuessInWordList word wordlist = word `elem` wordlist

validateGuessEasy :: String -> ForbiddenLetters-> LettersToUse->Int-> [String] -> String
validateGuessEasy guessWord forbiddenLetters lettersToUse len wordlist
      | not (validateGuessLength guessWord len) =  ("word lenght is not " ++ (show len) ++ " characters")
      | not (validateGuessInWordList guessWord wordlist) = "Word is not in the word list" 
      | not (validateGoodGuess guessWord forbiddenLetters lettersToUse) = "This is contrary to the information you know so far"
      | otherwise = ""
    

validateGuessNormalAndExpert :: String -> Int-> [String]->String
validateGuessNormalAndExpert guessWord len wordlist
      | not (validateGuessLength guessWord len) = ("word lenght is not " ++ (show len) ++ " characters")
      | not (validateGuessInWordList guessWord wordlist) = "Word is not in the word list"
      | otherwise = ""


listOfAllStatesOfWord :: Int -> [[StateOfLetter]]
listOfAllStatesOfWord 0 = [[]]
listOfAllStatesOfWord len = [h:t | h<-[Grey,Yellow,Green], t<-listOfAllStatesOfWord (len-1) ]

genarteFalseStateOfWord :: String -> [String] -> [StateOfLetter] -> ForbiddenLetters -> LettersToUse -> [[StateOfLetter]]
genarteFalseStateOfWord playWord wordlist trueStates forbiddenLetters lettersToUse = 
    [lieStates | 
        lieStates <- (listOfAllStatesOfWord (length playWord)),
        let updatedLetters = addLettersToUse playWord lieStates lettersToUse,
        let updatedForbidden = addForbiddenLetters playWord 0 lieStates updatedLetters forbiddenLetters,
        not (null (possibleWords (length playWord) wordlist updatedForbidden updatedLetters)),
        hasAdiferrence lieStates trueStates
    ]


stringToStateOfLetter :: String -> StateOfLetter
stringToStateOfLetter state 
      | (loweringWord state) == "grey" = Grey
      | (loweringWord state) == "yellow" = Yellow
      | (loweringWord state) == "green" = Green
      | otherwise = Error

listToStateOfWord :: [String] -> [StateOfLetter]
listToStateOfWord  = map stringToStateOfLetter  

possibleWords :: Int ->[String]->ForbiddenLetters->LettersToUse-> [String]
possibleWords len wordlist forbiddenLetters lettersToUse = 
      [possibleWord | possibleWord <- wordlist,
      (validateGoodGuess possibleWord forbiddenLetters lettersToUse) &&  validateGuessLength possibleWord len] 

reduceBySecretWord :: [String]-> Int -> String -> String-> ForbiddenLetters -> LettersToUse -> Int
reduceBySecretWord wordlist len word secretWord forbiddenLetters lettersToUse = (length (possibleWords len wordlist forbiddenLetters lettersToUse)) -(length (possibleWords len wordlist updatedForbidden updatedLetters))
      where 
            updatedLetters = (updateLettersToUse word secretWord lettersToUse)
            updatedForbidden= (updateForbiddenLetters word secretWord updatedLetters forbiddenLetters) 

reduceByAllPossibleSecretWords :: [String] -> Int -> String  -> ForbiddenLetters -> LettersToUse -> Int
reduceByAllPossibleSecretWords wordlist len m forbiddenLetters lettersToUse = foldr (+) 0 reduces
      where
            possWitoutM = [word | word<-poss, word /= m]
            poss= possibleWords len wordlist forbiddenLetters lettersToUse 
            reduces = map (\s-> reduceBySecretWord wordlist len m s forbiddenLetters lettersToUse) possWitoutM
            
getMaxRedueceList :: [String] -> Int -> ForbiddenLetters ->LettersToUse -> [String]
getMaxRedueceList wordlist len forbiddenLetters lettersToUse =  filter (\x -> (reduceByAllPossibleSecretWords wordlist len x forbiddenLetters lettersToUse) == maximumReduce) poss
      where 
            poss= possibleWords len wordlist forbiddenLetters lettersToUse
            maximumReduce = maximum (map (\x -> reduceByAllPossibleSecretWords wordlist len x forbiddenLetters lettersToUse) poss)
