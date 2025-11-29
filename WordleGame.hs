module WordleGame where

import WordleFunctions
import BasicFunctions
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Random 

data State = HomeScreen | Game | 
    HelperHomeScreen| Helper String Int ForbiddenLetters LettersToUse | HelperDetectedContradiction | HelperInvalidAnswer String Int ForbiddenLetters LettersToUse Int| HelperWin |
    Difficulty String |
    Easy String ForbiddenLetters LettersToUse Int [StateOfLetter] | Normal String Int [StateOfLetter] | Expert String ForbiddenLetters LettersToUse Int Bool [StateOfLetter]| 
    Invalid State | Lose String | Win | Exit |NewGame
    deriving (Eq,Show)
    
stringToState :: String -> String ->State-> State
stringToState answer targetWord lastState
    | answer == "game"   = Game
    | answer == "helper" = HelperHomeScreen
    | answer == "easy"   = Easy targetWord (forbiddenLettersStart (length targetWord)) [] 6 []
    | answer == "normal" = Normal targetWord 6 []
    | answer == "expert" = Expert targetWord (forbiddenLettersStart (length targetWord)) [] 6 True []
    | answer == "yes"    = HomeScreen
    | answer == "no"     = Exit
    | otherwise           = Invalid lastState

printStates :: [StateOfLetter] -> IO ()
printStates states = do
    putStrLn (unwords (map show states)) 

main:: IO ()

main= do
    wordlistHelper<- wordList "helper.txt"
    wordlist<- wordList "valid-wordle-words.txt"
    loop HomeScreen wordlist wordlistHelper
    

loop :: State -> [String]-> [String]-> IO()
loop state wordlist wordlistHelper
    | state == HomeScreen = do
        putStrLn "What mode do you want to play(game/helper)"
        
        answer<-getAnswer
        if (not (answer `elem` ["game","helper"] ))
            then do 
                putStrLn "Inavlid mode. Choose again"
                loop HomeScreen wordlist wordlistHelper
            else do
            let newState = (stringToState answer "" HomeScreen) 
            loop newState wordlist wordlistHelper

    | state == Game  = do
        putStrLn "Insert length"
        len<- getInt
        currentTime<-getPOSIXTime
        let targetWord = generateWords len wordlist (round (currentTime * 1000) :: Int)
        if (length targetWord)  /= len
            then do
                putStrLn targetWord
                loop Game wordlist wordlistHelper
            else do
                -- putStrLn ("The word is " ++ targetWord) -- Това е допълнение понеже има сложни думи, които трудно се познават и се изпритнтва за по-лесно тестване
                loop (Difficulty targetWord) wordlist wordlistHelper

    | state == HelperHomeScreen = do
        putStrLn "Insert length of the word we search"
        len<- getInt
        currentTime<-getPOSIXTime
        let randomValue = fst (random (mkStdGen (round (currentTime * 1000) :: Int)))
        loop (helper "" wordlistHelper len (forbiddenLettersStart len) [] [] randomValue) wordlist wordlistHelper

    | Helper playWord len forbiddenLetters lettersToUse <-state = do
        putStrLn "Is this your word"
        putStrLn playWord
        input <- getLine 
        let list = words input
        let states = listToStateOfWord list  
        currentTime<-getPOSIXTime
        let randomValue = fst (random (mkStdGen (round (currentTime * 1000) :: Int)))
        if ((Error `elem` states) || ((length states) /= len))
            then loop (HelperInvalidAnswer playWord len forbiddenLetters lettersToUse randomValue) wordlist wordlistHelper
            else loop (helper playWord wordlistHelper len forbiddenLetters lettersToUse states randomValue) wordlist wordlistHelper

    | HelperInvalidAnswer playWord len forbiddenLetters lettersToUse randomValue <-state = do
        putStrLn "Invalid information try again"
        input <- getLine 
        let list = words input
        let states = listToStateOfWord list
        if ((Error `elem` states) || ((length states) /= len))
            then loop (HelperInvalidAnswer playWord len forbiddenLetters lettersToUse randomValue) wordlist wordlistHelper
            else loop (helper playWord wordlistHelper len forbiddenLetters lettersToUse states randomValue) wordlist wordlistHelper

    | state == HelperDetectedContradiction = do
        putStrLn "There is contradiction in the information you gave me"
        loop NewGame wordlist wordlistHelper
    | state == HelperWin = do
        putStrLn "I win :)"
        loop NewGame wordlist wordlistHelper
    | Difficulty targetWord <- state = do
        putStrLn "Insert difficulty(easy, normal, expert)"
        answer<-getAnswer
        if(answer `elem` ["easy", "normal" ,"expert"])
            then loop (stringToState answer targetWord (Difficulty targetWord)) wordlist wordlistHelper
            else do
                putStrLn "Invalid difficulty" 
                loop (Difficulty targetWord) wordlist wordlistHelper

    | Easy targetWord forbiddenLetters lettersToUse attempts states<- state = do
        if(null states)
            then putStr ""
            else printStates states
        putStrLn "Insert word"
        answer<-getAnswer
        let error = validateGuessEasy answer forbiddenLetters lettersToUse (length targetWord) wordlist 
        if error /= ""
            then do 
                putStrLn error
                loop (Easy  targetWord forbiddenLetters lettersToUse attempts []) wordlist wordlistHelper
            else loop (easy answer targetWord forbiddenLetters lettersToUse attempts) wordlist wordlistHelper

    | Normal targetWord attempts states <-state      = do 
        if(null states)
            then putStr ""
            else printStates states
        putStrLn "Insert word"
        answer<-getAnswer
        let error = validateGuessNormalAndExpert answer (length targetWord) wordlist 
        if error /= ""
            then do 
                putStrLn error
                loop (Normal  targetWord attempts []) wordlist wordlistHelper
            else loop (normal answer targetWord attempts) wordlist wordlistHelper

    | Expert targetWord forbiddenLetters lettersToUse attempts lie states <- state = do
        if(null states)
            then putStr ""
            else printStates states
        putStrLn "Insert word"
        answer<-getAnswer 
        currentTime<-getPOSIXTime
        let toLie = fst (random (mkStdGen (round (currentTime * 1000) :: Int)))
        let error = validateGuessNormalAndExpert answer (length targetWord) wordlist 
        if error /= ""
            then do 
                putStrLn error
                loop (Expert  targetWord forbiddenLetters lettersToUse attempts True []) wordlist wordlistHelper
            else loop (expert wordlist answer targetWord forbiddenLetters lettersToUse attempts lie toLie) wordlist wordlistHelper

    | state == Win = do
        putStrLn "Congratulations! You guessed the word correctly!"
        loop NewGame wordlist wordlistHelper
    | Lose targetWord <-state =do 
        putStrLn ("You lost :( - The correct word is: " ++ targetWord ++ ".")
        loop NewGame wordlist wordlistHelper

    | state == Exit = return()

    | state == NewGame = do 
        putStrLn "Do you want to play again?(yes/no)"
        answer<-getAnswer
        loop (stringToState answer "" NewGame) wordlist wordlistHelper

    | Invalid lastState <- state = do 
        putStrLn "Invalid answer.Try again"
        loop lastState wordlist wordlistHelper


    | otherwise =  do 
        putStrLn "Non-recognisable Error"
        return () 

        
--Важно е навсякъде да първо да обновим LettersToUseу, след което с новите LettersToUse да обновим ForbiddenLetters
--Пример с думата "doody". ако на мястото на първото d e зелено или жълто, а на второто - сиво

easy::String-> String ->ForbiddenLetters-> LettersToUse-> Int -> State
easy playWord targetWord forbiddenLetters lettersToUse attempts
    | attempts <= 0 = Lose targetWord
    | playWord == targetWord = Win
    | otherwise = Easy targetWord updatedForbidden updatedLetters (attempts - 1) (statesOfWord playWord targetWord)
    where
        updatedLetters = (updateLettersToUse playWord targetWord lettersToUse)
        updatedForbidden= (updateForbiddenLetters playWord targetWord updatedLetters forbiddenLetters) 

normal::String-> String ->Int -> State
normal playWord targetWord attempts
    | attempts <= 0 = Lose targetWord
    | playWord == targetWord = Win
    | otherwise = Normal targetWord (attempts - 1) (statesOfWord playWord targetWord)

expert::[String]->String-> String -> ForbiddenLetters -> LettersToUse ->Int->Bool->Int-> State
expert wordlist playWord targetWord forbiddenLetters lettersToUse attempts lie toLie 
    | attempts <= 0 = Lose targetWord
    | playWord == targetWord = Win
    | lie && ((toLie `mod` 2) == 1) && (not (null falseStatesOfWord)) = Expert targetWord forbiddenLetters lettersToUse (attempts - 1) False (at falseStatesOfWord 5)
    | otherwise =  Expert targetWord updatedForbidden updatedLetters (attempts - 1) lie (statesOfWord playWord targetWord)
    where 
        falseStatesOfWord = genarteFalseStateOfWord playWord wordlist (statesOfWord playWord targetWord) forbiddenLetters lettersToUse
        updatedLetters = (updateLettersToUse playWord targetWord lettersToUse)
        updatedForbidden= (updateForbiddenLetters playWord targetWord updatedLetters forbiddenLetters) 
        

helper :: String->[String]->Int->ForbiddenLetters->LettersToUse->[StateOfLetter]-> Int -> State
helper lastWordPlayed wordlist len forbiddenLetters lettersToUse givenStates randomValue
    | (null (possibleWords len wordlist updatedForbidden updatedLetters)) = HelperDetectedContradiction
    | (all (\x-> x==Green) givenStates) && (givenStates /=[]) = HelperWin
    | otherwise = Helper bestWord len updatedForbidden updatedLetters
    where 
        bestWord = at (getMaxRedueceList wordlist len updatedForbidden updatedLetters) randomValue
        updatedLetters = addLettersToUse lastWordPlayed givenStates lettersToUse
        updatedForbidden = addForbiddenLetters lastWordPlayed 0 givenStates updatedLetters forbiddenLetters
       