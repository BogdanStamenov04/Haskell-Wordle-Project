module BasicFunctions where
import Data.Char (ord, chr)
import Data.List (delete)
import System.Random 


wordList:: String->IO [String]
wordList fileName = do
  content<-readFile fileName
  return  (words content)

allLetters::[Char]
allLetters=['a'..'z']

loweringCase :: Char->Char
loweringCase c
  | c `elem` ['A'..'Z'] = chr (ord c + (ord 'a') - (ord 'A'))  
  | otherwise            = c                

loweringWord :: String -> String
loweringWord word = map loweringCase word

takeLastk :: [a]->Int->[a]
takeLastk [] _ = []
takeLastk l k 
  | length l <= k = l
  | otherwise = takeLastk (tail l) k 
at::[a]->Int->a
at [x] _ = x
at (h:t) position  
  | position == 0 = h
  | otherwise = at t (position-1)  
put::a->Int->[a]->[a]
put x _ [] =[x]
put x 0 list = x:list
put x n (h:t)= h:put x (n-1) t

putAll::a->[Int]->[a]->[a]
putAll x [] l = l
putAll x (h:t) l = putAll x t (put x h l)

generateWords ::  Int->[String]->Int->String
generateWords len wordslist seed = if null suitableWords 
  then "No words of length " ++ (show len)  ++ " were found."
  else suitableWords !! (index `mod` (length suitableWords))
  where 
    suitableWords = [word | word <- wordslist, length word == len]
    index = fst (random (mkStdGen seed))

multisetDiff :: Eq a => [a]->[a]->[a]
multisetDiff [] _ =[]
multisetDiff l [] = l
multisetDiff l1 (h2:t2) = multisetDiff (delete h2 l1) t2

getInt :: IO Int
getInt = do 
  line <- getLine
  if (any (\x-> not (x `elem` ['0'..'9'])) line)
    then do 
      putStrLn "Invalid length. Try again."
      getInt
    else return (read line)

getAnswer :: IO String
getAnswer = do
  answer<-getLine
  let correctAnswer = loweringWord answer 
  return correctAnswer

hasAdiferrence :: Eq a => [a]->[a]->Bool
hasAdiferrence [] _ = False
hasAdiferrence _ [] = False
hasAdiferrence (h1:t1) (h2:t2) = (h1 /= h2) || hasAdiferrence t1 t2 