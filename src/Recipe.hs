module Recipe where

import Text.ParserCombinators.ReadP as RP

-- Time offset definition and parser

data Time = Time Int Int deriving (Eq, Show)

-- add times in 24-hour format with no care for rollover
addTime :: Time -> Time -> Time
addTime (Time h1 m1) (Time h2 m2) = let
  hours = mod (h1 + h2) 24
  total_mins = m1 + m2
  final_mins = mod total_mins 60
  extra_hours = div total_mins 60
  final_hours = hours + extra_hours
  in Time final_hours final_mins

printTime :: Time -> String
printTime (Time h m) = (show h) ++ ":" ++ (show m)

-- parser helper functions
count_upto :: (Eq t, Num t) => t -> ReadP a -> ReadP [a]
count_upto 0 _ = pure []
count_upto b p = ((:) <$> p <*> count_upto (b-1) p) +++ pure []

count_between :: Int -> Int -> ReadP a -> ReadP [a]
count_between a b p = (++) <$> count a p <*> count_upto (b - a) p

digit :: ReadP Char
digit =
    satisfy (\ch -> ch >= '0' && ch <= '9')

-- parse a time into our datatype
parseTime :: ReadP Time
parseTime = do
  h <- fmap read (count_between 1 2 digit)
  _ <- satisfy (\ch -> ch == ':' || ch == ' ')
  m <- fmap read (count 2 digit)
  return (Time h m)

-- "Instruction" definition and offset

data Step = Step Time String deriving (Eq, Show)

getStepTime :: Step -> Time
getStepTime (Step t _) = t

getStepWords :: Step -> String
getStepWords (Step _ w) = w

-- parse an instruction step
parseStep :: ReadP Step
parseStep = do
  skipSpaces
  t <- parseTime
  skipSpaces
  instruction <- between (satisfy (== '"')) (satisfy (== '"'))
    (many (satisfy (/= '"')))
  skipSpaces
  return (Step t instruction)

-- Ingredient listing

data Ingredient = Ingredient String Float deriving (Eq, Show)

parseIngredient :: ReadP Ingredient
parseIngredient = do
  name <- manyTill (satisfy (/= ':')) (satisfy (== ':'))
  skipSpaces
  perc <- fmap read $ manyTill (satisfy (/= '%')) (satisfy (== '%'))
  skipSpaces
  return (Ingredient name perc)

getPerc :: Ingredient -> Float
getPerc (Ingredient _ b) = b

getName :: Ingredient -> String
getName (Ingredient n _ ) = n

-- Final recipe type

data Recipe = Recipe [Ingredient] [Step] deriving (Eq, Show)

parseRecipe :: ReadP Recipe
parseRecipe = do
  ingredients <- manyTill parseIngredient (string "***")
  skipSpaces
  steps <- manyTill parseStep eof
  return (Recipe ingredients steps)

getIngredients :: Recipe -> [Ingredient]
getIngredients (Recipe xs _) = xs

getSteps :: Recipe -> [Step]
getSteps (Recipe _ xs) = xs
