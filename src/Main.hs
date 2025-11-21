module Main where

import System.Environment as E
import Text.ParserCombinators.ReadP
import Recipe
import System.Exit (exitFailure)
import Data.Data (ConstrRep(FloatConstr))

-- calculate what scale our calculations should be to. Always include
-- flour (possibly minus levain).
yieldToScale :: [Ingredient] -> Float -> Float -> Float -> Float
yieldToScale xs loafWeight loafNumber levainPerc = let
  perc = foldl (\b ing -> b + getPerc ing) 0.0 xs
  perc' = perc + 100.0 - levainPerc
  goalWeight = loafWeight * loafNumber * 1.01 -- loss of 1%, fixed.
  in goalWeight / perc'

printSteps :: [Step] -> Time -> IO ()
printSteps steps start = let
  actions = printSteps' steps start []
  in sequence_ $ reverse actions

printSteps' :: [Step] -> Time -> [IO ()] -> [IO ()]
printSteps' (x:xs) start c = let
  newTime = addTime start (getStepTime x)
  thunk = putStrLn $ printTime newTime ++ ": " ++ getStepWords x
  in printSteps' xs newTime (thunk : c)
printSteps' [] _ c = c

printIngredients' :: [Ingredient] -> Float -> [IO ()]
printIngredients' xs scale = map (putStrLn .
                                  (\ing -> getName ing
                                           ++ ": "
                                           ++ show (scale * getPerc ing)
                                           ++ "g")) xs
  --map putStrLn $ map (\ing -> scale * getPerc ing) xs

printIngredients :: [Ingredient] -> Float -> IO ()
printIngredients xs scale = sequence_ $ reverse $ printIngredients' xs scale


main :: IO ()
main = do
  args <- E.getArgs
  -- confirm the environment isn't insane
  if null args then exitFailure else do
    str <- readFile $ head args

    -- do the scaling thing
    putStrLn "How many loaves do you want?"
    loafNum' <- getLine
    let loafNum = read loafNum' :: Float
    putStrLn "How much should each loaf weigh?"
    loafWeight' <- getLine
    let loafWeight = read loafWeight' :: Float

    -- parse the actual file
    let parse' = readP_to_S parseRecipe str
    if null parse' then exitFailure else do
      let parse = fst $ head $ parse'
      let steps = getSteps parse
      let ings = getIngredients parse
      -- do the masses thing
      let scale = yieldToScale ings loafNum loafWeight 0 -- do levain later
      printIngredients ings scale
      putStrLn "\nInstuctions\n"

      -- do time step thing
      printSteps steps (Time 0 0)
