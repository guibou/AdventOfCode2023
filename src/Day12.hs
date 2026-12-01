module Day12 where

import Data.Function (fix)
import Data.List
import Data.Text qualified as Text
import Utils

default (Int)

fileContent = parseContent $(getFile)

parseContent t = do
  ls <- lines . Text.unpack $ t
  let [a, b] = words ls
  pure (a, map (read @Int . Text.unpack) $ Text.splitOn "," $ Text.pack b)

data SpringStatus = Working | Broken | Unknown
  deriving (Show)

deriveMemoizable ''SpringStatus

toStatus = map f
  where
    f '.' = Working
    f '#' = Broken
    f '?' = Unknown

-- * Generics

generateMatchingCombination' ::
  ([SpringStatus] -> Maybe Int -> [Int] -> Int) ->
  [SpringStatus] ->
  Maybe Int ->
  [Int] ->
  Int
generateMatchingCombination' _f [] Nothing [] = 1
generateMatchingCombination' _f [] (Just 0) [] = 1
generateMatchingCombination' _f [] (Just _) _ = 0
generateMatchingCombination' _f [] Nothing _ = 0
generateMatchingCombination' f (Working : xs) (Just 0) l = f xs Nothing l
generateMatchingCombination' f (Working : xs) Nothing l = f xs Nothing l
generateMatchingCombination' _f (Working : _xs) (Just _) _l = 0
generateMatchingCombination' _f (Broken : _xs) (Just 0) _l = 0
generateMatchingCombination' f (Broken : xs) (Just n) l = f xs (Just (n - 1)) l
generateMatchingCombination' _f (Broken : _xs) Nothing [] = 0
generateMatchingCombination' f (Broken : xs) Nothing (l : ls) = f xs (Just (l - 1)) ls
generateMatchingCombination' f (Unknown : xs) Nothing [] = f xs Nothing []
generateMatchingCombination' f (Unknown : xs) Nothing (l : ls) = do
  f xs Nothing (l : ls) + f xs (Just (l - 1)) ls
generateMatchingCombination' f (Unknown : xs) (Just 0) l = f xs Nothing l
generateMatchingCombination' f (Unknown : xs) (Just n) l = f xs (Just (n - 1)) l

generateMatchingCombination = memoFix3 generateMatchingCombination'

-- * FIRST problem

day :: _ -> Int
day input = sum $ do
  (idx, (problem, counts)) <- zip [0..] input
  pure $ (\x -> traceShow (idx, x, problem, counts) x) $ (generateMatchingCombination (toStatus problem) Nothing counts)

-- * SECOND problem

day' input = day (map extendProblem input)

extendProblem (a, b) = (intercalate "?" (replicate 5 a), mconcat $ replicate 5 b)

ex =
  parseContent
    [str|???.### 1,1,3
.??..??...?##. 1,1,3
?#?#?#?#?#?#?#? 1,3,1,6
????.#...#... 4,1,1
????.######..#####. 1,6,5
?###???????? 3,2,1
|]

-- started at Tue Dec  1 10:01:21 AM +04 2026
