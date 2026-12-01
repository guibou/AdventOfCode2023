module Day12 where

import Data.Text qualified as Text
import Utils
import qualified Data.Text.Encoding as Text
import qualified Data.ByteString.Char8 as BS
import Control.Parallel.Strategies

default (Int)

fileContent = parseContent $(getFile)

parseContent t = do
  ls <- lines . Text.unpack $ t
  let [a, b] = words ls
  pure (Text.pack a, map (read @Int . Text.unpack) $ Text.splitOn "," $ Text.pack b)

pattern Working :: Char
pattern Working = '.'
pattern Broken :: Char
pattern Unknown :: Char
pattern Unknown = '?'
pattern Broken = '#'

{-# COMPLETE Working, Broken, Unknown #-}

pattern Empty = Nothing
pattern c ::: cs = Just (c, cs)

-- * Generics

generateMatchingCombination' :: (Int -> Maybe (Char, Int)) ->
  (Int -> Maybe Int -> [Int] -> Int) ->
  Int ->
  Maybe Int ->
  [Int] ->
  Int
generateMatchingCombination' lookup f a b c = go f a b c
  where
     go _f (lookup -> Empty) Nothing [] = 1
     go _f (lookup -> Empty) (Just 0) [] = 1
     go _f (lookup -> Empty) (Just _) _ = 0
     go _f (lookup -> Empty) Nothing _ = 0
     go f (lookup -> (Working ::: xs)) (Just 0) l = f xs Nothing l
     go f (lookup -> (Working ::: xs)) Nothing l = f xs Nothing l
     go _f (lookup -> (Working ::: _xs)) (Just _) _l = 0
     go _f (lookup -> (Broken ::: _xs)) (Just 0) _l = 0
     go f (lookup -> (Broken ::: xs)) (Just n) l = f xs (Just (n - 1)) l
     go _f (lookup -> (Broken ::: _xs)) Nothing [] = 0
     go f (lookup -> (Broken ::: xs)) Nothing (l : ls) = f xs (Just (l - 1)) ls
     go f (lookup -> (Unknown ::: xs)) Nothing [] = f xs Nothing []
     go f (lookup -> (Unknown ::: xs)) Nothing (l : ls) = do
       f xs Nothing (l : ls) + f xs (Just (l - 1)) ls
     go f (lookup -> (Unknown ::: xs)) (Just 0) l = f xs Nothing l
     go f (lookup -> (Unknown ::: xs)) (Just n) l = f xs (Just (n - 1)) l
    
generateMatchingCombination t = memoFix3 (generateMatchingCombination' lookup) 0
  where
    -- The implementation is a bit convoluted here because we memoise on an
    -- `Int` which represents the offset in the bytestring.
    --
    -- Having a String was super expensive to memoize and lookup, on the other
    -- hand, memoizing an int is free.
    bs = Text.encodeUtf8 t
    lookup index
      | index < BS.length bs = Just (BS.index bs index, index + 1)
      | otherwise = Nothing

-- * FIRST problem

day :: [(Text, [Int])] -> Int
day input = sum $ withStrategy (parListChunk 20 rdeepseq) $ map (\(problem, counts) -> generateMatchingCombination problem Nothing counts) input

-- * SECOND problem

day' input = day (map extendProblem input)

extendProblem (a, b) = (Text.intercalate "?" (replicate 5 a), mconcat $ replicate 5 b)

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
