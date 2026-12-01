module Problems2026.Problem1 (runEasy, runHard) where

import Utils.Parsing
import Text.Megaparsec
import Text.Megaparsec.Char
import Data.Void
import qualified Data.Map.Strict as M
import Data.List

data SortDirection = Asc | Desc

runEasy :: FilePath -> IO String
runEasy fp = do
    input <- parseFile parseIds fp
    let ids = take 3 $ orderedFrequencies input Desc
    return $ show $ product $ map fst ids

frequencies :: [Int] -> M.Map Int Int
frequencies = foldl (\m k -> M.insertWith (+) k 1 m) M.empty

orderedFrequencies :: [Int] -> SortDirection -> [(Int, Int)]
orderedFrequencies xs dir = 
    let freqPairs = sortOn snd $ M.assocs $ frequencies xs
    in case dir of
        Desc -> reverse freqPairs
        Asc -> freqPairs

runHard :: FilePath -> IO String
runHard fp = do
    input <- parseFile parseIds fp
    let ids = take 3 $ orderedFrequencies input Asc
    return $ show $ product $ map fst ids


parseIds :: (Monad m) => ParsecT Void String m [Int]
parseIds = sepEndBy1 parseInt eol
