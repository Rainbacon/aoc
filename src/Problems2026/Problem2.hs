module Problems2026.Problem2 (runEasy, runHard) where

import Utils.Parsing
import qualified Data.Map.Strict as M

runEasy :: FilePath -> IO String
runEasy fp = do
    instructions <- parseFast id fp
    return $ show $ runInstructions (ensureRedStart instructions) buildSteps

ensureRedStart :: String -> String
ensureRedStart xs | head xs == 'r' = xs
                  | otherwise = 'r':xs

buildSteps :: M.Map (Char, Char) Int
buildSteps = M.fromList kvs
    where rainbow = "roygbv"
          indexed = zip rainbow [0..]
          kvs = (map calc indexed) <*> indexed
          calc (c1, i1) (c2, i2) | c1 == c2 = ((c1, c2), 6)
                                 | otherwise = ((c1, c2), (i2 - i1 + 6) `mod` 6)

runInstructions :: String -> M.Map (Char, Char) Int -> Int
runInstructions [] _ = 0
runInstructions (_:[]) _ = 0
runInstructions (x:y:xs) steps = case M.lookup (x, y) steps of
    Nothing -> error ("step" ++ show (x, y) ++ " does not exist")
    (Just i) -> i + runInstructions (y:xs) steps

runHard :: FilePath -> IO String
runHard fp = do
    raw <- parseFast id fp
    let instructions = 'r':raw
    return $ show $ runInstructions (rearrange instructions) buildSteps

frequencies :: String -> M.Map Char Int
frequencies = foldl (\m k -> M.insertWith (+) k 1 m) M.empty

rearrange :: String -> String
rearrange ins = foldl (\s c -> s ++ (replicate (M.findWithDefault 0 c freqs)) c) [] "rvbgyo"
    where freqs = frequencies ins