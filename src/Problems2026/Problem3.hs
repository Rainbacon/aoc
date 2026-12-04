module Problems2026.Problem3 (runEasy, runHard) where

import Utils.Parsing
import Utils.Grid
import Utils (distx, disty, mapPos')
import Text.Megaparsec
import Text.Megaparsec.Char
import Data.Void
import qualified Data.Map as M

runEasy :: FilePath -> IO String
runEasy fp = do
    trees <- parseFile parseTrees fp
    let treePos = mapPos' trees
    let onlyTrees = map (filter snd) treePos
    let onlyTreesPos = map (map fst) onlyTrees
    let grid = M.fromList $ concat onlyTrees
    return $ show $ sum $ map (countSquares grid) onlyTreesPos

countSquares :: Grid Bool -> [Point] -> Int
countSquares _ [] = 0
countSquares _ (_:[]) = 0
countSquares grid (p:ps) = length foundSquares + countSquares grid ps
    where candidates = map ((,) p) ps
          foundSquares = filter (checkSquare grid) candidates

checkSquare :: Grid Bool -> (Point, Point) -> Bool
checkSquare grid (p1@(x, y1), p2@(_, y2)) = M.member botLeft grid && M.member botRight grid
    where botLeft = (newx, y1)
          botRight = (newx, y2)
          newx = x + disty p1 p2

runHard :: FilePath -> IO String
runHard _ = return ""

parseTrees :: (Monad m) => ParsecT Void String m [[Bool]]
parseTrees = sepEndBy1 (many parseTree) eol

parseTree :: (Monad m) => ParsecT Void String m Bool
parseTree = (char '.' >> return False) <|> (char '#' >> return True)