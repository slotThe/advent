import Util
import qualified Data.Map.Strict as M

main :: IO ()
main = do
  inp <- map (read @Int) . lines <$> readFile' "../inputs/day01.txt"
  let xs = map fst . sortOn snd . M.toList $ M.fromListWith (+) [(x,1::Int) | x <- inp]
  day 1 . pure $ both (product . take 3) (reverse xs, xs)
