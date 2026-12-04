import Util

solve :: String -> Int
solve cs = head [ n | n<-[1..length cs], all ((<=1).length.nubOrd.filter(/='?')) . transpose $ chunksOf n cs ]

main :: IO ()
main = do
  inp <- readFile' "../inputs/day04.txt"
  day 4 $ pure (sum (map solve (lines inp)), solve (concat (words inp)))
