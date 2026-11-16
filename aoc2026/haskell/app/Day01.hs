main :: IO ()
main = do
  putStr =<< readFile "../inputs/day01.txt"
