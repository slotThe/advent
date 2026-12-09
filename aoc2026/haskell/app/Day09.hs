{-# LANGUAGE NoOverloadedStrings #-}
{-# OPTIONS_GHC -Wno-type-defaults -Wno-missing-local-signatures -Wno-incomplete-patterns -Wno-incomplete-uni-patterns #-}
import Util
import Coords
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Map.Strict (Map)

blocked,connected :: Map Coord Char -> Coord -> Dim4 -> Bool
blocked   m k v = case (v, m M.! move k v) of (U,x)->x`elem`"#-LJ"; (R,x)->x`elem`"#|FL"; (D,x)->x`elem`"#-7F"; (L,x)->x`elem`"#|7J"
connected m k v = case (v, m M.! move k v) of (U,x)->x`elem`"|F7" ; (R,x)->x`elem`"-7J" ; (D,x)->x`elem`"L|J" ; (L,x)->x`elem`"LF-"

tr2Dim :: Char -> [Dim4]
tr2Dim = \case '.'->[]; '#'->[]; '-'->[R,L]; '|'->[U,D]; 'F'->[R,D]; '7'->[D,L]; 'L'->[U,R]; 'J'->[U,L]

solve :: [Coord] -> Map Coord Char -> Map Coord Char
solve broken m = converge (go broken) m
 where
  go [] m = m
  go (b:bs) m
    | '.' /= m M.! b = go bs m
    | x/='.'         = go bs (M.insert b x m) -- 2 blocked
    | y/='.'         = go bs (M.insert b y m) -- 2 connected
    | otherwise     = go bs m
   where
    x = case filter (blocked m b) [U,R,D,L] of
          [U,D]->'-'; [U,R]->'7'; [U,L]->'F'; [R,D]->'J'; [R,L]->'|'; [D,L]->'L'; _->'.'
    y = case filter (connected m b) [U,R,D,L] of
          [U,D]->'|'; [U,R]->'L'; [U,L]->'J'; [R,D]->'F'; [R,L]->'-'; [D,L]->'7'; _->'.'

solve2 :: [Coord] -> Map Coord Char -> Map Coord Char
solve2 = head .: go
 where
  -- Segment into connected components and immediately discard if the added
  -- segment connects the same connected component.
  go []     m = [m]
  go (b:bs) m =
    concatMap
      (go bs . \p -> M.insert b p m)
      [ p | p<-"-|F7LJ"
          -- trace fits into socket
          , let ds = filter (\d -> '.'==m M.! move b d || connected m b d) [U,R,D,L]
          , all (`elem`ds) (tr2Dim p)
          -- no wrong connection, like - where | is above is
          , not . any (connected m b) . foldr delete [U,R,D,L] $ tr2Dim p
          -- connects new areas, unless we're done
          , null bs || connectNew m p b ]

  connectNew :: Map Coord Char -> Char -> Coord -> Bool
  connectNew m c x = a `S.notMember` ff b
   where
    [a,b] = map (move x) (tr2Dim c)

    ff :: Coord -> S.Set Coord
    ff start = go [(start, 0)] mempty
     where
      go []         seen = seen
      go ((x,n):xs) seen
       | x `S.member` seen = go xs seen
       | otherwise         = go (xs ++ map ((,n+1).move x) (tr2Dim (m M.! x))) (S.insert x seen)

count :: Map Coord Char -> Int
count = sum . map (\(C x y, c) -> (1+(x-1)*1000+(y-1)) * case c of '|'->2; '-'->3; 'F'->5; '7'->7; 'L'->11; 'J'->13)
      . filter ((`notElem`".#").snd) . toList

main :: IO ()
main = do
  inp <- lines <$> readFile' "../inputs/day09.txt"
  let block = take (2 + length (head inp)) $ repeat '#'
  let grid = toCoordMap $ block : map (\l -> '#':l<>"#") inp <> [block]

  let sol = solve [c | (c,x)<-toList grid, x=='.'] grid
  print $ count $ sol -- 7949369805

  let sol2 = solve2 [c | (c,x)<-toList sol, x=='.'] sol
  print $ count sol2 -- 8699156735
