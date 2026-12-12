{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
import Coords
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Util

type Path = Map Coord (Map Coord Int)

main :: IO ()
main = do
  inp <- fromList . map pRoom . chunksOf 3 . splitOn "\n\n" <$> readFile' "../inputs/day12.txt"
  print $ solve inp
 where
  pRoom :: [String] -> (Char, (Map Coord Char, Map Coord Char))
  pRoom [n,r,m] = (dropWhile(/='"')n !! 1, both (toCoordMap.lines) (r,m))

solve :: Map Char (Map Coord Char, Map Coord Char) -> Int
solve inp = minimum [n | (C 0 _, ex)<-toList (ps M.! 'T'), (C x _, n )<-toList ex, x==sz-1]
 where
  mx = 1 + maximum [x | C x _ <- M.keys . fst $ inp M.! 'T']

  (sz,ps) = foldl' go (1, fromList [('#', M.empty), ('.', fromList [(C 0 0,mempty)])])
                      (M.map snd inp : replicate 9 (M.map fst inp))

  go :: (Int, Map Char Path) -> Map Char (Map Coord Char) -> (Int, Map Char Path)
  go (w,rs) ls = (w*mx, M.map fatten ls)
   where
    fatten l = pth (w*mx) $ fromList
      [ (p+scale, M.mapKeys (scale +) ex)
      | (off, c) <- M.toList l, let scale=off*C w w
      , (p, ex) <- M.toList (rs M.! c)
      ]

  pth :: Int -> Path -> Path
  pth mx grid = fromList
    [ (d, fromList ex)
    | d <- filter door (M.keys grid)
    , let ex = [(x,n) | (x,n)<-toList(dijk d), door x, x/=d]
    , not (null ex)
    ]
   where
    dijk s = dijkstra [s] (\c -> toList (grid M.! c) <> [(n,1) | n<-neighbours4 c, n`M.member`grid])
    door (C x y) = x`elem`[0,mx-1]||y`elem`[0,mx-1]
