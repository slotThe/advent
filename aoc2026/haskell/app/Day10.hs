import Coords
import Data.Map.Strict qualified as M
import Util

single :: M.Map Coord Char -> Int
single m = sum [ n | s<-starts, (x,n)<-toList(go s), x`elem`goals  ]
 where
  starts = [ x | (x,c)<-toList m, c=='@' ]
  goals  = [ x | (x,c)<-toList m, c=='S' ]

  go :: Coord -> M.Map Coord Int
  go s = dijkstra [s] (\c -> ((c,0):) . map (,1) . filter (`M.member` m) $ neighbours4 c)

broadcast :: M.Map Coord Char -> Int
broadcast m = head [n | l<-[27,30,40,80,540], (cs,n)<-go l, all (`elem`goals) cs] -- :)
 where
  starts = [ x | (x,c)<-toList m, c=='@' ]
  goals  = [ x | (x,c)<-toList m, c=='S' ]

  go :: Int -> [([Coord],Int)]
  go lim = bfsOn fst [(starts,0)] \(cs,n) ->
    [(ns,n+1) | ns <- transpose $ map (\c -> map (\d -> if d`M.member`m then d else c) (neighbours4 c)) cs
              , n+1+(maximum(map(dists M.!)ns)) <= lim
              ]
   where dists = dijkstra goals (\c -> [(x,1) | x<-neighbours4 c, x`M.member`m])

main :: IO ()
main = do
  inp <- map (M.filter (/='#') . toCoordMap . lines) . splitOn "\n\n" <$> readFile' "../inputs/day10.txt"
  print . product $ map single    inp -- 63951003648
  print . product $ map broadcast inp -- 1214024760
