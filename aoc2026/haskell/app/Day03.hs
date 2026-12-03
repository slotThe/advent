import Util
import Coords (Coord(..))
import qualified Coords as C
import qualified Data.Map.Strict as M
import Data.Set (Set)
import qualified Data.Set as S

main :: IO ()
main = do
  inp <- S.fromList . map fst . toList . M.filter(== '#') . C.toCoordMap . lines <$> readFile' "../inputs/day03.txt"
  day 3 . pure . both (length . filter id) $
    ( [ isSquare inp p (C n 0) | p<-toList inp          , n<-[1..length(inp)] ]
    , [ isSquare inp p (q-p)   | p:qs<-tails(toList inp), q<-qs               , C.y p < C.y q ] )

isSquare :: Set Coord -> Coord -> Coord -> Bool
isSquare s p q = (p+q) `S.member` s && (p+lq) `S.member` s && (p+q+lq) `S.member` s
 where lq = C (-C.y q) (C.x q)
