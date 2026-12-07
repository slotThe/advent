import Util hiding (pNum)
import Text.ParserCombinators.ReadP
import Data.SBV
import Data.SBV.Tuple
import GHC.Float

data Ins = At String AlgReal AlgReal | Off String AlgReal AlgReal String | Bet String String String
  deriving stock (Show)

pLine :: String -> Ins
pLine = pInput $ (Bet <$> pName <* " is between " <*> (pName <* " and ") <*> pName)
             <++ (At <$> (pName <* " is at ") <*> (pNum <* ",") <*> pNum)
             <++ (Off <$> (pName<*" is ") <*> (pNum<*",") <*> (pNum<*" from ") <*> pName)
 where
  pName :: ReadP String
  pName = munch1 isUpper

  pNum :: ReadP AlgReal
  pNum = skipMany "+" *> fmap (fromIntegral . read @Int) (munch1 (\x -> x=='-' || isDigit x))

cheat :: String -> [String] -> [Ins] -> IO (Int, Int)
cheat goal names cns = both (float2Int . realToFrac @AlgReal) . fromJust . getModelValue goal <$>
  sat do
    ns <- traverse (free @(AlgReal,AlgReal)) names
    let g x = ns !! fromJust(elemIndex x names)
    for_ cns $ constrain . \case
      At (g->x)  c d             -> x .== literal (c,d)
      Off (g->x) c d (g->y)       -> x .== y .+ literal (c,d)
      Bet (g->x)     (g->y) (g->z) -> x .== half (y .+ z)
 where
  (.+) :: SBV (AlgReal,AlgReal) -> SBV (AlgReal,AlgReal) -> SBV (AlgReal,AlgReal)
  (.+) (untuple->(a,b)) (untuple->(x,y)) = tuple (a+x, b+y)

  half :: SBV (AlgReal,AlgReal) -> SBV (AlgReal,AlgReal)
  half (untuple->(a,b)) = tuple (a/2, b/2)

main :: IO ()
main = do
  inp <- lines <$> readFile' "../inputs/day07.txt"
  let ns = nubOrd . concat $ map (filter (all isUpper) . words) inp
  print =<< cheat "SHOVEL" ns (map pLine inp)
  print =<< cheat "X"      ns (map pLine inp)
