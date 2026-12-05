import Util
import Debug.Trace

data Button = App Int | Mul Int | Div Int | Rep Char Char | Oct | Del
  deriving stock (Read,Show,Eq,Ord)

sim :: [Button] -> [[Int]]
sim bs = (go [0])
 where
  go :: [Int] -> [[Int]]
  go ns = x : go x where x = nubOrd [eval b n | b<-bs, n<-ns]

  eval :: Button -> Int -> Int
  eval btn dpy =
    let r = (\x -> if 4 < length(show x) then dpy else x) case btn of
                  App x   -> dpy*10 + x
                  Mul x   -> dpy * x
                  Div x   -> dpy `div` x
                  Rep x y -> read $ map (\a -> if x==a then y else a) ds
                  Oct     -> toOct dpy
                  Del     -> fromMaybe 0 . readMaybe $ dropEnd 1 ds
    in trace (show btn <> " . " <> show dpy <> " . " <> show r <> "\n") r
   where ds = show dpy

  toOct :: Int -> Int
  toOct x = if x<8 then x else let (d,m)=x`divMod`8 in 10*toOct d + m

parse :: String -> Button
parse = \case '[':x:"]"->App (r x); '[':'*':x:"]"->Mul (r x); '[':'/':x:"]"->Div (r x);
              '[':x:'-':'>':y:"]"->Rep x y; "[oct]"->Oct; _->Del
 where r :: Char -> Int = read.(:[])

main :: IO ()
main = do
  inp <- map sum. sim . map parse . words <$> readFile' "../inputs/day05.txt"
  day 5 $ pure (inp!!2, snd . fromJust . find (uncurry(==)) $ (zip<*>tail) inp)
