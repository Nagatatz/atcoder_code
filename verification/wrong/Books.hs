-- 誤実装。合計が予算にちょうど一致する場合を許さない。
import Data.List (inits)

main :: IO ()
main = do
  [_, _, k] <- map read . words <$> getLine :: IO [Integer]
  as <- map read . words <$> getLine
  bs <- map read . words <$> getLine
  print $ maximum [length a + length b | a <- inits as, b <- inits bs, sum a + sum b < k]
