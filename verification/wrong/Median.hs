-- 誤実装。除いた位置にかかわらず、元の列の下側の中央の値を返す。
import Data.List (sort)

main :: IO ()
main = do
  n <- readLn
  xs <- map read . words <$> getLine :: IO [Int]
  let lower = sort xs !! (n `div` 2 - 1)
  mapM_ print (replicate n lower)
