import Control.Exception (Exception, throwIO, try)
import Control.Monad (forM_, unless, void)
import Data.List (inits, sort)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), die)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Test.QuickCheck (Gen, chooseInt, vectorOf)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

seed, trials :: Int
seed = 20261229
trials = 32

data Example = Example {input, expected, transformed :: String}

row :: [Int] -> String
row = unwords . map show

-- 元の列の中央2値を使わず、位置ごとに削除して並べ直す。
median :: [Int] -> Example
median xs = Example (render xs) (unlines answers) (render (reverse xs))
  where
    render ys = unlines [show (length ys), row ys]
    answers =
      [ show (sort rest !! (length rest `div` 2))
      | i <- [0 .. length xs - 1]
      , let rest = take i xs ++ drop (i + 1) xs
      ]

-- 空を含む全接頭辞対について合計を一から求める。
books :: Int -> [Int] -> [Int] -> Example
books k as bs = Example (render as bs) (show best ++ "\n") (render bs as)
  where
    render xs ys = unlines [row [length xs, length ys, k], row xs, row ys]
    best = maximum [length a + length b | a <- inits as, b <- inits bs, sum a + sum b <= k]

medianGen, booksGen :: Gen Example
medianGen = do
  half <- chooseInt (1, 6)
  median <$> vectorOf (2 * half) (chooseInt (1, 9))
booksGen = books <$> chooseInt (1, 40) <*> stack <*> stack
  where
    stack = do
      n <- chooseInt (1, 7)
      vectorOf n (chooseInt (1, 12))

-- 手計算した出力で、境界例に対するオラクル自体も検査する。
medianEdges, booksEdges :: [(Example, String)]
medianEdges =
  [ (median [1, 2], "2\n1\n")
  , (median [1000000000, 1], "1\n1000000000\n")
  , (median [7, 7], "7\n7\n")
  , (median [8, 2, 9, 1], "2\n8\n2\n8\n")
  , (median [1, 5, 5, 9], "5\n5\n5\n5\n")
  ]
booksEdges =
  [ (books 1 [1] [2], "1\n")
  , (books 1 [2] [3], "0\n")
  , (books 3 [9] [1, 2], "2\n")
  , (books 8 [2, 3] [1, 2], "4\n")
  , (books 4 [4, 1] [4, 1], "1\n")
  , (books 8 [2, 6] [1, 1, 1], "4\n")
  , (books 1000000000 [1000000000] [999999999, 1], "2\n")
  ]

-- 意図的な誤実装でも、正常終了した上での出力差だけを検出とする。
newtype Mismatch = Mismatch String deriving (Show)
instance Exception Mismatch

check :: FilePath -> String -> String -> String -> IO String
check exe label stdinText want = do
  result <- timeout 5000000 (readProcessWithExitCode exe [] stdinText)
  let context = label ++ " input=" ++ show stdinText
  case result of
    Nothing -> die (context ++ " timeout")
    Just (ExitFailure code, _, err) ->
      die (context ++ " exit=" ++ show code ++ " stderr=" ++ show err)
    Just (ExitSuccess, actual, _) -> do
      unless (actual == want) $
        throwIO (Mismatch (context ++ " expected=" ++ show want ++ " actual=" ++ show actual))
      pure actual

suite :: String -> FilePath -> FilePath -> [(Example, String)]
      -> Gen Example -> (String -> String) -> IO ()
suite name original wrong edges gen transformOutput = do
  let label = name ++ " seed=" ++ show seed
      generated = unGen (vectorOf trials gen) (mkQCGen seed) 0
      cases = map fst edges ++ generated
      verify role exe = forM_ (zip [1 :: Int ..] cases) $ \(i, example) -> do
        let tag = label ++ " " ++ role ++ " case=" ++ show i
        actual <- check exe tag (input example) (expected example)
        void $ check exe (tag ++ " transformed") (transformed example) (transformOutput actual)
  forM_ edges $ \(example, manual) ->
    unless (expected example == manual) $
      die (label ++ " oracle mismatch input=" ++ show (input example)
        ++ " manual=" ++ show manual ++ " oracle=" ++ show (expected example))
  baseline <- try (verify "original" original)
  case baseline of
    Left (Mismatch msg) -> die ("FAIL " ++ msg)
    Right () -> putStrLn $ "PASS " ++ label ++ " boundary=" ++ show (length edges)
      ++ " generated=" ++ show (length generated) ++ " metamorphic=" ++ show (length cases)
  mutant <- try (verify "wrong" wrong)
  case mutant of
    Left (Mismatch msg) -> putStrLn ("KILLED " ++ msg)
    Right () -> die ("SURVIVED " ++ label)

main :: IO ()
main = do
  [medianExe, booksExe, wrongMedian, wrongBooks] <- getArgs
  suite "ABC094 C" medianExe wrongMedian medianEdges medianGen (unlines . reverse . lines)
  suite "ABC172 C" booksExe wrongBooks booksEdges booksGen id
