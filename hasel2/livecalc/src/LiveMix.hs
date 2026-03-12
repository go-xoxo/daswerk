module LiveMix
  ( Point(..)
  , Metrics(..)
  , defaultInputPath
  , resolveInputPath
  , parsePoints
  , computeMetrics
  , renderReport
  ) where

import Data.Char (isDigit)
import Data.List (sort)
import Numeric (showFFloat)

newtype Point = Point { unPoint :: (Integer, Integer) }
  deriving (Eq, Show)

data Metrics = Metrics
  { metricPoints :: Int
  , metricPrimeX :: Int
  , metricPrimeY :: Int
  , metricBothPrime :: Int
  , metricArmTotal :: Double
  , metricArmAverage :: Double
  , metricNormSquareSum :: Integer
  , metricHaselDepth :: Integer
  , metricLargestY :: Integer
  , metricMedianY :: Integer
  } deriving (Eq, Show)

defaultInputPath :: FilePath
defaultInputPath = "..\\artifacts\\github_haskell_xy.tsv"

resolveInputPath :: IO FilePath
resolveInputPath = pure defaultInputPath

parsePoints :: String -> [Point]
parsePoints = foldr step [] . lines
  where
    step line acc =
      case wordsBy (== '\t') line of
        [xText, yText]
          | allDigits xText && allDigits yText -> Point (read xText, read yText) : acc
        _ -> acc
    allDigits [] = False
    allDigits xs = all isDigit xs

computeMetrics :: [Point] -> Metrics
computeMetrics points =
  let count = length points
      xs = [x | Point (x, _) <- points]
      ys = [y | Point (_, y) <- points]
      armLengths = [sqrt (fromIntegral (x * x + y * y)) | Point (x, y) <- points]
      normSquareSum = sum [x * x + y * y | Point (x, y) <- points]
      primeX = length (filter isPrime xs)
      primeY = length (filter isPrime ys)
      bothPrime = length [() | Point (x, y) <- points, isPrime x, isPrime y]
      armTotal = sum armLengths
      armAverage = if count == 0 then 0 else armTotal / fromIntegral count
      sortedYs = sort ys
      medianY = if null sortedYs then 0 else sortedYs !! (length sortedYs `div` 2)
      largestY = if null ys then 0 else maximum ys
      haselDepth = normSquareSum + sum xs + sum ys + fromIntegral (primeX * 7 + primeY * 5 + bothPrime * 3)
   in Metrics
        { metricPoints = count
        , metricPrimeX = primeX
        , metricPrimeY = primeY
        , metricBothPrime = bothPrime
        , metricArmTotal = armTotal
        , metricArmAverage = armAverage
        , metricNormSquareSum = normSquareSum
        , metricHaselDepth = haselDepth
        , metricLargestY = largestY
        , metricMedianY = medianY
        }

renderReport :: FilePath -> [Point] -> Metrics -> String
renderReport inputPath points metrics =
  unlines $
    [ "# Live Mix Report"
    , ""
    , "- source: `" ++ inputPath ++ "`"
    , "- points: `" ++ show (metricPoints metrics) ++ "`"
    , "- prime x: `" ++ show (metricPrimeX metrics) ++ "`"
    , "- prime y: `" ++ show (metricPrimeY metrics) ++ "`"
    , "- both prime: `" ++ show (metricBothPrime metrics) ++ "`"
    , "- arm total: `" ++ fmt (metricArmTotal metrics) ++ "`"
    , "- arm average: `" ++ fmt (metricArmAverage metrics) ++ "`"
    , "- norm square sum: `" ++ show (metricNormSquareSum metrics) ++ "`"
    , "- hasel depth: `" ++ show (metricHaselDepth metrics) ++ "`"
    , "- largest y: `" ++ show (metricLargestY metrics) ++ "`"
    , "- median y: `" ++ show (metricMedianY metrics) ++ "`"
    , ""
    , "## First Points"
    , ""
    , "| x | y | arm | prime x | prime y |"
    , "|---:|---:|---:|:---:|:---:|"
    ] ++ map renderPoint (take 12 points)
  where
    fmt value = showFFloat (Just 4) value ""
    renderPoint (Point (x, y)) =
      "| " ++ show x ++ " | " ++ show y ++ " | " ++ fmt (sqrt (fromIntegral (x * x + y * y)))
        ++ " | " ++ yn (isPrime x) ++ " | " ++ yn (isPrime y) ++ " |"
    yn True = "yes"
    yn False = "no"

isPrime :: Integer -> Bool
isPrime n
  | n < 2 = False
  | n == 2 = True
  | even n = False
  | otherwise = go 3
  where
    go d
      | d * d > n = True
      | n `mod` d == 0 = False
      | otherwise = go (d + 2)

wordsBy :: (Char -> Bool) -> String -> [String]
wordsBy predicate = filter (not . null) . foldr step [[]]
  where
    step ch (segment : rest)
      | predicate ch = [] : segment : rest
      | otherwise = (ch : segment) : rest
    step _ [] = []
