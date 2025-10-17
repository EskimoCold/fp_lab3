module Interpolation.Newton
  ( newtonInterpolate
  , dividedDifferences
  , evalNewton
  , generateWindowPoints
  ) where

import Types (Point)

dividedDifferences :: [Point] -> [Double]
dividedDifferences pts =
  let xs = map fst pts
      ys0 = map snd pts
      nextLevel ys k =
        [ (ys!!(i+1) - ys!!i) / (xs!!(i+k+1) - xs!!i)
        | i <- [0 .. length ys - 2]
        ]
      build coeffs ys k =
        case ys of
          [] -> reverse coeffs
          _  -> build (head ys : coeffs) (nextLevel ys k) (k+1)
  in case pts of
       [] -> []
       _  -> build [] ys0 0

evalNewton :: [Double] -> [Double] -> Double -> Double
evalNewton xs as x =
  case reverse (zip xs as) of
    [] -> 0
    ((_,a0):rest) -> foldl step a0 rest
  where
    step acc (xi, ai) = ai + (x - xi) * acc

newtonInterpolate :: [Point] -> Double -> Double
newtonInterpolate pts x =
  let xs = map fst pts
      as = dividedDifferences pts
  in evalNewton xs as x

generateWindowPoints :: Double -> Double -> [Point] -> [Double]
generateWindowPoints step lastEmittedX window
  | step <= 0 = []
  | otherwise =
      case window of
        [] -> []
        _  ->
          let xFirst = fst (head window)
              xLast  = fst (last window)
              eps = 1e-12
              startX =
                if lastEmittedX < xFirst - eps
                  then gridAtOrAfter xFirst step
                  else nextGridStrictlyAfter (max lastEmittedX xFirst) step
          in takeWhile (<= xLast) (iterate (+ step) startX)

nextGridStrictlyAfter :: Double -> Double -> Double
nextGridStrictlyAfter x step =
  let k = floor (x / step) + 1 :: Integer
  in fromIntegral k * step

gridAtOrAfter :: Double -> Double -> Double
gridAtOrAfter x step =
  let k = ceiling (x / step) :: Integer
  in fromIntegral k * step

