module Interpolation.Linear
  ( interpolateSegment
  , generateSegmentPoints
  ) where

import Types (Point)

interpolateSegment :: Point -> Point -> Double -> [(Double, Double)]
interpolateSegment (x0, y0) (x1, y1) step
  | step <= 0 = []
  | x1 < x0   = []
  | otherwise =
      let dx = x1 - x0
          m  = (y1 - y0) / dx
          eps = 1e-12
          n   = max 0 (floor ((dx / step) + eps) :: Integer)
          xs  = [ x0 + fromIntegral k * step | k <- [0 .. n] ]
      in [ (x, y0 + m * (x - x0)) | x <- xs ]

generateSegmentPoints :: Double -> Double -> Point -> Point -> [Point]
generateSegmentPoints step lastEmittedX (x0, y0) (x1, y1)
  | step <= 0 = []
  | x1 <= x0  = []
  | otherwise =
      let dx = x1 - x0
          m  = (y1 - y0) / dx
          startX = max x0 (nextGridStrictlyAfter (max lastEmittedX x0) step)
          xs = takeWhile (<= x1) $ iterate (+ step) startX
      in [ (x, y0 + m * (x - x0)) | x <- xs ]

nextGridStrictlyAfter :: Double -> Double -> Double
nextGridStrictlyAfter x step =
  let k = floor (x / step) + 1 :: Integer
  in fromIntegral k * step
