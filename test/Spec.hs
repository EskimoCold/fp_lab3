import Test.Hspec
import Test.QuickCheck

import qualified Interpolation.Linear as L
import qualified Interpolation.Newton as N

main :: IO ()
main = hspec $ do
  describe "Linear.interpolateSegment" $ do
    it "returns endpoints when step equals segment length" $ do
      let pts = L.interpolateSegment (0,0) (1,1) 1
      pts `shouldBe` [(0,0),(1,1)]

    it "monotone x and y on increasing line" $ do
      let pts = L.interpolateSegment (0,0) (2,2) 0.5
      map fst pts `shouldBe` [0,0.5,1,1.5,2]
      map snd pts `shouldBe` [0,0.5,1,1.5,2]

    it "empty for non-positive step" $ do
      L.interpolateSegment (0,0) (1,1) 0 `shouldBe` []

  describe "Linear.generateSegmentPoints" $ do
    it "starts strictly after last emitted x" $ do
      let pts = L.generateSegmentPoints 0.5 0.0 (0,0) (2,2)
      map fst pts `shouldBe` [0.5,1.0,1.5,2.0]

  describe "Newton.dividedDifferences and eval" $ do
    it "exact for linear function" $ do
      let window = [(0,0),(2,2)]
      N.newtonInterpolate window 1 `shouldBe` 1

    it "exact for quadratic on its nodes and between" $ do
      -- f(x) = x^2
      let window = [(0,0),(1,1),(2,4)]
      N.newtonInterpolate window 0 `shouldBeApprox` 0
      N.newtonInterpolate window 1 `shouldBeApprox` 1
      N.newtonInterpolate window 2 `shouldBeApprox` 4
      N.newtonInterpolate window 1.5 `shouldBeApprox` 2.25

  describe "Newton.generateWindowPoints" $ do
    it "grid inside window inclusive" $ do
      let negInfinity = -(1 / 0)
      let xs = N.generateWindowPoints 0.5 negInfinity [(0,0),(2,4),(4,16)]
      xs `shouldBe` [0,0.5,1.0,1.5,2.0,2.5,3.0,3.5,4.0]

  describe "Properties" $ do
    it "linear interpolation equals true value on endpoints" $ property $ \x0 x1 ->
      (x1 > x0 && x1 - x0 < 1000) ==> 
        let y0 = 2*x0 + 3
            y1 = 2*x1 + 3
            pts = L.interpolateSegment (x0,y0) (x1,y1) (x1 - x0)
        in not (null pts) &&
           let first = head pts
               lastP = last pts
           in approxPoints [first] [(x0,y0)] && approxPoints [lastP] [(x1,y1)]

    it "newton with 2 points equals line between points" $ property $ \x0 x1 x ->
      (x1 > x0) ==> 
        let y0 = 5*x0 - 7
            y1 = 5*x1 - 7
            w = [(x0,y0),(x1,y1)]
            y = N.newtonInterpolate w x
            m = (y1 - y0) / (x1 - x0)
        in approx y (y0 + m * (x - x0))

-- helpers for approximate equality
epsilon :: Double
epsilon = 1e-9

approx :: Double -> Double -> Bool
approx a b = abs (a - b) <= epsilon * (1 + max (abs a) (abs b))

shouldBeApprox :: Double -> Double -> Expectation
shouldBeApprox a b = approx a b `shouldBe` True

approxPoints :: [(Double,Double)] -> [(Double,Double)] -> Bool
approxPoints as bs =
  length as == length bs && and [approx ax bx && approx ay by | ((ax,ay),(bx,by)) <- zip as bs]

