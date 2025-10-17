module StreamLoop (runStreaming) where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Maybe (mapMaybe, fromMaybe)
import Control.Monad (when)
import System.IO (isEOF)

import CLI (Options(..))
import Types (Point)
import qualified Interpolation.Linear as L
import qualified Interpolation.Newton as N

runStreaming :: Options -> IO ()
runStreaming opts = loop [] Nothing Nothing
  where
    step = optStep opts
    useLinear = optLinear opts
    useNewtonFlag = optNewton opts
    newtonPoints = fromMaybe 4 (optPoints opts)
    asCSV = optCSV opts

    loop :: [Point] -> Maybe Double -> Maybe Double -> IO ()
    loop acc mLastLinear mLastNewton = do
      eof <- isEOF
      if eof
        then flush acc mLastLinear mLastNewton
        else do
          line <- TIO.getLine
          case parsePoint line of
            Nothing -> loop acc mLastLinear mLastNewton
            Just p@(_, _) -> do
              let acc' = insertPoint acc p
              (linOut, mLastLinear') <- if useLinear then emitLinear step acc' mLastLinear else pure ([], mLastLinear)
              (newtOut, mLastNewton') <- if useNewtonFlag
                 then emitNewton step newtonPoints acc' mLastNewton
                 else pure ([], mLastNewton)
              mapM_ (printPoint (T.pack "linear")) linOut
              mapM_ (printPoint (T.pack "newton")) newtOut
              loop acc' mLastLinear' mLastNewton'

    flush :: [Point] -> Maybe Double -> Maybe Double -> IO ()
    flush acc mLastLinear mLastNewton = do
      case () of
        _ | useLinear -> do
              let outs = flushLinear step acc mLastLinear
              mapM_ (printPoint (T.pack "linear")) outs
          | otherwise -> pure ()
      when useNewtonFlag $ do
        let outs = flushNewton step newtonPoints acc mLastNewton
        mapM_ (printPoint (T.pack "newton")) outs

    printPoint :: T.Text -> Point -> IO ()
    printPoint lbl (x, y)
      | asCSV     = TIO.putStrLn (fmtCSV x y)
      | otherwise = TIO.putStrLn (lbl <> T.pack ": " <> fmtPlain x y)

    fmtCSV x y = T.pack (show x) <> T.pack ";" <> T.pack (show y)
    fmtPlain x y = T.pack (show x) <> T.pack " " <> T.pack (show y)

parsePoint :: T.Text -> Maybe Point
parsePoint t
  | T.null stripped = Nothing
  | otherwise =
      let fields = splitAny (map T.pack [" ", "\t", ";", ","]) stripped
      in case mapMaybe readMaybeDouble fields of
           x:y:_ -> Just (x, y)
           _     -> Nothing
  where
    stripped = T.strip t

splitAny :: [T.Text] -> T.Text -> [T.Text]
splitAny seps s = filter (not . T.null) (go s)
  where
    go txt =
      case T.break (`elem` sepsChars) txt of
        (a, b)
          | T.null b  -> [a]
          | otherwise -> a : go (T.drop 1 b)
    sepsChars = T.unpack (T.concat seps)

readMaybeDouble :: T.Text -> Maybe Double
readMaybeDouble x = case reads (T.unpack x) of
  [(v, "")] -> Just v
  _          -> Nothing

insertPoint :: [Point] -> Point -> [Point]
insertPoint acc p = acc ++ [p]

emitLinear :: Double -> [Point] -> Maybe Double -> IO ([Point], Maybe Double)
emitLinear step pts mLastX =
  case lastTwo pts of
    Just (pPrev@(x0,_), pCurr) -> do
      let lastX = fromMaybe (x0 - 1e18) mLastX
          segOuts = L.generateSegmentPoints step lastX pPrev pCurr
          outs = case mLastX of
                   Nothing -> pPrev : segOuts
                   Just _  -> segOuts
          mLastX' = if null outs then mLastX else Just (fst (last outs))
      pure (outs, mLastX')
    Nothing -> pure ([], mLastX)

flushLinear :: Double -> [Point] -> Maybe Double -> [Point]
flushLinear step pts mLastX =
  case pts of
    [] -> []
    [_] -> []
    _ ->
      let pairs = zip pts (tail pts)
          go lastX [] = []
          go lastX ((a,b):rest) =
            let outs = L.generateSegmentPoints step (fromMaybe (fst a - 1e18) lastX) a b
                lastX' = if null outs then lastX else Just (fst (last outs))
            in outs ++ go lastX' rest
      in go mLastX pairs

emitNewton :: Double -> Int -> [Point] -> Maybe Double -> IO ([Point], Maybe Double)
emitNewton step n pts mLastX
  | length pts < n = pure ([], mLastX)
  | otherwise =
      let window = if length pts == n
                      then take n pts
                      else reverse (take n (tail (reverse pts)))
          xs = N.generateWindowPoints step (fromMaybe (fst (head window) - 1e18) mLastX) window
          outs = [ (x, N.newtonInterpolate window x) | x <- xs ]
          mLastX' = if null outs then mLastX else Just (fst (last outs))
      in pure (outs, mLastX')

flushNewton :: Double -> Int -> [Point] -> Maybe Double -> [Point]
flushNewton step n pts mLastX
  | length pts < n = []
  | otherwise =
      let windows = sliding n pts
          go lastX [] = []
          go lastX (w:ws) =
            let xs = N.generateWindowPoints step (fromMaybe (fst (head w) - 1e18) lastX) w
                outs = [ (x, N.newtonInterpolate w x) | x <- xs ]
                lastX' = if null outs then lastX else Just (fst (last outs))
            in outs ++ go lastX' ws
          
          tailWindow = reverse (take n (reverse pts))
          tailXs = N.generateWindowPoints step (fromMaybe (fst (head tailWindow) - 1e18) mLastX) tailWindow
          tailOuts = [ (x, N.newtonInterpolate tailWindow x) | x <- tailXs ]
      in tailOuts ++ go mLastX windows

sliding :: Int -> [a] -> [[a]]
sliding k xs
  | k <= 0 = []
  | length xs < k = []
  | otherwise = take k xs : sliding k (tail xs)

lastTwo :: [a] -> Maybe (a,a)
lastTwo xs =
  case reverse xs of
    (b:a:_) -> Just (a,b)
    _       -> Nothing

