module CLI
  ( Options(..)
  , parseOptions
  ) where

import Options.Applicative

data Options = Options
  { optLinear       :: Bool
  , optNewton       :: Bool
  , optPoints       :: Maybe Int
  , optStep         :: Double
  , optCSV          :: Bool
  } deriving (Show)

optionsParser :: Parser Options
optionsParser = Options
  <$> switch ( long "linear"
            <> help "Enable linear interpolation"
             )
  <*> switch ( long "newton"
            <> help "Enable Newton interpolation"
             )
  <*> optional ( option auto ( long "points" <> short 'n'
                            <> metavar "POINTS"
                            <> help "Number of points for Newton interpolation (window size)"
                             ) )
  <*> option auto ( long "step"
                 <> metavar "H"
                 <> help "Sampling step for output points"
                 <> value 1.0
                 <> showDefault
                  )
  <*> switch ( long "csv"
            <> help "Use CSV output format (x;y). Default: labeled plain"
             )

parseOptions :: IO Options
parseOptions = execParser $ info (optionsParser <**> helper)
  ( fullDesc
 <> progDesc "Streaming interpolation from stdin. Input: x y | x;y | x\ty | x,y."
 <> header "my_lab3 - linear and Newton interpolation in streaming mode"
  )

