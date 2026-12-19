module Kanflow.Theme
  ( Theme (..)
  , themes
  , themeAt
  , themeCount
  , ansiFg
  , ansiBg
  , ansiReset
  , ansiBold
  , ansiDim
  , ansiClear
  ) where

data Theme = Theme
  { themeName :: !String
  , tAccent :: !String
  , tBorder :: !String
  , tTitle :: !String
  , tText :: !String
  , tMuted :: !String
  , tSelectBg :: !String
  , tPrioLow :: !String
  , tPrioMed :: !String
  , tPrioHigh :: !String
  , tPrioCrit :: !String
  , tSuccess :: !String
  , tWarning :: !String
  , tHeaderBg :: !String
  }
  deriving (Eq, Show)

ansiFg :: String -> String
ansiFg code = "\ESC[38;5;" ++ code ++ "m"

ansiBg :: String -> String
ansiBg code = "\ESC[48;5;" ++ code ++ "m"

ansiReset :: String
ansiReset = "\ESC[0m"

ansiBold :: String
ansiBold = "\ESC[1m"

ansiDim :: String
ansiDim = "\ESC[2m"

ansiClear :: String
ansiClear = "\ESC[2J\ESC[H"

themes :: [Theme]
themes =
  [ Theme
      { themeName = "dracula"
      , tAccent = "141"
      , tBorder = "60"
      , tTitle = "212"
      , tText = "255"
      , tMuted = "103"
      , tSelectBg = "238"
      , tPrioLow = "114"
      , tPrioMed = "228"
      , tPrioHigh = "215"
      , tPrioCrit = "203"
      , tSuccess = "84"
      , tWarning = "215"
      , tHeaderBg = "236"
      }
  , Theme
      { themeName = "nord"
      , tAccent = "110"
      , tBorder = "67"
      , tTitle = "152"
      , tText = "254"
      , tMuted = "109"
      , tSelectBg = "239"
      , tPrioLow = "108"
      , tPrioMed = "222"
      , tPrioHigh = "209"
      , tPrioCrit = "167"
      , tSuccess = "108"
      , tWarning = "222"
      , tHeaderBg = "235"
      }
  , Theme
      { themeName = "gruvbox"
      , tAccent = "214"
      , tBorder = "101"
      , tTitle = "223"
      , tText = "223"
      , tMuted = "144"
      , tSelectBg = "239"
      , tPrioLow = "142"
      , tPrioMed = "214"
      , tPrioHigh = "208"
      , tPrioCrit = "167"
      , tSuccess = "142"
      , tWarning = "214"
      , tHeaderBg = "236"
      }
  , Theme
      { themeName = "solarized"
      , tAccent = "37"
      , tBorder = "66"
      , tTitle = "136"
      , tText = "252"
      , tMuted = "244"
      , tSelectBg = "237"
      , tPrioLow = "64"
      , tPrioMed = "136"
      , tPrioHigh = "166"
      , tPrioCrit = "160"
      , tSuccess = "64"
      , tWarning = "136"
      , tHeaderBg = "235"
      }
  ]

themeCount :: Int
themeCount = length themes

themeAt :: Int -> Theme
themeAt idx = themes !! (idx `mod` themeCount)
