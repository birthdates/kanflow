{-# LANGUAGE DeriveGeneric #-}

module Kanflow.Types
  ( Priority (..)
  , Card (..)
  , Column (..)
  , Board (..)
  , History (..)
  , AppState (..)
  , Mode (..)
  , cyclePriority
  , priorityLabel
  , nextPriority
  , allPriorities
  ) where

import Control.DeepSeq (NFData)
import GHC.Generics (Generic)

data Priority
  = Low
  | Medium
  | High
  | Critical
  deriving (Eq, Ord, Show, Read, Enum, Bounded, Generic)

instance NFData Priority

allPriorities :: [Priority]
allPriorities = [minBound .. maxBound]

cyclePriority :: Priority -> Priority
cyclePriority Critical = Low
cyclePriority p = succ p

nextPriority :: Priority -> Priority
nextPriority = cyclePriority

priorityLabel :: Priority -> String
priorityLabel Low = "LOW"
priorityLabel Medium = "MED"
priorityLabel High = "HIGH"
priorityLabel Critical = "CRIT"

data Card = Card
  { cardId :: !Int
  , cardTitle :: !String
  , cardDesc :: !String
  , cardPriority :: !Priority
  , cardTags :: ![String]
  , cardCreated :: !String
  }
  deriving (Eq, Show, Generic)

instance NFData Card

data Column = Column
  { colName :: !String
  , colCards :: ![Card]
  }
  deriving (Eq, Show, Generic)

instance NFData Column

data Board = Board
  { boardTitle :: !String
  , boardColumns :: ![Column]
  , boardNextId :: !Int
  }
  deriving (Eq, Show, Generic)

instance NFData Board

data History = History
  { histUndo :: ![Board]
  , histRedo :: ![Board]
  }
  deriving (Eq, Show)

data Mode
  = NormalMode
  | HelpMode
  | SearchMode !String
  | AddCardMode !String
  | EditCardMode !Int !String
  | ConfirmDeleteMode !Int
  deriving (Eq, Show)

data AppState = AppState
  { appBoard :: !Board
  , appHistory :: !History
  , appColIdx :: !Int
  , appCardIdx :: !Int
  , appThemeIdx :: !Int
  , appSearch :: !String
  , appMode :: !Mode
  , appStatus :: !String
  , appFilePath :: !FilePath
  , appDirty :: !Bool
  }
  deriving (Eq, Show)
