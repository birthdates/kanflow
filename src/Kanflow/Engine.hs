module Kanflow.Engine
  ( demoBoard
  , emptyHistory
  , maxHistory
  , pushHistory
  , undoBoard
  , redoBoard
  , addCard
  , editCardTitle
  , deleteCard
  , moveCard
  , moveCardById
  , cycleCardPriority
  , filterColumnCards
  , totalCards
  , countByPriority
  , clampSelection
  , currentCard
  , boardStatsText
  , initAppState
  , applyBoardEdit
  ) where

import Data.Char (toLower)
import Data.List (isInfixOf)
import Kanflow.Types

maxHistory :: Int
maxHistory = 50

emptyHistory :: History
emptyHistory = History [] []

demoBoard :: Board
demoBoard =
  Board
    { boardTitle = "Kanflow Engineering Board"
    , boardNextId = 10
    , boardColumns =
        [ Column
            "Backlog"
            [ Card 1 "Plugin hook API" "Design Lua/script hook callbacks for card events" Medium ["extensibility", "api"] "2026-12-18"
            , Card 2 "SQLite optional backend" "Evaluate persistent WAL storage adapter" Low ["storage"] "2026-12-18"
            , Card 3 "Mouse click selection" "Support SGR mouse reporting for column clicks" Medium ["tui", "ux"] "2026-12-18"
            ]
        , Column
            "In Progress"
            [ Card 4 "Zero-dep JSON parser" "Strict RFC 8259 parser with clear error messages" High ["core", "store"] "2026-12-18"
            , Card 5 "Theme hot-switching" "Cycle Dracula, Nord, Gruvbox, and Solarized live" Medium ["tui", "theme"] "2026-12-18"
            ]
        , Column
            "Review"
            [ Card 6 "Undo/Redo history stack" "Snapshot board mutations up to 50 steps" High ["core", "ux"] "2026-12-18"
            , Card 7 "Markdown exporter" "Export columns, cards, priorities, and tags cleanly" Medium ["export"] "2026-12-18"
            ]
        , Column
            "Done"
            [ Card 8 "Core algebraic data types" "Strict Board, Column, Card, and Priority types" High ["core"] "2026-12-18"
            , Card 9 "GPL-3.0 licensing & CI" "GitHub Actions workflow for GHC 9.14 build & test" Critical ["release", "ci"] "2026-12-18"
            ]
        ]
    }

initAppState :: FilePath -> Board -> AppState
initAppState path board =
  AppState
    { appBoard = board
    , appHistory = emptyHistory
    , appColIdx = 0
    , appCardIdx = 0
    , appThemeIdx = 0
    , appSearch = ""
    , appMode = NormalMode
    , appStatus = "Ready  •  Press ? for shortcuts"
    , appFilePath = path
    , appDirty = False
    }

pushHistory :: Board -> History -> History
pushHistory oldBoard (History undos _) =
  History (take maxHistory (oldBoard : undos)) []

applyBoardEdit :: Board -> AppState -> String -> AppState
applyBoardEdit newBoard st msg =
  clampSelection $
    st
      { appBoard = newBoard
      , appHistory = pushHistory (appBoard st) (appHistory st)
      , appStatus = msg
      , appDirty = True
      }

undoBoard :: Board -> History -> Maybe (Board, History)
undoBoard _ (History [] _) = Nothing
undoBoard cur (History (prev : rest) redos) =
  Just (prev, History rest (take maxHistory (cur : redos)))

redoBoard :: Board -> History -> Maybe (Board, History)
redoBoard _ (History _ []) = Nothing
redoBoard cur (History undos (next : rest)) =
  Just (next, History (take maxHistory (cur : undos)) rest)

updateAt :: Int -> (a -> a) -> [a] -> [a]
updateAt idx f xs =
  [if i == idx then f x else x | (i, x) <- zip [0 ..] xs]

addCard :: Int -> String -> String -> Priority -> [String] -> String -> Board -> Either String Board
addCard colIdx title desc prio tags created board
  | null (trim title) = Left "Card title cannot be empty."
  | colIdx < 0 || colIdx >= length (boardColumns board) = Left "Target column index is out of range."
  | otherwise =
      let cid = boardNextId board
          card = Card cid (trim title) desc prio tags created
          cols' = updateAt colIdx (\c -> c {colCards = colCards c ++ [card]}) (boardColumns board)
       in Right board {boardColumns = cols', boardNextId = cid + 1}

editCardTitle :: Int -> String -> Board -> Either String Board
editCardTitle cid newTitle board
  | null (trim newTitle) = Left "Card title cannot be empty."
  | not (cardExists cid board) = Left ("Card #" ++ show cid ++ " not found.")
  | otherwise =
      let updateCard c = if cardId c == cid then c {cardTitle = trim newTitle} else c
          cols' = map (\col -> col {colCards = map updateCard (colCards col)}) (boardColumns board)
       in Right board {boardColumns = cols'}

deleteCard :: Int -> Board -> Either String Board
deleteCard cid board
  | not (cardExists cid board) = Left ("Card #" ++ show cid ++ " not found.")
  | otherwise =
      let cols' = map (\col -> col {colCards = filter (\c -> cardId c /= cid) (colCards col)}) (boardColumns board)
       in Right board {boardColumns = cols'}

moveCard :: Int -> Int -> Int -> Board -> Either String Board
moveCard fromCol cardIdx toCol board
  | fromCol < 0 || fromCol >= numCols = Left "Source column is out of range."
  | toCol < 0 || toCol >= numCols = Left "Destination column is out of range."
  | fromCol == toCol = Right board
  | otherwise =
      let srcCards = colCards (boardColumns board !! fromCol)
       in if cardIdx < 0 || cardIdx >= length srcCards
            then Left "No card selected to move."
            else
              let card = srcCards !! cardIdx
                  removeSrc col = col {colCards = [c | (i, c) <- zip [0 ..] (colCards col), i /= cardIdx]}
                  appendDst col = col {colCards = colCards col ++ [card]}
                  cols' =
                    [ if i == fromCol
                        then removeSrc col
                        else if i == toCol
                          then appendDst col
                          else col
                    | (i, col) <- zip [0 ..] (boardColumns board)
                    ]
               in Right board {boardColumns = cols'}
  where
    numCols = length (boardColumns board)

moveCardById :: Int -> Int -> Board -> Either String Board
moveCardById cid toCol board
  | toCol < 0 || toCol >= length (boardColumns board) = Left "Destination column is out of range."
  | otherwise =
      case findCardLocation cid board of
        Nothing -> Left ("Card #" ++ show cid ++ " not found.")
        Just (fromCol, cardIdx) -> moveCard fromCol cardIdx toCol board

cycleCardPriority :: Int -> Board -> Either String Board
cycleCardPriority cid board
  | not (cardExists cid board) = Left ("Card #" ++ show cid ++ " not found.")
  | otherwise =
      let upd c = if cardId c == cid then c {cardPriority = cyclePriority (cardPriority c)} else c
          cols' = map (\col -> col {colCards = map upd (colCards col)}) (boardColumns board)
       in Right board {boardColumns = cols'}

findCardLocation :: Int -> Board -> Maybe (Int, Int)
findCardLocation cid board = go 0 (boardColumns board)
  where
    go _ [] = Nothing
    go ci (col : rest) =
      case [i | (i, c) <- zip [0 ..] (colCards col), cardId c == cid] of
        (idx : _) -> Just (ci, idx)
        [] -> go (ci + 1) rest

cardExists :: Int -> Board -> Bool
cardExists cid board =
  case findCardLocation cid board of
    Just _ -> True
    Nothing -> False

filterColumnCards :: String -> Column -> [Card]
filterColumnCards "" col = colCards col
filterColumnCards query col =
  let q = map toLower query
      matches c =
        q `isInfixOf` map toLower (cardTitle c)
          || q `isInfixOf` map toLower (cardDesc c)
          || any (\t -> q `isInfixOf` map toLower t) (cardTags c)
          || q `isInfixOf` map toLower (priorityLabel (cardPriority c))
          || q == show (cardId c)
   in filter matches (colCards col)

totalCards :: Board -> Int
totalCards = sum . map (length . colCards) . boardColumns

countByPriority :: Priority -> Board -> Int
countByPriority p board =
  length [c | col <- boardColumns board, c <- colCards col, cardPriority c == p]

clampSelection :: AppState -> AppState
clampSelection st =
  let cols = boardColumns (appBoard st)
      numCols = length cols
      colIdx' =
        if numCols == 0
          then 0
          else max 0 (min (numCols - 1) (appColIdx st))
      cards =
        if numCols == 0
          then []
          else filterColumnCards (appSearch st) (cols !! colIdx')
      cardIdx' =
        if null cards
          then 0
          else max 0 (min (length cards - 1) (appCardIdx st))
   in st {appColIdx = colIdx', appCardIdx = cardIdx'}

currentCard :: AppState -> Maybe Card
currentCard st =
  let cols = boardColumns (appBoard st)
   in if appColIdx st < 0 || appColIdx st >= length cols
        then Nothing
        else
          let cards = filterColumnCards (appSearch st) (cols !! appColIdx st)
           in if appCardIdx st < 0 || appCardIdx st >= length cards
                then Nothing
                else Just (cards !! appCardIdx st)

boardStatsText :: Board -> String
boardStatsText b =
  let tot = totalCards b
      doneCount =
        case reverse (boardColumns b) of
          [] -> 0
          (lastCol : _) -> length (colCards lastCol)
      pct = if tot == 0 then 0 else (doneCount * 100) `div` tot
   in show tot
        ++ " cards  •  "
        ++ show doneCount
        ++ " done ("
        ++ show pct
        ++ "%)  •  CRIT:"
        ++ show (countByPriority Critical b)
        ++ " HIGH:"
        ++ show (countByPriority High b)
        ++ " MED:"
        ++ show (countByPriority Medium b)
        ++ " LOW:"
        ++ show (countByPriority Low b)

trim :: String -> String
trim = dropWhile (== ' ') . reverse . dropWhile (== ' ') . reverse
