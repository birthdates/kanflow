module Kanflow.Tui
  ( runTui
  , renderBoardAnsi
  ) where

import Control.Exception (bracket)
import Data.Char (isPrint)
import Kanflow.Engine
import Kanflow.Markdown (exportMarkdown)
import Kanflow.Store (saveBoard)
import Kanflow.Theme
import Kanflow.Types
import System.IO
  ( BufferMode (NoBuffering)
  , hFlush
  , hGetChar
  , hReady
  , hSetBuffering
  , hSetEcho
  , stdin
  , stdout
  )
import System.Posix.Terminal
  ( TerminalMode (EnableEcho, ProcessInput)
  , TerminalState (Immediately)
  , getTerminalAttributes
  , setTerminalAttributes
  , withoutMode
  )
import System.Posix.Types (Fd (..))
import Data.Time.Clock (getCurrentTime)

runTui :: AppState -> IO ()
runTui initial = do
  let fd = Fd 0
  bracket (enterRaw fd) (exitRaw fd) $ \_ -> do
    putStr "\ESC[?1049h\ESC[?25l"
    hFlush stdout
    loop initial
    putStr "\ESC[?25h\ESC[?1049l"
    hFlush stdout
  where
    enterRaw fd = do
      attrs <- getTerminalAttributes fd
      hSetBuffering stdin NoBuffering
      hSetBuffering stdout NoBuffering
      hSetEcho stdin False
      let raw = withoutMode (withoutMode attrs ProcessInput) EnableEcho
      setTerminalAttributes fd raw Immediately
      return attrs

    exitRaw fd attrs = do
      setTerminalAttributes fd attrs Immediately
      hSetEcho stdin True

loop :: AppState -> IO ()
loop st = do
  putStr (renderBoardAnsi st)
  hFlush stdout
  key <- readKey
  (st', shouldQuit) <- handleKey key st
  if shouldQuit
    then do
      if appDirty st'
        then do
          _ <- saveBoard (appFilePath st') (appBoard st')
          return ()
        else return ()
    else loop st'

data Key
  = KChar Char
  | KEnter
  | KEsc
  | KBackspace
  | KUp
  | KDown
  | KLeft
  | KRight
  | KShiftLeft
  | KShiftRight
  | KCtrlR
  | KUnknown
  deriving (Eq, Show)

readKey :: IO Key
readKey = do
  c <- hGetChar stdin
  case c of
    '\ESC' -> do
      ready <- hReady stdin
      if not ready
        then return KEsc
        else do
          c2 <- hGetChar stdin
          if c2 == '['
            then do
              c3 <- hGetChar stdin
              case c3 of
                'A' -> return KUp
                'B' -> return KDown
                'C' -> return KRight
                'D' -> return KLeft
                '1' -> do
                  -- Handle Shift+Arrow: ESC [ 1 ; 2 C/D
                  c4 <- hGetChar stdin
                  if c4 == ';'
                    then do
                      c5 <- hGetChar stdin
                      c6 <- hGetChar stdin
                      if c5 == '2'
                        then case c6 of
                          'C' -> return KShiftRight
                          'D' -> return KShiftLeft
                          _ -> return KUnknown
                        else return KUnknown
                    else return KUnknown
                _ -> return KUnknown
            else return KEsc
    '\n' -> return KEnter
    '\r' -> return KEnter
    '\DEL' -> return KBackspace
    '\b' -> return KBackspace
    '\DC2' -> return KCtrlR
    ch -> return (KChar ch)

handleKey :: Key -> AppState -> IO (AppState, Bool)
handleKey key st =
  case appMode st of
    HelpMode ->
      return (st {appMode = NormalMode, appStatus = "Ready"}, False)
    SearchMode buf ->
      case key of
        KEsc -> return (clampSelection st {appMode = NormalMode, appSearch = "", appStatus = "Filter cleared"}, False)
        KEnter -> return (clampSelection st {appMode = NormalMode, appSearch = buf, appStatus = "Filtered by: " ++ buf}, False)
        KBackspace ->
          let buf' = if null buf then "" else init buf
           in return (clampSelection st {appMode = SearchMode buf', appSearch = buf'}, False)
        KChar ch | isPrint ch ->
          let buf' = buf ++ [ch]
           in return (clampSelection st {appMode = SearchMode buf', appSearch = buf'}, False)
        _ -> return (st, False)
    AddCardMode buf ->
      case key of
        KEsc -> return (st {appMode = NormalMode, appStatus = "Cancelled adding card"}, False)
        KEnter -> do
          today <- fmap (take 10 . show) getCurrentTime
          case addCard (appColIdx st) buf "" Medium [] today (appBoard st) of
            Left err -> return (st {appMode = NormalMode, appStatus = "Error: " ++ err}, False)
            Right b' -> do
              _ <- saveBoard (appFilePath st) b'
              return (applyBoardEdit b' st {appMode = NormalMode} ("Added card: " ++ buf), False)
        KBackspace ->
          let buf' = if null buf then "" else init buf
           in return (st {appMode = AddCardMode buf'}, False)
        KChar ch | isPrint ch -> return (st {appMode = AddCardMode (buf ++ [ch])}, False)
        _ -> return (st, False)
    EditCardMode cid buf ->
      case key of
        KEsc -> return (st {appMode = NormalMode, appStatus = "Cancelled edit"}, False)
        KEnter ->
          case editCardTitle cid buf (appBoard st) of
            Left err -> return (st {appMode = NormalMode, appStatus = "Error: " ++ err}, False)
            Right b' -> do
              _ <- saveBoard (appFilePath st) b'
              return (applyBoardEdit b' st {appMode = NormalMode} ("Updated card #" ++ show cid), False)
        KBackspace ->
          let buf' = if null buf then "" else init buf
           in return (st {appMode = EditCardMode cid buf'}, False)
        KChar ch | isPrint ch -> return (st {appMode = EditCardMode cid (buf ++ [ch])}, False)
        _ -> return (st, False)
    ConfirmDeleteMode cid ->
      case key of
        KChar 'y' ->
          case deleteCard cid (appBoard st) of
            Left err -> return (st {appMode = NormalMode, appStatus = "Error: " ++ err}, False)
            Right b' -> do
              _ <- saveBoard (appFilePath st) b'
              return (applyBoardEdit b' st {appMode = NormalMode} ("Deleted card #" ++ show cid), False)
        KChar 'Y' -> handleKey (KChar 'y') st
        _ -> return (st {appMode = NormalMode, appStatus = "Delete cancelled"}, False)
    NormalMode -> handleNormalKey key st

handleNormalKey :: Key -> AppState -> IO (AppState, Bool)
handleNormalKey key st =
  case key of
    KChar 'q' -> return (st, True)
    KChar 'Q' -> return (st, True)
    KChar '?' -> return (st {appMode = HelpMode}, False)
    KChar 'h' -> return (clampSelection st {appColIdx = appColIdx st - 1, appStatus = ""}, False)
    KLeft -> handleNormalKey (KChar 'h') st
    KChar 'l' -> return (clampSelection st {appColIdx = appColIdx st + 1, appStatus = ""}, False)
    KRight -> handleNormalKey (KChar 'l') st
    KChar 'j' -> return (clampSelection st {appCardIdx = appCardIdx st + 1, appStatus = ""}, False)
    KDown -> handleNormalKey (KChar 'j') st
    KChar 'k' -> return (clampSelection st {appCardIdx = appCardIdx st - 1, appStatus = ""}, False)
    KUp -> handleNormalKey (KChar 'k') st
    KChar 'H' -> moveSelected (-1) st
    KShiftLeft -> moveSelected (-1) st
    KChar 'L' -> moveSelected 1 st
    KShiftRight -> moveSelected 1 st
    KChar 'a' -> return (st {appMode = AddCardMode "", appStatus = "Type title and press Enter (Esc to cancel)"}, False)
    KChar 'e' ->
      case currentCard st of
        Nothing -> return (st {appStatus = "No card selected to edit"}, False)
        Just c -> return (st {appMode = EditCardMode (cardId c) (cardTitle c), appStatus = "Edit title and press Enter"}, False)
    KChar 'd' ->
      case currentCard st of
        Nothing -> return (st {appStatus = "No card selected to delete"}, False)
        Just c -> return (st {appMode = ConfirmDeleteMode (cardId c), appStatus = "Delete #" ++ show (cardId c) ++ "? (y/n)"}, False)
    KChar 'p' ->
      case currentCard st of
        Nothing -> return (st {appStatus = "No card selected"}, False)
        Just c ->
          case cycleCardPriority (cardId c) (appBoard st) of
            Left err -> return (st {appStatus = "Error: " ++ err}, False)
            Right b' -> do
              _ <- saveBoard (appFilePath st) b'
              return (applyBoardEdit b' st ("Cycled priority on #" ++ show (cardId c)), False)
    KChar 'u' ->
      case undoBoard (appBoard st) (appHistory st) of
        Nothing -> return (st {appStatus = "Nothing to undo"}, False)
        Just (b', h') -> do
          _ <- saveBoard (appFilePath st) b'
          return (clampSelection st {appBoard = b', appHistory = h', appStatus = "Undid last change", appDirty = True}, False)
    KChar 'U' -> handleNormalKey KCtrlR st
    KCtrlR ->
      case redoBoard (appBoard st) (appHistory st) of
        Nothing -> return (st {appStatus = "Nothing to redo"}, False)
        Just (b', h') -> do
          _ <- saveBoard (appFilePath st) b'
          return (clampSelection st {appBoard = b', appHistory = h', appStatus = "Redid change", appDirty = True}, False)
    KChar 't' ->
      let nextIdx = (appThemeIdx st + 1) `mod` themeCount
          name = themeName (themeAt nextIdx)
       in return (st {appThemeIdx = nextIdx, appStatus = "Theme: " ++ name}, False)
    KChar '/' -> return (st {appMode = SearchMode (appSearch st), appStatus = "Search filter (Enter to keep, Esc to clear)"}, False)
    KChar 'x' -> do
      let outPath = "kanflow-export.md"
      writeFile outPath (exportMarkdown (appBoard st))
      return (st {appStatus = "Exported Markdown to " ++ outPath}, False)
    _ -> return (st, False)

moveSelected :: Int -> AppState -> IO (AppState, Bool)
moveSelected delta st =
  case currentCard st of
    Nothing -> return (st {appStatus = "No card selected to move"}, False)
    Just c ->
      let toCol = appColIdx st + delta
          cols = boardColumns (appBoard st)
       in if toCol < 0 || toCol >= length cols
            then return (st {appStatus = "Already at edge column"}, False)
            else case moveCardById (cardId c) toCol (appBoard st) of
              Left err -> return (st {appStatus = "Error: " ++ err}, False)
              Right b' -> do
                _ <- saveBoard (appFilePath st) b'
                let colTitle = colName (cols !! toCol)
                return
                  ( applyBoardEdit
                      b'
                      st {appColIdx = toCol, appCardIdx = max 0 (length (colCards (boardColumns b' !! toCol)) - 1)}
                      ("Moved #" ++ show (cardId c) ++ " → " ++ colTitle)
                  , False
                  )

-- Rendering

renderBoardAnsi :: AppState -> String
renderBoardAnsi st =
  let th = themeAt (appThemeIdx st)
      cols = boardColumns (appBoard st)
      colW = 28
      header =
        ansiBg (tHeaderBg th)
          ++ ansiBold
          ++ ansiFg (tTitle th)
          ++ "  ◆ KANFLOW  "
          ++ ansiReset
          ++ ansiBg (tHeaderBg th)
          ++ ansiFg (tText th)
          ++ boardTitle (appBoard st)
          ++ ansiFg (tMuted th)
          ++ "   ["
          ++ themeName th
          ++ "]   "
          ++ boardStatsText (appBoard st)
          ++ "  "
          ++ ansiReset
          ++ "\n\n"
      colHeaders =
        concatMap
          ( \(ci, col) ->
              let isSelCol = ci == appColIdx st
                  cnt = length (filterColumnCards (appSearch st) col)
                  lbl = " " ++ colName col ++ " (" ++ show cnt ++ ") "
                  color = if isSelCol then ansiBold ++ ansiFg (tAccent th) else ansiFg (tMuted th)
                  borderColor = if isSelCol then ansiFg (tAccent th) else ansiFg (tBorder th)
               in borderColor
                    ++ "┌"
                    ++ color
                    ++ padRight colW lbl
                    ++ borderColor
                    ++ "┐ "
                    ++ ansiReset
          )
          (zip [0 ..] cols)
          ++ "\n"
      filteredCols = map (filterColumnCards (appSearch st)) cols
      maxRows = maximum (1 : map length filteredCols)
      bodyRows =
        concatMap
          ( \ri ->
              concatMap
                ( \(ci, cards) ->
                    let isSelCol = ci == appColIdx st
                        bColor = if isSelCol then ansiFg (tAccent th) else ansiFg (tBorder th)
                     in if ri < length cards
                          then
                            let c = cards !! ri
                                isSel = isSelCol && ri == appCardIdx st
                                prioColor = case cardPriority c of
                                  Low -> ansiFg (tPrioLow th)
                                  Medium -> ansiFg (tPrioMed th)
                                  High -> ansiFg (tPrioHigh th)
                                  Critical -> ansiFg (tPrioCrit th)
                                bg = if isSel then ansiBg (tSelectBg th) ++ ansiBold else ""
                                line1 =
                                  "#"
                                    ++ show (cardId c)
                                    ++ " ["
                                    ++ priorityLabel (cardPriority c)
                                    ++ "] "
                                    ++ cardTitle c
                                cell = padRight colW (trunc colW line1)
                             in bColor
                                  ++ "│"
                                  ++ ansiReset
                                  ++ bg
                                  ++ prioColor
                                  ++ cell
                                  ++ ansiReset
                                  ++ bColor
                                  ++ "│ "
                                  ++ ansiReset
                          else
                            bColor
                              ++ "│"
                              ++ ansiReset
                              ++ replicate colW ' '
                              ++ bColor
                              ++ "│ "
                              ++ ansiReset
                )
                (zip [0 ..] filteredCols)
                ++ "\n"
          )
          [0 .. maxRows - 1]
      colFooters =
        concatMap
          ( \(ci, _) ->
              let bColor = if ci == appColIdx st then ansiFg (tAccent th) else ansiFg (tBorder th)
               in bColor ++ "└" ++ replicate colW '─' ++ "┘ " ++ ansiReset
          )
          (zip [0 ..] cols)
          ++ "\n\n"
      modeBar =
        case appMode st of
          HelpMode ->
            ansiBold
              ++ ansiFg (tAccent th)
              ++ "  Shortcuts: "
              ++ ansiReset
              ++ "h/j/k/l or arrows move • H/L move card • a add • e edit • d delete • p priority • / filter • t theme • u undo • Ctrl+r redo • x export • q quit\n"
          SearchMode buf ->
            ansiBold ++ ansiFg (tAccent th) ++ "  / " ++ ansiReset ++ buf ++ "█\n"
          AddCardMode buf ->
            ansiBold ++ ansiFg (tSuccess th) ++ "  + New Card: " ++ ansiReset ++ buf ++ "█\n"
          EditCardMode cid buf ->
            ansiBold ++ ansiFg (tWarning th) ++ "  ✎ Edit #" ++ show cid ++ ": " ++ ansiReset ++ buf ++ "█\n"
          ConfirmDeleteMode cid ->
            ansiBold ++ ansiFg (tPrioCrit th) ++ "  ! Delete card #" ++ show cid ++ "? Press y to confirm, any other key to cancel.\n" ++ ansiReset
          NormalMode ->
            ansiFg (tMuted th)
              ++ "  "
              ++ appStatus st
              ++ (if null (appSearch st) then "" else "   [filter: " ++ appSearch st ++ "]")
              ++ "\n"
              ++ ansiReset
      footer =
        ansiDim
          ++ ansiFg (tMuted th)
          ++ "  [h/j/k/l] Move  [H/L] Shift Card  [a] Add  [e] Edit  [d] Del  [p] Priority  [/] Search  [t] Theme  [u/U] Undo/Redo  [?] Help  [q] Quit"
          ++ ansiReset
          ++ "\n"
   in ansiClear ++ header ++ colHeaders ++ bodyRows ++ colFooters ++ modeBar ++ footer

padRight :: Int -> String -> String
padRight w s =
  let len = length s
   in if len >= w then take w s else s ++ replicate (w - len) ' '

trunc :: Int -> String -> String
trunc w s
  | length s <= w = s
  | w <= 1 = take w s
  | otherwise = take (w - 1) s ++ "…"
