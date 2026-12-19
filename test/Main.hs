module Main (main) where

import Control.Monad (when)
import Data.List (isInfixOf)
import Kanflow.Engine
import Kanflow.Markdown (exportMarkdown)
import Kanflow.Store (decodeBoard, encodeBoard)
import Kanflow.Theme (themeAt, themeCount, themeName)
import Kanflow.Types
import System.Exit (exitFailure)

assert :: String -> Bool -> IO ()
assert label cond =
  if cond
    then putStrLn ("  PASS  " ++ label)
    else do
      putStrLn ("  FAIL  " ++ label)
      exitFailure

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

main :: IO ()
main = do
  putStrLn "Running kanflow test suite..."

  -- 1. Demo board sanity
  assert "demo board has 4 columns" (length (boardColumns demoBoard) == 4)
  assert "demo board has 9 cards" (totalCards demoBoard == 9)

  -- 2. Add card & validation
  assert "reject empty card title" (isLeft (addCard 0 "   " "" Low [] "2026-12-18" demoBoard))
  assert "reject invalid column index" (isLeft (addCard 99 "Test" "" Low [] "2026-12-18" demoBoard))
  let Right bAdded = addCard 0 "Write docs" "Quickstart guide" High ["docs"] "2026-12-18" demoBoard
  assert "addCard increments totalCards" (totalCards bAdded == 10)
  assert "addCard increments nextId" (boardNextId bAdded == 11)

  -- 3. Edit & Delete card
  let Right bEdited = editCardTitle 10 "Write great docs" bAdded
  assert "editCardTitle rejects missing card" (isLeft (editCardTitle 999 "Nope" bAdded))
  assert "editCardTitle rejects blank title" (isLeft (editCardTitle 10 "   " bAdded))
  assert "deleteCard rejects missing card" (isLeft (deleteCard 999 bEdited))
  let Right bDeleted = deleteCard 10 bEdited
  assert "deleteCard restores count" (totalCards bDeleted == 9)

  -- 4. Move card
  assert "moveCardById rejects missing id" (isLeft (moveCardById 999 1 demoBoard))
  assert "moveCardById rejects bad column" (isLeft (moveCardById 1 99 demoBoard))
  let Right bMoved = moveCardById 1 3 demoBoard
  assert "moveCardById preserves total count" (totalCards bMoved == 9)
  assert "card #1 is now in Done" (any (\c -> cardId c == 1) (colCards (boardColumns bMoved !! 3)))

  -- 5. Priority cycling
  let Right bPrio = cycleCardPriority 1 demoBoard
  assert "cycleCardPriority advances Medium -> High" $
    any (\c -> cardId c == 1 && cardPriority c == High) (colCards (head (boardColumns bPrio)))

  -- 6. Undo / Redo history
  let h1 = pushHistory demoBoard emptyHistory
  case undoBoard bMoved h1 of
    Nothing -> assert "undoBoard returns previous board" False
    Just (bUndone, h2) -> do
      assert "undoBoard restores original board" (bUndone == demoBoard)
      case redoBoard bUndone h2 of
        Nothing -> assert "redoBoard returns next board" False
        Just (bRedone, _) -> assert "redoBoard restores moved board" (bRedone == bMoved)

  -- 7. Live search filtering
  let backlog = head (boardColumns demoBoard)
  assert "filter matches tag" (length (filterColumnCards "tui" backlog) == 1)
  assert "filter matches title case-insensitively" (length (filterColumnCards "sqlite" backlog) == 1)
  assert "filter empty returns all" (length (filterColumnCards "" backlog) == length (colCards backlog))

  -- 8. JSON round-trip & malformed input handling
  let encoded = encodeBoard bMoved
  assert "JSON round-trip matches board" (decodeBoard encoded == Right bMoved)
  assert "decodeBoard rejects invalid JSON" (isLeft (decodeBoard "{bad json"))
  assert "decodeBoard rejects missing fields" (isLeft (decodeBoard "{\"title\":\"x\"}"))

  -- 9. Markdown export
  let md = exportMarkdown demoBoard
  assert "Markdown export includes board title" ("# Kanflow Engineering Board" `isInfixOf` md)
  assert "Markdown export includes priority tag" ("[HIGH]" `isInfixOf` md || "HIGH" `isInfixOf` md)

  -- 10. Theme rotation
  assert "has 4 built-in themes" (themeCount == 4)
  assert "themeAt wraps around" (themeName (themeAt 4) == themeName (themeAt 0))

  when True $ putStrLn "All tests passed!"
