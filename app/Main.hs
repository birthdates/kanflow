module Main (main) where

import Control.Exception (evaluate)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Kanflow.Engine
import Kanflow.Markdown (exportMarkdown)
import Kanflow.Store
import Kanflow.Tui (renderBoardAnsi, runTui)
import Kanflow.Types
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

main :: IO ()
main = do
  args <- getArgs
  storePath <- defaultStorePath
  case args of
    [] -> do
      res <- loadBoard storePath
      case res of
        Left err -> die err
        Right board -> runTui (initAppState storePath board)
    ["--demo"] ->
      runTui (initAppState storePath demoBoard)
    ["preview"] -> do
      let st = initAppState storePath demoBoard
      putStr (renderBoardAnsi st)
    ["list"] -> do
      res <- loadBoard storePath
      case res of
        Left err -> die err
        Right board -> printBoardList board
    ["stats"] -> do
      res <- loadBoard storePath
      case res of
        Left err -> die err
        Right board -> putStrLn (boardStatsText board)
    ["export"] -> do
      res <- loadBoard storePath
      case res of
        Left err -> die err
        Right board -> putStr (exportMarkdown board)
    ["add", title] -> do
      today <- fmap (take 10 . show) getCurrentTime
      res <- loadBoard storePath
      case res of
        Left err -> die err
        Right board ->
          case addCard 0 title "" Medium [] today board of
            Left err -> die err
            Right b' -> do
              saved <- saveBoard storePath b'
              case saved of
                Left err -> die err
                Right () -> putStrLn ("Added card #" ++ show (boardNextId board) ++ ": " ++ title)
    ["move", cidStr, colStr] ->
      case (readMaybe cidStr, readMaybe colStr) of
        (Just cid, Just colIdx) -> do
          res <- loadBoard storePath
          case res of
            Left err -> die err
            Right board ->
              case moveCardById cid colIdx board of
                Left err -> die err
                Right b' -> do
                  saved <- saveBoard storePath b'
                  case saved of
                    Left err -> die err
                    Right () -> putStrLn ("Moved card #" ++ show cid ++ " to column " ++ show colIdx)
        _ -> die "Usage: kanflow move <card-id> <column-index>"
    ["bench"] -> runBench
    ["--help"] -> printHelp
    ["-h"] -> printHelp
    ["help"] -> printHelp
    other -> die ("Unknown command: " ++ unwords other ++ "\nRun 'kanflow --help' for usage.")

printBoardList :: Board -> IO ()
printBoardList board = do
  putStrLn (boardTitle board ++ "  (" ++ boardStatsText board ++ ")")
  putStrLn ""
  mapM_ printCol (zip [0 ..] (boardColumns board))
  where
    printCol (i, col) = do
      putStrLn ("[" ++ show i ++ "] " ++ colName col ++ " (" ++ show (length (colCards col)) ++ ")")
      mapM_ printCard (colCards col)
      putStrLn ""
    printCard c =
      putStrLn ("  #" ++ show (cardId c) ++ " [" ++ priorityLabel (cardPriority c) ++ "] " ++ cardTitle c)

runBench :: IO ()
runBench = do
  let n = 500 :: Int
      iters = 100 :: Int
  putStrLn "Running Kanflow benchmarks..."
  t0 <- getCurrentTime
  let built =
        foldl
          ( \b i ->
              case addCard (i `mod` 4) ("Task " ++ show i) "Benchmark payload" Medium ["bench"] "2026-12-18" b of
                Right b' -> b'
                Left _ -> b
          )
          demoBoard
          [1 .. n]
  _ <- evaluate (totalCards built)
  t1 <- getCurrentTime
  let buildMs = realToFrac (diffUTCTime t1 t0) * 1000 :: Double

  t2 <- getCurrentTime
  let encoded = encodeBoard built
  _ <- evaluate (length encoded)
  t3 <- getCurrentTime
  let encodeMs = realToFrac (diffUTCTime t3 t2) * 1000 :: Double

  t4 <- getCurrentTime
  let decodedOk =
        length
          [ ()
          | _ <- [1 .. iters]
          , Right _ <- [decodeBoard encoded]
          ]
  _ <- evaluate decodedOk
  t5 <- getCurrentTime
  let decodeMs = realToFrac (diffUTCTime t5 t4) * 1000 :: Double

  putStrLn ("  Build " ++ show n ++ " cards:       " ++ showFixed buildMs ++ " ms")
  putStrLn ("  Encode JSON (" ++ show (length encoded) ++ " B): " ++ showFixed encodeMs ++ " ms")
  putStrLn ("  Decode JSON x" ++ show iters ++ ":      " ++ showFixed decodeMs ++ " ms  (" ++ showFixed (decodeMs / fromIntegral iters) ++ " ms/op)")

showFixed :: Double -> String
showFixed x =
  let scaled = round (x * 100) :: Int
      whole = scaled `div` 100
      frac = abs (scaled `mod` 100)
   in show whole ++ "." ++ (if frac < 10 then "0" else "") ++ show frac

printHelp :: IO ()
printHelp =
  putStrLn $
    unlines
      [ "kanflow - Fast, zero-dependency terminal Kanban board in Haskell"
      , ""
      , "Usage:"
      , "  kanflow                     Launch interactive TUI (loads or seeds demo board)"
      , "  kanflow --demo              Launch TUI with fresh in-memory demo board"
      , "  kanflow list                Print all columns and cards"
      , "  kanflow add <title>         Add a new card to the first column"
      , "  kanflow move <id> <colIdx>  Move a card by ID to a column index (0-based)"
      , "  kanflow stats               Print board completion and priority summary"
      , "  kanflow export              Export board as Markdown to stdout"
      , "  kanflow preview             Render one ANSI frame of the demo board"
      , "  kanflow bench               Run reproducible engine & JSON benchmarks"
      , "  kanflow --help              Show this help text"
      ]

die :: String -> IO a
die msg = do
  hPutStrLn stderr ("kanflow: " ++ msg)
  exitFailure
