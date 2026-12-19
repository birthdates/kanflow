module Kanflow.Store
  ( encodeBoard
  , decodeBoard
  , loadBoard
  , saveBoard
  , defaultStorePath
  ) where

import Control.Exception (IOException, try)
import Data.Char (chr, digitToInt, isDigit, isHexDigit, isSpace, ord)
import Data.List (intercalate)
import Kanflow.Engine (demoBoard)
import Kanflow.Types
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory)
import System.FilePath (takeDirectory, (</>))

defaultStorePath :: IO FilePath
defaultStorePath = do
  home <- getHomeDirectory
  return (home </> ".config" </> "kanflow" </> "board.json")

loadBoard :: FilePath -> IO (Either String Board)
loadBoard path = do
  exists <- doesFileExist path
  if not exists
    then do
      _ <- saveBoard path demoBoard
      return (Right demoBoard)
    else do
      res <- try (readFile path) :: IO (Either IOException String)
      case res of
        Left err -> return (Left ("Could not read board file '" ++ path ++ "': " ++ show err))
        Right content -> return (decodeBoard content)

saveBoard :: FilePath -> Board -> IO (Either String ())
saveBoard path board = do
  res <- try $ do
    createDirectoryIfMissing True (takeDirectory path)
    writeFile path (encodeBoard board) :: IO ()
  case (res :: Either IOException ()) of
    Left err ->
      return (Left ("Could not save board file '" ++ path ++ "': " ++ show err))
    Right () -> return (Right ())

-- JSON Encoding

escapeJson :: String -> String
escapeJson [] = []
escapeJson (c : cs) =
  case c of
    '"' -> "\\\"" ++ escapeJson cs
    '\\' -> "\\\\" ++ escapeJson cs
    '\n' -> "\\n" ++ escapeJson cs
    '\r' -> "\\r" ++ escapeJson cs
    '\t' -> "\\t" ++ escapeJson cs
    ch
      | ord ch < 0x20 -> "\\u" ++ pad4 (showHex (ord ch)) ++ escapeJson cs
      | otherwise -> ch : escapeJson cs

showHex :: Int -> String
showHex 0 = "0"
showHex n = go n ""
  where
    digits = "0123456789abcdef"
    go 0 acc = acc
    go x acc = go (x `div` 16) ((digits !! (x `mod` 16)) : acc)

pad4 :: String -> String
pad4 s = replicate (max 0 (4 - length s)) '0' ++ s

jsonStr :: String -> String
jsonStr s = "\"" ++ escapeJson s ++ "\""

encodeCard :: Card -> String
encodeCard c =
  "      {\n"
    ++ "        \"id\": " ++ show (cardId c) ++ ",\n"
    ++ "        \"title\": " ++ jsonStr (cardTitle c) ++ ",\n"
    ++ "        \"desc\": " ++ jsonStr (cardDesc c) ++ ",\n"
    ++ "        \"priority\": " ++ jsonStr (show (cardPriority c)) ++ ",\n"
    ++ "        \"tags\": [" ++ intercalate ", " (map jsonStr (cardTags c)) ++ "],\n"
    ++ "        \"created\": " ++ jsonStr (cardCreated c) ++ "\n"
    ++ "      }"

encodeColumn :: Column -> String
encodeColumn col =
  "    {\n"
    ++ "      \"name\": " ++ jsonStr (colName col) ++ ",\n"
    ++ "      \"cards\": [\n"
    ++ intercalate ",\n" (map encodeCard (colCards col))
    ++ "\n      ]\n"
    ++ "    }"

encodeBoard :: Board -> String
encodeBoard b =
  "{\n"
    ++ "  \"title\": " ++ jsonStr (boardTitle b) ++ ",\n"
    ++ "  \"nextId\": " ++ show (boardNextId b) ++ ",\n"
    ++ "  \"columns\": [\n"
    ++ intercalate ",\n" (map encodeColumn (boardColumns b))
    ++ "\n  ]\n"
    ++ "}\n"

-- Minimal strict JSON parser

data JVal
  = JObj [(String, JVal)]
  | JArr [JVal]
  | JStr String
  | JNum Int
  deriving (Eq, Show)

newtype Parser a = Parser {runP :: String -> Either String (a, String)}

parseJson :: String -> Either String JVal
parseJson input =
  case runP (skipWs *> pValue <* skipWs) input of
    Left err -> Left err
    Right (val, rest)
      | null rest -> Right val
      | otherwise -> Left ("Unexpected trailing characters in JSON: " ++ take 20 rest)

instance Functor Parser where
  fmap f (Parser p) = Parser $ \s -> case p s of
    Left e -> Left e
    Right (a, r) -> Right (f a, r)

instance Applicative Parser where
  pure a = Parser $ \s -> Right (a, s)
  Parser pf <*> Parser pa = Parser $ \s -> case pf s of
    Left e -> Left e
    Right (f, r1) -> case pa r1 of
      Left e -> Left e
      Right (a, r2) -> Right (f a, r2)

instance Monad Parser where
  Parser pa >>= f = Parser $ \s -> case pa s of
    Left e -> Left e
    Right (a, r) -> runP (f a) r

skipWs :: Parser ()
skipWs = Parser $ \s -> Right ((), dropWhile isSpace s)

expectChar :: Char -> Parser Char
expectChar c = Parser $ \s ->
  case s of
    (x : xs) | x == c -> Right (x, xs)
    _ -> Left ("Expected '" ++ [c] ++ "' in JSON.")

peekChar :: Parser (Maybe Char)
peekChar = Parser $ \s ->
  case s of
    [] -> Right (Nothing, [])
    (x : _) -> Right (Just x, s)

pValue :: Parser JVal
pValue = do
  skipWs
  mc <- peekChar
  case mc of
    Just '{' -> JObj <$> pObject
    Just '[' -> JArr <$> pArray
    Just '"' -> JStr <$> pString
    Just c | isDigit c || c == '-' -> JNum <$> pInt
    _ -> Parser $ \s -> Left ("Invalid JSON value near: " ++ take 20 s)

pString :: Parser String
pString = do
  _ <- expectChar '"'
  pStrChars ""
  where
    pStrChars acc = Parser $ \s ->
      case s of
        [] -> Left "Unterminated JSON string."
        ('"' : xs) -> Right (reverse acc, xs)
        ('\\' : esc : xs) ->
          case esc of
            '"' -> runP (pStrChars ('"' : acc)) xs
            '\\' -> runP (pStrChars ('\\' : acc)) xs
            '/' -> runP (pStrChars ('/' : acc)) xs
            'n' -> runP (pStrChars ('\n' : acc)) xs
            'r' -> runP (pStrChars ('\r' : acc)) xs
            't' -> runP (pStrChars ('\t' : acc)) xs
            'u' ->
              let hex = take 4 xs
               in if length hex == 4 && all isHexDigit hex
                    then
                      let code = foldl (\a d -> a * 16 + digitToInt d) 0 hex
                       in runP (pStrChars (chr code : acc)) (drop 4 xs)
                    else Left "Invalid \\u escape sequence in JSON string."
            _ -> Left ("Unknown escape sequence '\\" ++ [esc] ++ "' in JSON string.")
        (c : xs) -> runP (pStrChars (c : acc)) xs

pInt :: Parser Int
pInt = Parser $ \s ->
  let (sign, rest) = case s of
        ('-' : xs) -> ("-", xs)
        xs -> ("", xs)
      (digits, rest2) = span isDigit rest
   in if null digits
        then Left "Expected integer in JSON."
        else Right (read (sign ++ digits), rest2)

pArray :: Parser [JVal]
pArray = do
  _ <- expectChar '['
  skipWs
  mc <- peekChar
  case mc of
    Just ']' -> expectChar ']' *> pure []
    _ -> go []
  where
    go acc = do
      v <- pValue
      skipWs
      mc <- peekChar
      case mc of
        Just ',' -> expectChar ',' *> go (v : acc)
        Just ']' -> expectChar ']' *> pure (reverse (v : acc))
        _ -> Parser $ \_ -> Left "Expected ',' or ']' in JSON array."

pObject :: Parser [(String, JVal)]
pObject = do
  _ <- expectChar '{'
  skipWs
  mc <- peekChar
  case mc of
    Just '}' -> expectChar '}' *> pure []
    _ -> go []
  where
    go acc = do
      skipWs
      k <- pString
      skipWs
      _ <- expectChar ':'
      v <- pValue
      skipWs
      mc <- peekChar
      case mc of
        Just ',' -> expectChar ',' *> go ((k, v) : acc)
        Just '}' -> expectChar '}' *> pure (reverse ((k, v) : acc))
        _ -> Parser $ \_ -> Left "Expected ',' or '}' in JSON object."

lookupField :: String -> [(String, JVal)] -> Either String JVal
lookupField k obj =
  case lookup k obj of
    Just v -> Right v
    Nothing -> Left ("Missing required JSON field '" ++ k ++ "'.")

decodePriority :: String -> Either String Priority
decodePriority s =
  case s of
    "Low" -> Right Low
    "Medium" -> Right Medium
    "High" -> Right High
    "Critical" -> Right Critical
    _ -> Left ("Invalid priority value '" ++ s ++ "'. Expected Low, Medium, High, or Critical.")

decodeCard :: JVal -> Either String Card
decodeCard (JObj obj) = do
  cid <- lookupField "id" obj >>= expectNum "id"
  title <- lookupField "title" obj >>= expectStr "title"
  desc <- lookupField "desc" obj >>= expectStr "desc"
  prioStr <- lookupField "priority" obj >>= expectStr "priority"
  prio <- decodePriority prioStr
  tagVals <- lookupField "tags" obj >>= expectArr "tags"
  tags <- mapM (expectStr "tags[]") tagVals
  created <- lookupField "created" obj >>= expectStr "created"
  return (Card cid title desc prio tags created)
decodeCard _ = Left "Each card in JSON must be an object."

decodeColumn :: JVal -> Either String Column
decodeColumn (JObj obj) = do
  name <- lookupField "name" obj >>= expectStr "name"
  cardVals <- lookupField "cards" obj >>= expectArr "cards"
  cards <- mapM decodeCard cardVals
  return (Column name cards)
decodeColumn _ = Left "Each column in JSON must be an object."

expectNum :: String -> JVal -> Either String Int
expectNum _ (JNum n) = Right n
expectNum f _ = Left ("Field '" ++ f ++ "' must be an integer.")

expectStr :: String -> JVal -> Either String String
expectStr _ (JStr s) = Right s
expectStr f _ = Left ("Field '" ++ f ++ "' must be a string.")

expectArr :: String -> JVal -> Either String [JVal]
expectArr _ (JArr xs) = Right xs
expectArr f _ = Left ("Field '" ++ f ++ "' must be an array.")

decodeBoard :: String -> Either String Board
decodeBoard content = do
  val <- parseJson content
  case val of
    JObj obj -> do
      title <- lookupField "title" obj >>= expectStr "title"
      nextId <- lookupField "nextId" obj >>= expectNum "nextId"
      colVals <- lookupField "columns" obj >>= expectArr "columns"
      cols <- mapM decodeColumn colVals
      return (Board title cols nextId)
    _ -> Left "Top-level JSON value must be an object."
