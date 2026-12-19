module Kanflow.Markdown
  ( exportMarkdown
  ) where

import Data.List (intercalate)
import Kanflow.Types

exportMarkdown :: Board -> String
exportMarkdown board =
  unlines $
    [ "# " ++ boardTitle board
    , ""
    , "> Exported from **kanflow** (Haskell terminal Kanban)"
    , ""
    ]
      ++ concatMap renderCol (boardColumns board)
  where
    renderCol col =
      [ "## " ++ colName col ++ " (" ++ show (length (colCards col)) ++ ")"
      , ""
      ]
        ++ (if null (colCards col) then ["_No cards._", ""] else map renderCard (colCards col) ++ [""])
    renderCard c =
      let tagsStr =
            if null (cardTags c)
              then ""
              else " " ++ intercalate " " (map (\t -> "`#" ++ t ++ "`") (cardTags c))
          descStr =
            if null (cardDesc c)
              then ""
              else " — " ++ cardDesc c
       in "- **[#"
            ++ show (cardId c)
            ++ " | "
            ++ priorityLabel (cardPriority c)
            ++ "]** "
            ++ cardTitle c
            ++ descStr
            ++ tagsStr
