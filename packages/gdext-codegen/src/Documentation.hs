-- | Turns the descriptions of the API dump, which are written in the markup of
-- the engine, into Haddock comments.
--
-- References such as @[method add_child]@ keep the names of the engine. Of code
-- examples the ones in GDScript are kept, and those in C# are left out. A tag
-- which is not known is kept as text.
module Documentation
  ( comment,
  )
where

import Data.Char (isSpace)
import Data.List (dropWhileEnd, intercalate, isPrefixOf, stripPrefix)

-- | A part of a description
data Block
  = -- | Markup of the engine
    Prose String
  | -- | An example, which is shown as it is
    Example String

-- | The lines of a Haddock comment for the description, or none if there is
-- nothing to say. Takes what tells whether a tag is the name of a type.
comment :: (String -> Bool) -> String -> [String]
comment isType description =
  case intercalate [""] (filter (not . null) (map render (blocks description))) of
    [] -> []
    first : rest -> ("-- | " ++ first) : map continued rest
  where
    continued "" = "--"
    continued line = "-- " ++ line

    render (Prose text) = intercalate [""] [[startOfLine line] | line <- map trim (lines (inline isType text)), not (null line)]
    render (Example code) = map track (dedent (map untab (trimLines (lines code))))

    track "" = ">"
    track line = "> " ++ line

-- | Splits the description at its code examples.
blocks :: String -> [Block]
blocks = go ""
  where
    go prose "" = flush prose []
    go prose text@(c : rest)
      | Just (_, after) <- opening "codeblocks" text,
        Just (inside, behind) <- upTo "[/codeblocks]" after =
          flush prose (examples inside ++ go "" behind)
      | Just (attributes, after) <- opening "codeblock" text,
        Just (inside, behind) <- upTo "[/codeblock]" after =
          flush prose ([Example inside | attributes /= "lang=csharp"] ++ go "" behind)
      | Just (_, after) <- opening "gdscript" text,
        Just (inside, behind) <- upTo "[/gdscript]" after =
          flush prose (Example inside : go "" behind)
      | Just (_, after) <- opening "csharp" text,
        Just (_, behind) <- upTo "[/csharp]" after =
          flush prose (go "" behind)
      -- Inline code may mention these tags.
      | Just (_, after) <- opening "code" text,
        Just (_, behind) <- upTo "[/code]" after =
          go (reverse (take (length text - length behind) text) ++ prose) behind
      | otherwise = go (c : prose) rest

    flush prose following = [Prose (reverse prose) | not (all isSpace prose)] ++ following

    -- The GDScript of a group of examples in several languages
    examples "" = []
    examples text@(_ : rest)
      | Just (_, after) <- opening "gdscript" text,
        Just (inside, behind) <- upTo "[/gdscript]" after =
          Example inside : examples behind
      | otherwise = examples rest

-- | The attributes of the opening tag with the name at the start of the text,
-- and what follows the tag.
opening :: String -> String -> Maybe (String, String)
opening name text = do
  rest <- stripPrefix ('[' : name) text
  case break (== ']') rest of
    ("", ']' : after) -> Just ("", after)
    (' ' : attributes, ']' : after) -> Just (attributes, after)
    _ -> Nothing

-- | What comes before the marker, and what comes after it.
upTo :: String -> String -> Maybe (String, String)
upTo marker = go ""
  where
    go before text
      | marker `isPrefixOf` text = Just (reverse before, drop (length marker) text)
      | otherwise = case text of
          "" -> Nothing
          c : rest -> go (c : before) rest

-- | Converts the markup within lines.
inline :: (String -> Bool) -> String -> String
inline isType = go
  where
    go "" = ""
    go text@('[' : rest)
      | Just (_, after) <- opening "code" text,
        Just (inside, behind) <- upTo "[/code]" after =
          monospace inside ++ go behind
      | Just (_, after) <- opening "kbd" text,
        Just (inside, behind) <- upTo "[/kbd]" after =
          monospace inside ++ go behind
      | Just (inside, behind) <- paired "b" text = "__" ++ go inside ++ "__" ++ go behind
      | Just (inside, behind) <- paired "i" text = "/" ++ go inside ++ "/" ++ go behind
      | Just after <- stripPrefix "[url=" text,
        (target, ']' : following) <- break (== ']') after,
        Just (label, behind) <- upTo "[/url]" following =
          "[" ++ go label ++ "](" ++ address target ++ ")" ++ go behind
      | Just after <- stripPrefix "[url]" text,
        Just (target, behind) <- upTo "[/url]" after =
          "<" ++ address target ++ ">" ++ go behind
      | (tag, ']' : behind) <- break (== ']') rest,
        Just converted <- single tag =
          converted ++ go behind
      | otherwise = "\\[" ++ go rest
    go ('_' : '_' : rest) = "\\_\\_" ++ go rest
    go (c : rest) = escape c ++ go rest

    paired name text = do
      after <- stripPrefix ('[' : name ++ "]") text
      upTo ("[/" ++ name ++ "]") after

    single "br" = Just "\n"
    single "lb" = Just "\\["
    single "rb" = Just "\\]"
    single tag = case break (== ' ') tag of
      (kind, ' ' : name) | kind `elem` references -> Just (monospace name)
      (name, "") | isType name -> Just (monospace name)
      _ -> Nothing

    references =
      ["annotation", "constant", "constructor", "enum", "member", "method", "operator", "param", "signal", "theme_item"]

    address target = case stripPrefix "$DOCS_URL" target of
      Just path -> "https://docs.godotengine.org/en/stable" ++ path
      Nothing -> target

-- | The text as it is, in monospace. Haddock reads markup there too.
monospace :: String -> String
monospace "" = ""
monospace text = "@" ++ escapeAll text ++ "@"
  where
    escapeAll ('_' : '_' : rest) = "\\_\\_" ++ escapeAll rest
    escapeAll (c : rest) = escape c ++ escapeAll rest
    escapeAll "" = ""

-- | The character with a backslash if Haddock could read it as markup.
escape :: Char -> String
escape c
  | c `elem` "\\/'`\"@<$#[]" = ['\\', c]
  | otherwise = [c]

-- | Keeps a line of prose from being read as a heading or a code example.
startOfLine :: String -> String
startOfLine line@(c : _)
  | c `elem` ">=" = '\\' : line
startOfLine line = line

trim :: String -> String
trim = dropWhile isSpace . dropWhileEnd isSpace

-- | Without the empty lines at the start and the end.
trimLines :: [String] -> [String]
trimLines = dropWhileEnd (all isSpace) . dropWhile (all isSpace)

untab :: String -> String
untab = concatMap (\c -> if c == '\t' then "    " else [c])

-- | Without the indentation which every line has.
dedent :: [String] -> [String]
dedent code = map (dropWhileEnd isSpace . drop shared) code
  where
    shared = case [length (takeWhile (== ' ') line) | line <- code, not (all isSpace line)] of
      [] -> 0
      indents -> minimum indents
