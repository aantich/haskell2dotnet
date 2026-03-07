module Web.Template
  ( Template(..)
  , TemplatePart(..)
  , TemplateContext(..)
  , parseTemplate
  , renderTemplate
  , mkContext
  , addVar
  , addList
  ) where

import qualified Data.Map.Strict as Map

data Template = Template [TemplatePart]
  deriving (Show, Eq)

data TemplatePart
  = Literal String
  | Variable String
  | Loop String String [TemplatePart]      -- collection name, item binding, body
  | Conditional String [TemplatePart]      -- variable name, body
  deriving (Show, Eq)

data TemplateContext = TemplateContext
  (Map.Map String String)                  -- scalar variables
  (Map.Map String [Map.Map String String]) -- list variables
  deriving (Show)

-- | Parse a template string into a Template.
-- Syntax: {{name}} for variables,
--         {{#each items as item}}...{{/each}} for loops,
--         {{#if var}}...{{/if}} for conditionals.
parseTemplate :: String -> Template
parseTemplate s = Template (parseParts s)

parseParts :: String -> [TemplatePart]
parseParts [] = []
parseParts s =
  case breakOnOpen s of
    (lit, []) -> [Literal lit | not (null lit)]
    (lit, rest) ->
      let withLit = [Literal lit | not (null lit)]
      in case rest of
           ('{':'{':'#':'e':'a':'c':'h':' ':more) ->
             let (tag, after) = breakOnClose more
                 (collName, itemName) = parseEachTag tag
                 (body, remainder) = findClosing "each" after
             in withLit ++ [Loop collName itemName (parseParts body)] ++ parseParts remainder
           ('{':'{':'#':'i':'f':' ':more) ->
             let (varName, after) = breakOnClose more
                 (body, remainder) = findClosing "if" after
             in withLit ++ [Conditional (trim varName) (parseParts body)] ++ parseParts remainder
           ('{':'{':more) ->
             let (varName, after) = breakOnClose more
             in withLit ++ [Variable (trim varName)] ++ parseParts after
           _ ->
             withLit ++ [Literal (take 2 rest)] ++ parseParts (drop 2 rest)

-- | Break on "{{" — returns (before, from "{{" onwards)
breakOnOpen :: String -> (String, String)
breakOnOpen [] = ([], [])
breakOnOpen ('{':'{':rest) = ([], '{':'{':rest)
breakOnOpen (c:cs) = let (before, after) = breakOnOpen cs in (c:before, after)

-- | Break on "}}" — returns (inside, after "}}")
breakOnClose :: String -> (String, String)
breakOnClose [] = ([], [])
breakOnClose ('}':'}':rest) = ([], rest)
breakOnClose (c:cs) = let (inside, after) = breakOnClose cs in (c:inside, after)

-- | Parse "items as item" into ("items", "item")
parseEachTag :: String -> (String, String)
parseEachTag s =
  case break (== ' ') (trim s) of
    (coll, rest) ->
      case stripPrefix "as " (trim rest) of
        Just itemName -> (trim coll, trim itemName)
        Nothing       -> (trim coll, "item")

stripPrefix :: String -> String -> Maybe String
stripPrefix [] s = Just s
stripPrefix (p:ps) (c:cs)
  | p == c    = stripPrefix ps cs
  | otherwise = Nothing
stripPrefix _ [] = Nothing

-- | Find the matching closing tag {{/tagName}}, returning (body, remainder).
findClosing :: String -> String -> (String, String)
findClosing tagName s = go 0 [] s
  where
    closeTag = "{{/" ++ tagName ++ "}}"
    openTag  = "{{#" ++ tagName

    go :: Int -> String -> String -> (String, String)
    go _ acc [] = (reverse acc, [])
    go depth acc remaining
      | startsWith closeTag remaining && depth == 0 =
          (reverse acc, drop (length closeTag) remaining)
      | startsWith closeTag remaining =
          go (depth - 1) (reverse (take (length closeTag) remaining) ++ acc) (drop (length closeTag) remaining)
      | startsWith openTag remaining =
          let tagLen = length openTag
          in go (depth + 1) (reverse (take tagLen remaining) ++ acc) (drop tagLen remaining)
      | otherwise =
          go depth (head remaining : acc) (tail remaining)

startsWith :: String -> String -> Bool
startsWith [] _ = True
startsWith _ [] = False
startsWith (p:ps) (c:cs) = p == c && startsWith ps cs

trim :: String -> String
trim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')

-- | Render a template with the given context.
renderTemplate :: TemplateContext -> Template -> String
renderTemplate ctx (Template parts) = concatMap (renderPart ctx) parts

renderPart :: TemplateContext -> TemplatePart -> String
renderPart _ (Literal s) = s
renderPart (TemplateContext vars _) (Variable name) =
  case Map.lookup name vars of
    Just val -> val
    Nothing  -> "{{" ++ name ++ "}}"
renderPart (TemplateContext vars lists) (Loop collName itemName body) =
  case Map.lookup collName lists of
    Just items -> concatMap renderItem items
    Nothing    -> ""
  where
    renderItem itemMap =
      let -- Merge item fields into vars with "item.field" style and also bare field names
          itemVars = Map.mapKeys (\k -> itemName ++ "." ++ k) itemMap
          bareVars = itemMap
          newVars  = Map.union itemVars (Map.union bareVars vars)
          newCtx   = TemplateContext newVars lists
      in concatMap (renderPart newCtx) body
renderPart (TemplateContext vars lists) (Conditional name body) =
  case Map.lookup name vars of
    Just val | not (null val) && val /= "false" ->
      let ctx = TemplateContext vars lists
      in concatMap (renderPart ctx) body
    _ -> ""

-- | Create an empty context.
mkContext :: TemplateContext
mkContext = TemplateContext Map.empty Map.empty

-- | Add a scalar variable to the context.
addVar :: String -> String -> TemplateContext -> TemplateContext
addVar k v (TemplateContext vars lists) = TemplateContext (Map.insert k v vars) lists

-- | Add a list variable to the context.
addList :: String -> [Map.Map String String] -> TemplateContext -> TemplateContext
addList k vs (TemplateContext vars lists) = TemplateContext vars (Map.insert k vs lists)
