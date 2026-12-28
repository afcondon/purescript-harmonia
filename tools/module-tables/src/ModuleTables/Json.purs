-- | `ModuleTables.Json` — a manifest as JSON, printed by hand.
-- |
-- | Hand-written rather than a codec library because the output is read by
-- | people and diffed in two repositories: the layout is part of the product.
-- | Objects break one field per line; arrays of plain values (an entry's
-- | intervals, the style names) stay on one line, so a slot reads as a table.
-- | An entry's `voicing` is always present, `null` when the module voices the
-- | chord itself, so a reader never has to guess whether it was left out.
module ModuleTables.Json
  ( Json(..)
  , print
  , manifestJson
  ) where

import Prelude

import Data.Array as Array
import Data.Int (hexadecimal, toStringAs)
import Data.Maybe (maybe)
import Data.String (joinWith)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Data.Char (toCharCode)
import Data.Tuple (Tuple(..))

import Harmonia.Manifest (Bank, Entry, Manifest, Slot)

data Json
  = JNull
  | JString String
  | JInt Int
  | JArray (Array Json)
  | JObject (Array (Tuple String Json))

-- | Pretty-print with two-space indentation and a trailing newline.
print :: Json -> String
print json = render "" json <> "\n"

render :: String -> Json -> String
render indent = case _ of
  JNull -> "null"
  JString s -> quote s
  JInt n -> show n
  JArray items
    | Array.all isScalar items -> "[" <> joinWith ", " (map (render indent) items) <> "]"
    | otherwise ->
        "[\n"
          <> joinWith ",\n" (map (\j -> inner <> render inner j) items)
          <> "\n" <> indent <> "]"
  JObject fields ->
    "{\n"
      <> joinWith ",\n" (map (\(Tuple k v) -> inner <> quote k <> ": " <> render inner v) fields)
      <> "\n" <> indent <> "}"
  where
  inner = indent <> "  "

isScalar :: Json -> Boolean
isScalar = case _ of
  JNull -> true
  JString _ -> true
  JInt _ -> true
  JArray _ -> false
  JObject _ -> false

-- | A JSON string literal. Non-ASCII text (♭, °, ♯ in chord names) is left as
-- | UTF-8, which JSON allows; quotes, backslashes and control characters are
-- | escaped.
quote :: String -> String
quote s = "\"" <> Array.foldMap escape (toCharArray s) <> "\""
  where
  escape c = case c of
    '"' -> "\\\""
    '\\' -> "\\\\"
    '\n' -> "\\n"
    '\r' -> "\\r"
    '\t' -> "\\t"
    _
      | toCharCode c < 0x20 -> "\\u" <> pad4 (toStringAs hexadecimal (toCharCode c))
      | otherwise -> fromCharArray [ c ]
  pad4 h = Array.foldMap (const "0") (Array.range 1 (4 - lengthOf h)) <> h
  lengthOf h = Array.length (toCharArray h)

manifestJson :: Manifest -> Json
manifestJson m = JObject
  [ Tuple "firmware" (JString m.firmware)
  , Tuple "moduleName" (JString m.moduleName)
  , Tuple "maxNotes" (JInt m.maxNotes)
  , Tuple "pitch" (JString m.pitch)
  , Tuple "position" (JString m.position)
  , Tuple "styles" (JArray (map JString m.styles))
  , Tuple "voicing" (JString m.voicing)
  , Tuple "banks" (JArray (map bankJson m.banks))
  ]

bankJson :: Bank -> Json
bankJson b = JObject
  [ Tuple "name" (JString b.name)
  , Tuple "transposes" (JString (show b.transposes))
  , Tuple "slots" (JArray (map slotJson b.slots))
  ]

slotJson :: Slot -> Json
slotJson s = JObject
  [ Tuple "index" (JInt s.index)
  , Tuple "name" (JString s.name)
  , Tuple "panel" (JString s.panel)
  , Tuple "entries" (JArray (map entryJson s.entries))
  ]

entryJson :: Entry -> Json
entryJson e = JObject
  [ Tuple "position" (JInt e.position)
  , Tuple "name" (JString e.name)
  , Tuple "intervals" (JArray (map JInt e.intervals))
  , Tuple "root" (JInt e.root)
  , Tuple "bass" (JInt e.bass)
  , Tuple "voicing" (maybe JNull (JArray <<< map JInt) e.voicing)
  ]
