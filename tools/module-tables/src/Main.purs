-- | `module-tables` — write each module's tables from Harmonia.
-- |
-- | Every output is a pure `String` computed from a `Harmonia.Modules.*`
-- | value; this module only decides where the strings go. That split keeps the
-- | printers testable and the firmware trees out of the library: Harmonia
-- | knows the tables, the command line knows the paths.
-- |
-- |     spago run                          -- every output into out/
-- |     spago run -- --out DIR             -- every output into DIR
-- |     spago run -- --tables P --json Q   -- just those outputs, to those paths
-- |
-- | A flag may repeat (`--json a.json --json b.json`), so one run can write the
-- | harmonia copy and the firmware copy of the same file.
module Main (main) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)
import Node.Encoding (Encoding(..))
import Node.FS.Perms (all, mkPerms)
import Node.FS.Sync (mkdir', writeTextFile)
import Node.Path as Path
import Node.Process (argv, exit')

import Harmonia.Modules.PlaitsMcMullen as PlaitsMcMullen
import Harmonia.Modules.RingsChords as RingsChords
import ModuleTables.Json (manifestJson, print)
import ModuleTables.PlaitsMcMullen (candidatesHeader, goldenHeader, goldenSteps, tablesHeader)
import ModuleTables.RingsChords as RingsChordsTables

-- | One file a firmware needs. `key` is its command-line flag (`--key path`)
-- | and must be unique across firmwares; `fileName` is its name under `--out`.
type Output = { key :: String, fileName :: String, content :: String }

-- | Every firmware's outputs. A new firmware adds its entries here. McMullen's
-- | keep their original flat names under `--out`; later firmwares go in a
-- | directory of their own, with the file names their tree uses, so
-- | `out/<firmware>/` mirrors what gets copied across.
outputs :: Array Output
outputs =
  [ { key: "tables", fileName: "mcmullen_tables.h", content: tablesHeader }
  , { key: "candidates", fileName: "mcmullen_candidates.h", content: candidatesHeader }
  , { key: "golden", fileName: "mcmullen_golden.h", content: goldenHeader }
  , { key: "json", fileName: "plaits-mcmullen.json", content: print (manifestJson PlaitsMcMullen.manifest) }
  , { key: "rings-chords-tables", fileName: "rings-chords/chord_tables.cc", content: RingsChordsTables.tablesSource }
  , { key: "rings-chords-header", fileName: "rings-chords/chord_tables.h", content: RingsChordsTables.tablesHeader }
  , { key: "rings-chords-json", fileName: "rings-chords/chords.json", content: print (manifestJson RingsChords.manifest) }
  ]

type Plan = { out :: Maybe String, targets :: Array { key :: String, path :: String } }

parse :: Array String -> Plan -> Either String Plan
parse args plan = case Array.uncons args of
  Nothing -> Right plan
  Just { head: flag, tail } -> case Array.uncons tail of
    Nothing -> Left ("missing a path after " <> flag)
    Just { head: path, tail: rest } ->
      if flag == "--out" then parse rest (plan { out = Just path })
      else case Array.find (\o -> "--" <> o.key == flag) outputs of
        Just o -> parse rest (plan { targets = Array.snoc plan.targets { key: o.key, path } })
        Nothing -> Left ("unknown flag " <> flag)

writeTo :: String -> String -> Effect Unit
writeTo path content = do
  mkdir' (Path.dirname path) { recursive: true, mode: mkPerms all all all }
  writeTextFile UTF8 path content
  log ("wrote " <> path)

main :: Effect Unit
main = do
  args <- Array.drop 2 <$> argv
  case parse args { out: Nothing, targets: [] } of
    Left problem -> do
      log ("module-tables: " <> problem)
      log ("flags: --out DIR" <> Array.foldMap (\o -> ", --" <> o.key <> " PATH") outputs)
      exit' 1
    Right plan -> do
      let
        directory = case plan.out, Array.null plan.targets of
          Nothing, true -> Just "out"
          d, _ -> d
      for_ directory \dir ->
        for_ outputs \o -> writeTo (Path.concat [ dir, o.fileName ]) o.content
      for_ plan.targets \t ->
        for_ (Array.find (\o -> o.key == t.key) outputs) \o -> writeTo t.path o.content
      log (show (Array.length goldenSteps) <> " golden steps")
