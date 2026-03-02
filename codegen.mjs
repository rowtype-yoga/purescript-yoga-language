// Generates src/Data/Language.purs from ISO 639-1 codes
import { readFileSync } from "fs"

const languages = JSON.parse(readFileSync("/tmp/languages.json", "utf8"))
  .sort((a, b) => a.code.localeCompare(b.code))

// "Norwegian Bokmål" -> "NorwegianBokmal"
// "Pashto, Pushto" -> "PashtoPushto"
const toConstructor = (name) =>
  name
    .normalize("NFD").replace(/[\u0300-\u036f]/g, "")
    .replace(/[^a-zA-Z0-9 ]/g, " ")
    .split(/\s+/)
    .filter(Boolean)
    .map(w => w.charAt(0).toUpperCase() + w.slice(1).toLowerCase())
    .join("")

const seen = new Set()
const entries = languages.map(l => {
  let ctor = toConstructor(l.name)
  if (seen.has(ctor)) ctor = ctor + "_" + l.code.toUpperCase()
  seen.add(ctor)
  return { ...l, ctor }
})

const n = entries.length
const lines = []

lines.push(`module Data.Language where`)
lines.push(``)
lines.push(`import Prelude`)
lines.push(``)
lines.push(`import Control.Monad.Except (throwError)`)
lines.push(`import Data.Enum (class Enum, class BoundedEnum, Cardinality(..), enumFromTo)`)
lines.push(`import Data.Maybe (Maybe(..))`)
lines.push(`import Foreign (ForeignError(..))`)
lines.push(`import Yoga.JSON (class ReadForeign, class WriteForeign, readImpl, writeImpl)`)
lines.push(``)

// ADT
lines.push(`data Language`)
entries.forEach((e, i) => {
  const prefix = i === 0 ? "  = " : "  | "
  lines.push(`${prefix}${e.ctor}`)
})
lines.push(``)
lines.push(`derive instance Eq Language`)
lines.push(`derive instance Ord Language`)
lines.push(``)
lines.push(`instance Show Language where`)
lines.push(`  show = toCode`)
lines.push(``)

// Bounded
lines.push(`instance Bounded Language where`)
lines.push(`  bottom = ${entries[0].ctor}`)
lines.push(`  top = ${entries[n - 1].ctor}`)
lines.push(``)

// Enum
lines.push(`instance Enum Language where`)
lines.push(`  succ = case _ of`)
entries.forEach((e, i) => {
  if (i < n - 1) lines.push(`    ${e.ctor} -> Just ${entries[i + 1].ctor}`)
  else lines.push(`    ${e.ctor} -> Nothing`)
})
lines.push(`  pred = case _ of`)
entries.forEach((e, i) => {
  if (i === 0) lines.push(`    ${e.ctor} -> Nothing`)
  else lines.push(`    ${e.ctor} -> Just ${entries[i - 1].ctor}`)
})
lines.push(``)

// BoundedEnum
lines.push(`instance BoundedEnum Language where`)
lines.push(`  cardinality = Cardinality ${n}`)
lines.push(`  toEnum = case _ of`)
entries.forEach((e, i) => lines.push(`    ${i} -> Just ${e.ctor}`))
lines.push(`    _ -> Nothing`)
lines.push(`  fromEnum = case _ of`)
entries.forEach((e, i) => lines.push(`    ${e.ctor} -> ${i}`))
lines.push(``)

// toCode (lowercase ISO 639-1)
lines.push(`toCode :: Language -> String`)
lines.push(`toCode = case _ of`)
entries.forEach(e => lines.push(`  ${e.ctor} -> "${e.code}"`))
lines.push(``)

// fromCode
lines.push(`fromCode :: String -> Maybe Language`)
lines.push(`fromCode = case _ of`)
entries.forEach(e => lines.push(`  "${e.code}" -> Just ${e.ctor}`))
lines.push(`  _ -> Nothing`)
lines.push(``)

// allLanguages
lines.push(`allLanguages :: Array Language`)
lines.push(`allLanguages = enumFromTo bottom top`)
lines.push(``)

// ReadForeign / WriteForeign
lines.push(`instance WriteForeign Language where`)
lines.push(`  writeImpl = toCode >>> writeImpl`)
lines.push(``)
lines.push(`instance ReadForeign Language where`)
lines.push(`  readImpl f = do`)
lines.push(`    let parse s = case fromCode s of`)
lines.push(`          Just l -> pure l`)
lines.push(`          Nothing -> throwError $ pure $ ForeignError $ "Unknown language: " <> s`)
lines.push(`    s <- readImpl f`)
lines.push(`    parse s`)
lines.push(``)

process.stdout.write(lines.join("\n") + "\n")
