module CaseCaseChecker.Style (
  expectedRoleName,
  roleDescription,
) where

import CaseCaseChecker.Types (IdentifierRole (..))
import Data.Char (isAlpha, isAlphaNum, isDigit, isLower, isUpper, toLower, toUpper)

data Decoration = Decoration
  { decorationLeadingUnderscores :: String
  , decorationCore :: String
  , decorationTrailingPrimes :: String
  , decorationTrailingHashes :: String
  }

expectedRoleName :: IdentifierRole -> String -> Maybe String
expectedRoleName role name
  | shouldSkip role name = Nothing
  | suggested == name = Nothing
  | otherwise = Just suggested
 where
  suggested = case role of
    ModuleSegment -> normalizeModuleName name
    TypeLike -> normalizeUpperCamel name
    ConstructorLike -> normalizeUpperCamel name
    ValueLike -> normalizeLowerCamel name
    FieldLike -> normalizeLowerCamel name
    TypeVariableLike -> normalizeLowerCamel name

roleDescription :: IdentifierRole -> String
roleDescription role = case role of
  ModuleSegment -> "module segment"
  TypeLike -> "type/class name"
  ConstructorLike -> "data constructor"
  ValueLike -> "value binder"
  FieldLike -> "record field"
  TypeVariableLike -> "type variable"

shouldSkip :: IdentifierRole -> String -> Bool
shouldSkip role name = case role of
  ModuleSegment -> any (not . validModuleChar) name
  _ -> unsupportedIdentifier name
 where
  validModuleChar c = c == '.' || isAlphaNum c

unsupportedIdentifier :: String -> Bool
unsupportedIdentifier name = case stripDecoration name of
  Nothing -> True
  Just decoration ->
    let core = decorationCore decoration
     in not (null core) && any (not . isIdentifierCoreChar) core

isIdentifierCoreChar :: Char -> Bool
isIdentifierCoreChar c = isAlphaNum c || c == '_'

stripDecoration :: String -> Maybe Decoration
stripDecoration raw =
  let (leadingUnderscores, afterLeadingUnderscores) = span (== '_') raw
      (beforeHashes, trailingHashes) = splitTrailing (== '#') afterLeadingUnderscores
      (core, trailingPrimes) = splitTrailing (== '\'') beforeHashes
   in if null core && null leadingUnderscores
        then Nothing
        else
          Just
            Decoration
              { decorationLeadingUnderscores = leadingUnderscores
              , decorationCore = core
              , decorationTrailingPrimes = trailingPrimes
              , decorationTrailingHashes = trailingHashes
              }

splitTrailing :: (Char -> Bool) -> String -> (String, String)
splitTrailing predicate text =
  let (suffixReversed, prefixReversed) = span predicate (reverse text)
   in (reverse prefixReversed, reverse suffixReversed)

normalizeLowerCamel :: String -> String
normalizeLowerCamel raw = case stripDecoration raw of
  Nothing -> raw
  Just decoration
    | null (decorationCore decoration) ->
        raw
    | otherwise ->
        decorationLeadingUnderscores decoration
          ++ lowerCamelWords (splitWords (decorationCore decoration))
          ++ decorationTrailingPrimes decoration
          ++ decorationTrailingHashes decoration

normalizeUpperCamel :: String -> String
normalizeUpperCamel raw = case stripDecoration raw of
  Nothing -> raw
  Just decoration
    | null (decorationCore decoration) ->
        raw
    | otherwise ->
        concatMap titleWord (splitWords (decorationCore decoration))
          ++ decorationTrailingPrimes decoration
          ++ decorationTrailingHashes decoration

normalizeModuleName :: String -> String
normalizeModuleName name =
  joinWith "." (map normalizeUpperCamel (splitOnSeparator (== '.') name))

lowerCamelWords :: [String] -> String
lowerCamelWords [] = []
lowerCamelWords (firstWord : restWords) =
  map toLower firstWord ++ concatMap titleWord restWords

titleWord :: String -> String
titleWord [] = []
titleWord word =
  let (digits, rest) = span isDigit word
   in case rest of
        [] -> digits
        firstChar : remaining ->
          digits ++ toUpper firstChar : map toLower remaining

splitWords :: String -> [String]
splitWords text = concatMap splitCamel (splitOnSeparator isWordSeparator text)

isWordSeparator :: Char -> Bool
isWordSeparator char = char == '_' || char == '-'

splitOnSeparator :: (Char -> Bool) -> String -> [String]
splitOnSeparator separator = foldr step [[]]
 where
  step char groups
    | separator char = [] : groups
    | otherwise = case groups of
        [] -> [[char]]
        current : rest -> (char : current) : rest

splitCamel :: String -> [String]
splitCamel [] = []
splitCamel (firstChar : rest) = reverse (map reverse (go [firstChar] [] rest))
 where
  go current acc [] = current : acc
  go current@(previousChar : _) acc (currentChar : remaining)
    | shouldBreak previousChar currentChar remaining =
        go [currentChar] (current : acc) remaining
    | otherwise =
        go (currentChar : current) acc remaining
  go [] _ _ = error "impossible"

  shouldBreak previousChar currentChar remaining =
    (isLower previousChar && isUpper currentChar)
      || (isUpper previousChar && isUpper currentChar && maybe False isLower (safeHead remaining))
      || (isDigit previousChar && isAlpha currentChar)

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (item : _) = Just item

joinWith :: String -> [String] -> String
joinWith _ [] = []
joinWith _ [item] = item
joinWith separator (item : items) = item ++ separator ++ joinWith separator items
