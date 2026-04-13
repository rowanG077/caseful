module Main (main) where

import CaseCaseChecker.Checker (analyzePaths)
import CaseCaseChecker.Style (expectedRoleName)
import CaseCaseChecker.Types (
  CheckReport (..),
  IdentifierRole (..),
  Violation (..),
  violationSuggestion,
 )
import Control.Monad (unless)
import Data.List (sort)
import System.Exit (exitFailure)

main :: IO ()
main = do
  styleTests
  cleanFixtureTests
  badFixtureTests
  cppFixtureTests
  moreBadFixtureTests
  patternSynonymFixtureTests
  quasiQuotesFixtureTests
  templateHaskellFixtureTests
  typeFamilyFixtureTests
  typeOperatorFixtureTests
  duplicateModuleTests

styleTests :: IO ()
styleTests = do
  assertEqual
    "value names become lowerCamelCase"
    (Just "httpServer")
    (expectedRoleName ValueLike "HTTPServer")
  assertEqual
    "snake case values become lowerCamelCase"
    (Just "httpServer")
    (expectedRoleName ValueLike "http_server")
  assertEqual
    "field names become lowerCamelCase"
    (Just "recordField")
    (expectedRoleName FieldLike "record_field")
  assertEqual
    "type variables become lowerCamelCase"
    (Just "stateVar")
    (expectedRoleName TypeVariableLike "state_var")
  assertEqual
    "type names become UpperCamelCase"
    (Just "HttpServer")
    (expectedRoleName TypeLike "HTTP_server")
  assertEqual
    "module segments normalize independently"
    (Just "Http.ServerUuid")
    (expectedRoleName ModuleSegment "HTTP.ServerUUID")
  assertEqual
    "leading underscores and primes are preserved"
    (Just "_httpServer'")
    (expectedRoleName ValueLike "_HTTP_server'")
  assertEqual
    "digits remain attached to words"
    (Just "http2Server")
    (expectedRoleName ValueLike "HTTP2_server")
  assertEqual "good lowerCamelCase stays accepted" Nothing (expectedRoleName ValueLike "httpServer")
  assertEqual "good UpperCamelCase stays accepted" Nothing (expectedRoleName TypeLike "HttpServer")
  assertEqual "operators are ignored" Nothing (expectedRoleName ValueLike "++")
  assertEqual "acronyms normalize in types" (Just "Uuid") (expectedRoleName TypeLike "UUID")

cleanFixtureTests :: IO ()
cleanFixtureTests = do
  report <- analyzePaths ["test/fixtures/Good.hs"]
  assertEqual "good fixture parse errors" [] (checkErrors report)
  assertEqual "good fixture has no suggestions" [] (map violationSuggestion (checkViolations report))

badFixtureTests :: IO ()
badFixtureTests = do
  report <- analyzePaths ["test/fixtures/Bad.hs"]
  assertEqual "fixture parse errors" [] (checkErrors report)
  let suggestions = sort (map violationSuggestion (checkViolations report))
  assertEqual
    "fixture naming suggestions"
    (sort ["HttpServer", "HttpValue", "Uuid", "badValue", "recordField", "stateVar", "stateVar"])
    suggestions

cppFixtureTests :: IO ()
cppFixtureTests = do
  report <- analyzePaths ["test/fixtures/CppUnsupported.hs"]
  assertEqual "CPP fixture parse errors" [] (checkErrors report)
  let suggestions = sort (map violationSuggestion (checkViolations report))
  assertEqual "CPP fixture suggestions" ["badValue"] suggestions

moreBadFixtureTests :: IO ()
moreBadFixtureTests = do
  report <- analyzePaths ["test/fixtures/MoreBad.hs"]
  assertEqual "more bad fixture parse errors" [] (checkErrors report)
  let suggestions = sort (map violationSuggestion (checkViolations report))
  assertEqual
    "more bad fixture naming suggestions"
    (sort ["innerValue", "innerValue'", "stateVar", "unwrapValue"])
    suggestions

patternSynonymFixtureTests :: IO ()
patternSynonymFixtureTests = do
  report <- analyzePaths ["test/fixtures/PatternSynonymsFixture.hs"]
  assertEqual "pattern synonym fixture parse errors" [] (checkErrors report)
  let suggestions = sort (map violationSuggestion (checkViolations report))
  assertEqual "pattern synonym fixture suggestions" ["BadValue"] suggestions

quasiQuotesFixtureTests :: IO ()
quasiQuotesFixtureTests = do
  report <- analyzePaths ["test/fixtures/QuasiQuotesFixture.hs"]
  assertEqual "quasi quote fixture parse errors" [] (checkErrors report)
  assertEqual "quasi quote fixture suggestions" [] (map violationSuggestion (checkViolations report))

templateHaskellFixtureTests :: IO ()
templateHaskellFixtureTests = do
  report <- analyzePaths ["test/fixtures/TemplateHaskellFixture.hs"]
  assertEqual "template haskell fixture parse errors" [] (checkErrors report)
  assertEqual
    "template haskell fixture suggestions"
    []
    (map violationSuggestion (checkViolations report))

typeFamilyFixtureTests :: IO ()
typeFamilyFixtureTests = do
  report <- analyzePaths ["test/fixtures/TypeFamiliesFixture.hs"]
  assertEqual "type family fixture parse errors" [] (checkErrors report)
  let suggestions = sort (map violationSuggestion (checkViolations report))
  assertEqual
    "type family fixture suggestions"
    (sort ["BadAssoc", "BadClass", "BadFamily"])
    suggestions

typeOperatorFixtureTests :: IO ()
typeOperatorFixtureTests = do
  report <- analyzePaths ["test/fixtures/TypeOperatorsFixture.hs"]
  assertEqual "type operator fixture parse errors" [] (checkErrors report)
  assertEqual
    "type operator fixture suggestions"
    []
    (map violationSuggestion (checkViolations report))

duplicateModuleTests :: IO ()
duplicateModuleTests = do
  report <-
    analyzePaths ["test/fixtures/duplicates/app/Main.hs", "test/fixtures/duplicates/test/Main.hs"]
  assertEqual "duplicate module fixture parse errors" [] (checkErrors report)
  let suggestions = sort (map violationSuggestion (checkViolations report))
  assertEqual "duplicate module fixture suggestions" ["mainValue"] suggestions

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual =
  unless (expected == actual) $ do
    putStrLn ("FAIL: " ++ label)
    putStrLn ("expected: " ++ show expected)
    putStrLn ("actual:   " ++ show actual)
    exitFailure
