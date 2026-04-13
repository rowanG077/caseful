{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module CaseCaseChecker.Checker
  ( analyzePaths
  , runCli
  ) where

import CaseCaseChecker.Style (expectedRoleName, roleDescription)
import CaseCaseChecker.Types
  ( CheckReport (..)
  , FileError (..)
  , IdentifierRole (..)
  , LocatedIdentifier (..)
  , Violation (..)
  )
import Control.Exception (bracket)
import Control.Monad (forM, unless, void, when)
import Data.Char (isSpace)
import Data.Data (Data, Typeable, cast, gmapQ)
import Data.Foldable (toList)
import Data.List (nubBy, sortOn, stripPrefix)
import Data.Maybe (mapMaybe)
import qualified GHC
import qualified GHC.Data.FastString as FastString
import qualified GHC.Driver.Session as DriverSession
import qualified GHC.Hs as Hs
import qualified GHC.Hs.Type as HsType
import qualified GHC.Parser.Annotation as Annotation
import qualified GHC.Types.Name.Occurrence as Occurrence
import qualified GHC.Types.Name.Reader as Reader
import qualified GHC.Types.SourceError as SourceError
import qualified GHC.Types.SrcLoc as SrcLoc
import qualified GHC.Unit.Module.Graph as ModuleGraph
import qualified Language.Haskell.Syntax.Module.Name as ModuleName
import qualified System.Directory as Directory
import qualified System.Environment as Environment
import qualified System.Exit as Exit
import System.FilePath ((</>), takeExtension)
import qualified System.IO as IO
import qualified System.Process as Process

runCli :: IO ()
runCli = do
  arguments <- Environment.getArgs
  when (any (`elem` ["-h", "--help"]) arguments) $ do
    putStrLn usage
    Exit.exitSuccess
  let rawTargets = if null arguments then ["."]
                                else arguments
  targets <- discoverTargets rawTargets
  unless (null targets) $ do
    report <- analyzePaths targets
    printReport report
    if null (checkErrors report) && null (checkViolations report)
      then Exit.exitSuccess
      else Exit.exitFailure
  Exit.die "caseful: no .hs/.lhs/.hs-boot/.hsig files found"

usage :: String
usage =
  unlines
    [ "caseful PATH..."
    , ""
    , "Recursively checks Haskell source files for consistent identifier casing:"
    , "  * modules, types, classes, constructors -> UpperCamelCase"
    , "  * values, fields, type variables      -> lowerCamelCase"
    ]

discoverTargets :: [FilePath] -> IO [FilePath]
discoverTargets rawTargets = do
  discovered <- fmap concat (mapM discoverTarget rawTargets)
  absoluteTargets <- mapM Directory.makeAbsolute discovered
  pure (sortOn id (nubBy (==) absoluteTargets))

discoverTarget :: FilePath -> IO [FilePath]
discoverTarget path = do
  isFile <- Directory.doesFileExist path
  if isFile
    then pure [path | isSupportedSourceFile path]
    else do
      isDirectory <- Directory.doesDirectoryExist path
      if isDirectory
        then discoverDirectory path
        else pure []

discoverDirectory :: FilePath -> IO [FilePath]
discoverDirectory root = do
  entries <- Directory.listDirectory root
  fmap concat $
    forM (sortOn id entries) $ \entry -> do
      let path = root </> entry
      isDirectory <- Directory.doesDirectoryExist path
      if isDirectory
        then
          if shouldSkipDirectory entry
            then pure []
            else discoverDirectory path
        else pure [path | isSupportedSourceFile path]

shouldSkipDirectory :: FilePath -> Bool
shouldSkipDirectory entry =
  entry `elem` [".git", ".hg", ".svn", "dist", "dist-newstyle"]

isSupportedSourceFile :: FilePath -> Bool
isSupportedSourceFile path =
  takeExtension path `elem` [".hs", ".lhs", ".hs-boot", ".hsig"]

analyzePaths :: [FilePath] -> IO CheckReport
analyzePaths [] = pure (CheckReport [] [])
analyzePaths targets = do
  libDir <- trimTrailingNewline <$> Process.readProcess "ghc" ["--print-libdir"] ""
  results <- mapM (analyzePath libDir) targets
  let errors = concatMap fst results
      violations = concatMap snd results
  pure CheckReport
    { checkErrors = sortOn fileErrorPath errors
    , checkViolations = sortViolations (nubBy sameViolation violations)
    }

analyzePath :: FilePath -> FilePath -> IO ([FileError], [Violation])
analyzePath libDir target = do
  sourceText <- readFile target
  case simplifyCppVariants sourceText of
    Just variantSources ->
      analyzeCppVariants libDir target variantSources
    Nothing ->
      analyzePathDirect libDir target

analyzePathDirect :: FilePath -> FilePath -> IO ([FileError], [Violation])
analyzePathDirect libDir target =
  GHC.runGhc (Just libDir) $
    GHC.handleSourceError
      (\sourceError -> pure ([FileError target (renderSourceError sourceError)], []))
      $ do
        configureSession
        ghcTarget <- makeTarget target
        GHC.setTargets [ghcTarget]
        moduleGraph <- GHC.depanal [] False
        let moduleSummaries = ModuleGraph.mgModSummaries moduleGraph
            targetSummaries =
              filter (\summary -> GHC.ms_hspp_file summary == target) moduleSummaries
            selectedSummaries =
              if null targetSummaries && length moduleSummaries == 1
                then moduleSummaries
                else targetSummaries
        if null selectedSummaries
          then pure ([FileError target "could not load module summary"], [])
          else do
            results <- mapM analyzeSummary selectedSummaries
            pure (concatMap fst results, concatMap snd results)

analyzeCppVariants :: FilePath -> FilePath -> [String] -> IO ([FileError], [Violation])
analyzeCppVariants libDir target variantSources = do
  successfulVariantViolations <-
    forM variantSources $ \variantSource ->
      withTemporarySourceFile target variantSource $ \temporaryPath -> do
        (errors, violations) <- analyzePathDirect libDir temporaryPath
        if null errors
          then pure (Just (map (normalizeViolationPath target) violations))
          else pure Nothing
  let variantViolations = mapMaybe id successfulVariantViolations
  if null variantViolations
    then pure ([FileError target "could not simplify CPP directives into parseable branches"], [])
    else pure ([], concat variantViolations)

normalizeViolationPath :: FilePath -> Violation -> Violation
normalizeViolationPath target violation =
  let identifier = violationIdentifier violation
  in violation
       { violationIdentifier =
           identifier
             { identifierFile = target
             }
       }

configureSession :: GHC.Ghc ()
configureSession = do
  dynFlags <- GHC.getSessionDynFlags
  void $ GHC.setSessionDynFlags dynFlags {DriverSession.ghcLink = DriverSession.NoLink}

makeTarget :: FilePath -> GHC.Ghc GHC.Target
makeTarget path = GHC.guessTarget path Nothing Nothing

analyzeSummary :: GHC.ModSummary -> GHC.Ghc ([FileError], [Violation])
analyzeSummary summary =
  GHC.handleSourceError
    (\sourceError -> pure ([FileError (GHC.ms_hspp_file summary) (renderSourceError sourceError)], []))
    $ do
      parsedModule <- GHC.parseModule summary
      pure ([], collectViolations (GHC.pm_parsed_source parsedModule))

renderSourceError :: SourceError.SourceError -> String
renderSourceError = show

data CppSegment
  = PlainLine String
  | DirectiveLine
  | Conditional [CppBranch]

newtype CppBranch = CppBranch [CppSegment]

data CppDirective
  = CppIf
  | CppElif
  | CppElse
  | CppEndif
  | CppOther
  | NotCppDirective
  deriving (Eq)

simplifyCppVariants :: String -> Maybe [String]
simplifyCppVariants sourceText = do
  (segments, sawCpp, remainingLines) <- parseCppSegments (lines sourceText)
  if sawCpp && null remainingLines
    then Just (map unlines (renderCppVariants segments))
    else Nothing

parseCppSegments :: [String] -> Maybe ([CppSegment], Bool, [String])
parseCppSegments [] =
  Just ([], False, [])
parseCppSegments allLines@(line : remainingLines) = case classifyCppDirective line of
  CppElif ->
    Just ([], True, allLines)
  CppElse ->
    Just ([], True, allLines)
  CppEndif ->
    Just ([], True, allLines)
  CppIf -> do
    (conditional, linesAfterConditional) <- parseCppConditional remainingLines
    (segments, sawCpp, trailingLines) <- parseCppSegments linesAfterConditional
    Just (conditional : segments, True || sawCpp, trailingLines)
  CppOther -> do
    (segments, sawCpp, trailingLines) <- parseCppSegments remainingLines
    Just (DirectiveLine : segments, True || sawCpp, trailingLines)
  NotCppDirective -> do
    (segments, sawCpp, trailingLines) <- parseCppSegments remainingLines
    Just (PlainLine line : segments, sawCpp, trailingLines)

parseCppConditional :: [String] -> Maybe (CppSegment, [String])
parseCppConditional sourceLines = do
  (branchSegments, _, remainingLines) <- parseCppSegments sourceLines
  parseCppBranches [CppBranch branchSegments] remainingLines
 where
  parseCppBranches :: [CppBranch] -> [String] -> Maybe (CppSegment, [String])
  parseCppBranches _ [] =
    Nothing
  parseCppBranches branches (line : trailingLines) = case classifyCppDirective line of
    CppElif -> do
      (branchSegments, _, remainingLines) <- parseCppSegments trailingLines
      parseCppBranches (branches ++ [CppBranch branchSegments]) remainingLines
    CppElse -> do
      (branchSegments, _, remainingLines) <- parseCppSegments trailingLines
      parseCppBranches (branches ++ [CppBranch branchSegments]) remainingLines
    CppEndif ->
      Just (Conditional branches, trailingLines)
    _ ->
      Nothing

classifyCppDirective :: String -> CppDirective
classifyCppDirective line =
  let trimmed = dropWhile isSpace line
  in if matchesDirective "#ifdef" trimmed || matchesDirective "#ifndef" trimmed || matchesDirective "#if" trimmed
      then CppIf
      else
        if matchesDirective "#elif" trimmed
          then CppElif
          else
            if matchesDirective "#else" trimmed
              then CppElse
              else
                if matchesDirective "#endif" trimmed
                  then CppEndif
                  else
                    if any (`matchesDirective` trimmed) ["#define", "#undef", "#include", "#error", "#warning", "#line", "#pragma"]
                      then CppOther
                      else NotCppDirective

matchesDirective :: String -> String -> Bool
matchesDirective directive text =
  case stripPrefix directive text of
    Just rest ->
      case rest of
        [] ->
          True
        firstChar : _ ->
          isSpace firstChar
    Nothing ->
      False

renderCppVariants :: [CppSegment] -> [[String]]
renderCppVariants [] =
  [[]]
renderCppVariants (segment : segments) =
  [ renderedSegment ++ renderedTail
  | renderedSegment <- renderCppSegmentVariants segment
  , renderedTail <- renderCppVariants segments
  ]

renderCppSegmentVariants :: CppSegment -> [[String]]
renderCppSegmentVariants segment = case segment of
  PlainLine line ->
    [[line]]
  DirectiveLine ->
    [[""]]
  Conditional branches ->
    [ concatMap (renderCppBranch chosenBranchIndex chosenBranchLines) (zip [0 ..] branches) ++ [""]
    | (chosenBranchIndex, CppBranch chosenBranchSegments) <- zip [0 ..] branches
    , chosenBranchLines <- renderCppVariants chosenBranchSegments
    ]

renderCppBranch :: Int -> [String] -> (Int, CppBranch) -> [String]
renderCppBranch chosenBranchIndex chosenBranchLines (branchIndex, CppBranch branchSegments)
  | branchIndex == chosenBranchIndex =
      "" : chosenBranchLines
  | otherwise =
      "" : blankCppSegments branchSegments

blankCppSegments :: [CppSegment] -> [String]
blankCppSegments =
  concatMap blankCppSegment

blankCppSegment :: CppSegment -> [String]
blankCppSegment segment = case segment of
  PlainLine _ ->
    [""]
  DirectiveLine ->
    [""]
  Conditional branches ->
    concatMap (\(CppBranch branchSegments) -> "" : blankCppSegments branchSegments) branches ++ [""]

withTemporarySourceFile :: FilePath -> String -> (FilePath -> IO result) -> IO result
withTemporarySourceFile target sourceText action = do
  temporaryDirectory <- Directory.getTemporaryDirectory
  let extension = takeExtension target
      template =
        "caseful-cpp"
          ++ if null extension
              then ".hs"
              else extension
  bracket
    (do
       (temporaryPath, handle) <- IO.openTempFile temporaryDirectory template
       IO.hPutStr handle sourceText
       IO.hClose handle
       pure temporaryPath)
    Directory.removeFile
    action

collectViolations :: SrcLoc.GenLocated SrcLoc.SrcSpan (Hs.HsModule GHC.GhcPs) -> [Violation]
collectViolations locatedModule =
  mapMaybe violationForIdentifier collected
 where
  moduleIdentifiers = collectModuleIdentifiers locatedModule
  typeLikeIdentifiers = collectTypeLikeIdentifiers locatedModule
  typeVariableIdentifiers = collectTypeVariables locatedModule
  valueIdentifiers = collectValueIdentifiers locatedModule
  collected =
    moduleIdentifiers
      ++ typeLikeIdentifiers
      ++ typeVariableIdentifiers
      ++ valueIdentifiers

violationForIdentifier :: LocatedIdentifier -> Maybe Violation
violationForIdentifier identifier =
  Violation identifier <$> expectedRoleName (identifierRole identifier) (identifierName identifier)

sameViolation :: Violation -> Violation -> Bool
sameViolation left right =
  let leftIdentifier = violationIdentifier left
      rightIdentifier = violationIdentifier right
      leftStart = SrcLoc.realSrcSpanStart (identifierSpan leftIdentifier)
      rightStart = SrcLoc.realSrcSpanStart (identifierSpan rightIdentifier)
  in identifierFile leftIdentifier == identifierFile rightIdentifier
      && SrcLoc.srcLocLine leftStart == SrcLoc.srcLocLine rightStart
      && SrcLoc.srcLocCol leftStart == SrcLoc.srcLocCol rightStart
      && identifierRole leftIdentifier == identifierRole rightIdentifier
      && identifierName leftIdentifier == identifierName rightIdentifier

sortViolations :: [Violation] -> [Violation]
sortViolations =
  sortOn
    (\violation ->
       let identifier = violationIdentifier violation
           start = SrcLoc.realSrcSpanStart (identifierSpan identifier)
       in (identifierFile identifier, SrcLoc.srcLocLine start, SrcLoc.srcLocCol start, identifierName identifier))

collectModuleIdentifiers :: SrcLoc.GenLocated SrcLoc.SrcSpan (Hs.HsModule GHC.GhcPs) -> [LocatedIdentifier]
collectModuleIdentifiers locatedModule = case GHC.hsmodName (SrcLoc.unLoc locatedModule) of
  Nothing -> []
  Just moduleName ->
    [ LocatedIdentifier
        { identifierFile = path
        , identifierSpan = segmentSpan
        , identifierRole = ModuleSegment
        , identifierName = segment
        }
    | let path = spanFile moduleName
    , (segmentSpan, segment) <- moduleSegments moduleName
    ]

moduleSegments :: Hs.LocatedA Hs.ModuleName -> [(SrcLoc.RealSrcSpan, String)]
moduleSegments locatedName =
  case realSpan locatedName of
    Nothing -> []
    Just spanValue ->
      let moduleText = ModuleName.moduleNameString (SrcLoc.unLoc locatedName)
      in map (\segment -> (spanValue, segment)) (splitOnDot moduleText)

splitOnDot :: String -> [String]
splitOnDot [] = []
splitOnDot text =
  case break (== '.') text of
    (segment, []) -> [segment]
    (segment, _ : rest) -> segment : splitOnDot rest

collectTypeLikeIdentifiers :: SrcLoc.GenLocated SrcLoc.SrcSpan (Hs.HsModule GHC.GhcPs) -> [LocatedIdentifier]
collectTypeLikeIdentifiers locatedModule =
  concatMap declarationIdentifiers (Hs.hsmodDecls (SrcLoc.unLoc locatedModule))
 where
  declarationIdentifiers :: Hs.LHsDecl GHC.GhcPs -> [LocatedIdentifier]
  declarationIdentifiers (SrcLoc.L location declarationNode) = case declarationNode of
    Hs.TyClD _ tyClDeclaration ->
      tyClIdentifiers (SrcLoc.L location tyClDeclaration)
    Hs.KindSigD _ (Hs.StandaloneKindSig _ name _) ->
      maybe [] (\spanValue -> [mkLocated spanValue name TypeLike]) (realSpan name)
    Hs.ForD _ (Hs.ForeignImport _ name _ _) ->
      maybe [] (\spanValue -> [mkLocated spanValue name ValueLike]) (realSpan name)
    _ ->
      []

  tyClIdentifiers :: Hs.LTyClDecl GHC.GhcPs -> [LocatedIdentifier]
  tyClIdentifiers (SrcLoc.L _ tyClDeclaration) = case tyClDeclaration of
    Hs.FamDecl {} ->
      let familyDeclaration = Hs.tcdFam tyClDeclaration
          name = Hs.fdLName familyDeclaration
      in maybe [] (\spanValue -> [mkLocated spanValue name TypeLike]) (realSpan name)
    Hs.SynDecl {} ->
      let name = Hs.tcdLName tyClDeclaration
      in maybe [] (\spanValue -> [mkLocated spanValue name TypeLike]) (realSpan name)
    Hs.DataDecl {} ->
      let name = Hs.tcdLName tyClDeclaration
          dataDefn = Hs.tcdDataDefn tyClDeclaration
      in maybe [] (\spanValue -> [mkLocated spanValue name TypeLike]) (realSpan name)
        ++ constructorIdentifiers (dataDefnConstructors dataDefn)
        ++ dedupeByName (fieldIdentifiers (dataDefnConstructors dataDefn))
    Hs.ClassDecl {} ->
      let name = Hs.tcdLName tyClDeclaration
          associatedTypes = Hs.tcdATs tyClDeclaration
      in maybe [] (\spanValue -> [mkLocated spanValue name TypeLike]) (realSpan name)
        ++ concatMap associatedTypeIdentifiers associatedTypes

  mkLocated :: SrcLoc.RealSrcSpan -> Hs.LIdP GHC.GhcPs -> IdentifierRole -> LocatedIdentifier
  mkLocated spanValue locatedName role =
    let name = Occurrence.occNameString (Reader.rdrNameOcc (SrcLoc.unLoc locatedName))
    in LocatedIdentifier
         { identifierFile = unpackPath spanValue
         , identifierSpan = spanValue
         , identifierRole = role
         , identifierName = name
         }

  associatedTypeIdentifiers :: Hs.LFamilyDecl GHC.GhcPs -> [LocatedIdentifier]
  associatedTypeIdentifiers (SrcLoc.L _ familyDeclaration) = case familyDeclaration of
    Hs.FamilyDecl {} ->
      let name = Hs.fdLName familyDeclaration
      in maybe [] (\spanValue -> [mkLocated spanValue name TypeLike]) (realSpan name)

  constructorIdentifiers :: [Hs.LConDecl GHC.GhcPs] -> [LocatedIdentifier]
  constructorIdentifiers =
    concatMap conDeclIdentifiers

  conDeclIdentifiers :: Hs.LConDecl GHC.GhcPs -> [LocatedIdentifier]
  conDeclIdentifiers (SrcLoc.L _ constructorDeclaration) = case constructorDeclaration of
    Hs.ConDeclH98 {} ->
      let name = Hs.con_name constructorDeclaration
      in maybe [] (\spanValue -> [mkLocated spanValue name ConstructorLike]) (realSpan name)
    Hs.ConDeclGADT {} ->
      let names = Hs.con_names constructorDeclaration
      in mapMaybe (\name -> fmap (\spanValue -> mkLocated spanValue name ConstructorLike) (realSpan name)) (toList names)

  fieldIdentifiers :: [Hs.LConDecl GHC.GhcPs] -> [LocatedIdentifier]
  fieldIdentifiers =
    concatMap conDeclFieldIdentifiers

  conDeclFieldIdentifiers :: Hs.LConDecl GHC.GhcPs -> [LocatedIdentifier]
  conDeclFieldIdentifiers (SrcLoc.L _ constructorDeclaration) = case constructorDeclaration of
    Hs.ConDeclH98 {} -> case Hs.con_args constructorDeclaration of
      Hs.RecCon recordFields ->
        recordFieldIdentifiers (SrcLoc.unLoc recordFields)
      _ ->
        []
    Hs.ConDeclGADT {} -> case Hs.con_g_args constructorDeclaration of
#if MIN_VERSION_ghc(9,10,0)
      Hs.RecConGADT _ recordFields ->
        recordFieldIdentifiers (SrcLoc.unLoc recordFields)
#else
      Hs.RecConGADT recordFields _ ->
        recordFieldIdentifiers (SrcLoc.unLoc recordFields)
#endif
      _ ->
        []

  recordFieldIdentifiers :: [LRecordField GHC.GhcPs] -> [LocatedIdentifier]
  recordFieldIdentifiers =
    concatMap conDeclRecFieldIdentifiers

  conDeclRecFieldIdentifiers :: LRecordField GHC.GhcPs -> [LocatedIdentifier]
  conDeclRecFieldIdentifiers (SrcLoc.L _ recordField) =
    concatMap fieldOccurrenceIdentifier (recordFieldNames recordField)

  fieldOccurrenceIdentifier :: HsType.LFieldOcc GHC.GhcPs -> [LocatedIdentifier]
  fieldOccurrenceIdentifier fieldOccurrence =
    let fieldLabel = HsType.foLabel (SrcLoc.unLoc fieldOccurrence)
    in maybe []
      (\spanValue -> [mkLocated spanValue fieldLabel FieldLike])
      (realSpan fieldLabel)

  dedupeByName :: [LocatedIdentifier] -> [LocatedIdentifier]
  dedupeByName =
    nubBy (\left right -> identifierName left == identifierName right)

#if MIN_VERSION_ghc(9,14,0)
type LRecordField pass = Hs.LHsConDeclRecField pass

recordFieldNames :: Hs.HsConDeclRecField pass -> [HsType.LFieldOcc pass]
recordFieldNames recordField = case recordField of
  Hs.HsConDeclRecField {} ->
    Hs.cdrf_names recordField
  Hs.XConDeclRecField _ ->
    []
#else
type LRecordField pass = HsType.LConDeclField pass

recordFieldNames :: HsType.ConDeclField pass -> [HsType.LFieldOcc pass]
recordFieldNames recordField = case recordField of
  HsType.ConDeclField {} ->
    HsType.cd_fld_names recordField
  HsType.XConDeclField _ ->
    []
#endif

dataDefnConstructors :: Hs.HsDataDefn GHC.GhcPs -> [Hs.LConDecl GHC.GhcPs]
dataDefnConstructors dataDefn = case Hs.dd_cons dataDefn of
  Hs.NewTypeCon constructorDeclaration ->
    [constructorDeclaration]
  Hs.DataTypeCons _ constructorDeclarations ->
    constructorDeclarations

collectTypeVariables :: SrcLoc.GenLocated SrcLoc.SrcSpan (Hs.HsModule GHC.GhcPs) -> [LocatedIdentifier]
collectTypeVariables =
  collectEverywhere collectVars
 where
  collectVars :: Hs.LHsQTyVars GHC.GhcPs -> [LocatedIdentifier]
  collectVars tyVars =
    [ LocatedIdentifier
        { identifierFile = unpackPath spanValue
        , identifierSpan = spanValue
        , identifierRole = TypeVariableLike
        , identifierName = Occurrence.occNameString (Reader.rdrNameOcc (SrcLoc.unLoc locatedName))
        }
    | locatedName <- HsType.hsLTyVarLocNames tyVars
    , Just spanValue <- [realSpan locatedName]
    ]

collectValueIdentifiers :: SrcLoc.GenLocated SrcLoc.SrcSpan (Hs.HsModule GHC.GhcPs) -> [LocatedIdentifier]
collectValueIdentifiers locatedModule =
  concatMap declarationIdentifiers (Hs.hsmodDecls (SrcLoc.unLoc locatedModule))
    ++ collectEverywhere bindIdentifiers locatedModule
    ++ collectEverywhere patternIdentifiers locatedModule
    ++ collectEverywhere classOpIdentifiers locatedModule
 where
  declarationIdentifiers :: Hs.LHsDecl GHC.GhcPs -> [LocatedIdentifier]
  declarationIdentifiers (SrcLoc.L _ declaration) = case declaration of
    Hs.ValD _ binding -> bindIdentifiers binding
    _ -> []

  bindIdentifiers :: Hs.HsBindLR GHC.GhcPs GHC.GhcPs -> [LocatedIdentifier]
  bindIdentifiers binding = case binding of
    Hs.FunBind {} ->
      let name = Hs.fun_id binding
      in maybe [] (\spanValue -> [mkIdentifier spanValue name ValueLike]) (realSpan name)
    Hs.PatBind {} ->
      patternIdentifiers (Hs.pat_lhs binding)
    Hs.VarBind {} ->
      []
    Hs.PatSynBind _ patSynBind ->
      let name = Hs.psb_id patSynBind
      in maybe [] (\spanValue -> [mkIdentifier spanValue name (patternSynonymRole name)]) (realSpan name)

  classOpIdentifiers :: Hs.LSig GHC.GhcPs -> [LocatedIdentifier]
  classOpIdentifiers (SrcLoc.L _ signature) = case signature of
    Hs.ClassOpSig _ _ names _ ->
      mapMaybe (\name -> fmap (\spanValue -> mkIdentifier spanValue name ValueLike) (realSpan name)) names
    _ ->
      []

  patternIdentifiers :: Hs.LPat GHC.GhcPs -> [LocatedIdentifier]
  patternIdentifiers (SrcLoc.L _ patternNode) = case patternNode of
    Hs.WildPat _ -> []
    Hs.VarPat _ name ->
      maybe [] (\spanValue -> [mkIdentifier spanValue name ValueLike]) (realSpan name)
    Hs.LazyPat _ innerPattern ->
      patternIdentifiers innerPattern
#if MIN_VERSION_ghc(9,10,0)
    Hs.AsPat _ name innerPattern ->
#else
    Hs.AsPat _ name _ innerPattern ->
#endif
      maybe [] (\spanValue -> mkIdentifier spanValue name ValueLike : patternIdentifiers innerPattern) (realSpan name)
#if MIN_VERSION_ghc(9,10,0)
    Hs.ParPat _ innerPattern ->
#else
    Hs.ParPat _ _ innerPattern _ ->
#endif
      patternIdentifiers innerPattern
    Hs.BangPat _ innerPattern ->
      patternIdentifiers innerPattern
    Hs.ListPat _ patterns ->
      concatMap patternIdentifiers patterns
    Hs.TuplePat _ patterns _ ->
      concatMap patternIdentifiers patterns
#if MIN_VERSION_ghc(9,12,0)
    Hs.OrPat _ patterns ->
      foldMap patternIdentifiers patterns
#endif
    Hs.SumPat _ innerPattern _ _ ->
      patternIdentifiers innerPattern
    Hs.ConPat {} ->
      conPatIdentifiers (Hs.pat_args patternNode)
    Hs.ViewPat _ _ innerPattern ->
      patternIdentifiers innerPattern
    Hs.SplicePat _ _ ->
      []
    Hs.LitPat _ _ ->
      []
    Hs.NPat _ _ _ _ ->
      []
    Hs.NPlusKPat _ name _ _ _ _ ->
      maybe [] (\spanValue -> [mkIdentifier spanValue name ValueLike]) (realSpan name)
    Hs.SigPat _ innerPattern _ ->
      patternIdentifiers innerPattern
#if MIN_VERSION_ghc(9,10,0)
    Hs.EmbTyPat _ _ ->
      []
    Hs.InvisPat _ _ ->
      []
#endif

  conPatIdentifiers arguments = case arguments of
#if MIN_VERSION_ghc(9,14,0)
    Hs.PrefixCon patterns ->
#else
    Hs.PrefixCon _ patterns ->
#endif
      concatMap patternIdentifiers patterns
    Hs.InfixCon leftPattern rightPattern ->
      patternIdentifiers leftPattern ++ patternIdentifiers rightPattern
    Hs.RecCon recordFields ->
      concatMap recordFieldIdentifiers (Hs.rec_flds recordFields)

  recordFieldIdentifiers :: Hs.LHsRecField GHC.GhcPs (Hs.LPat GHC.GhcPs) -> [LocatedIdentifier]
  recordFieldIdentifiers (SrcLoc.L _ (Hs.HsFieldBind _ fieldLabel fieldPattern isPun))
    | isPun =
        let fieldName = HsType.foLabel (SrcLoc.unLoc fieldLabel)
        in maybe []
          (\spanValue -> [mkIdentifier spanValue fieldName ValueLike])
          (realSpan fieldName)
    | otherwise =
        patternIdentifiers fieldPattern

  patternSynonymRole :: Hs.LIdP GHC.GhcPs -> IdentifierRole
  patternSynonymRole name
    | Occurrence.isDataOcc (Reader.rdrNameOcc (SrcLoc.unLoc name)) = ConstructorLike
    | otherwise = ValueLike

  mkIdentifier :: SrcLoc.RealSrcSpan -> Hs.LIdP GHC.GhcPs -> IdentifierRole -> LocatedIdentifier
  mkIdentifier spanValue locatedName role =
    let name = Occurrence.occNameString (Reader.rdrNameOcc (SrcLoc.unLoc locatedName))
    in LocatedIdentifier
         { identifierFile = unpackPath spanValue
         , identifierSpan = spanValue
         , identifierRole = role
         , identifierName = name
         }

collectEverywhere :: forall target source result. (Data source, Typeable target) => (target -> [result]) -> source -> [result]
collectEverywhere extract =
  everything (++) (mkQuery [] extract)

everything :: Data source => ([result] -> [result] -> [result]) -> (forall item. Data item => item -> [result]) -> source -> [result]
everything combine query item =
  foldl combine (query item) (gmapQ (everything combine query) item)

mkQuery :: Typeable target => [result] -> (target -> [result]) -> forall item. Data item => item -> [result]
mkQuery defaultValue extract item = case cast item of
  Just target -> extract target
  Nothing -> defaultValue

#if MIN_VERSION_ghc(9,10,0)
realSpan :: Annotation.HasLoc location => SrcLoc.GenLocated location value -> Maybe SrcLoc.RealSrcSpan
realSpan located = case Annotation.locA (GHC.getLoc located) of
  SrcLoc.RealSrcSpan spanValue _ -> Just spanValue
  _ -> Nothing

spanFile :: Annotation.HasLoc location => SrcLoc.GenLocated location value -> FilePath
#else
class RealSpanLocation location where
  locationRealSpan :: location -> Maybe SrcLoc.RealSrcSpan

instance RealSpanLocation SrcLoc.SrcSpan where
  locationRealSpan location = case location of
    SrcLoc.RealSrcSpan spanValue _ -> Just spanValue
    _ -> Nothing

instance RealSpanLocation (Annotation.SrcSpanAnn' ann) where
  locationRealSpan = locationRealSpan . Annotation.locA

realSpan :: RealSpanLocation location => SrcLoc.GenLocated location value -> Maybe SrcLoc.RealSrcSpan
realSpan (SrcLoc.L location _) = locationRealSpan location

spanFile :: RealSpanLocation location => SrcLoc.GenLocated location value -> FilePath
#endif
spanFile located = maybe "" unpackPath (realSpan located)

unpackPath :: SrcLoc.RealSrcSpan -> FilePath
unpackPath = FastString.unpackFS . SrcLoc.srcSpanFile

trimTrailingNewline :: String -> String
trimTrailingNewline = reverse . dropWhile (== '\n') . reverse

printReport :: CheckReport -> IO ()
printReport report = do
  mapM_ printFileError (checkErrors report)
  mapM_ printViolation (checkViolations report)

printFileError :: FileError -> IO ()
printFileError fileError =
  putStrLn (fileErrorPath fileError ++ ": parse error: " ++ fileErrorMessage fileError)

printViolation :: Violation -> IO ()
printViolation violation = do
  let identifier = violationIdentifier violation
      start = SrcLoc.realSrcSpanStart (identifierSpan identifier)
      lineNumber = show (SrcLoc.srcLocLine start)
      columnNumber = show (SrcLoc.srcLocCol start)
  putStrLn $
    identifierFile identifier
      ++ ":"
      ++ lineNumber
      ++ ":"
      ++ columnNumber
      ++ ": "
      ++ roleDescription (identifierRole identifier)
      ++ " `"
      ++ identifierName identifier
      ++ "` should be "
      ++ expectedStyleLabel (identifierRole identifier)
      ++ "; try `"
      ++ violationSuggestion violation
      ++ "`"

expectedStyleLabel :: IdentifierRole -> String
expectedStyleLabel role = case role of
  ModuleSegment -> "UpperCamelCase"
  TypeLike -> "UpperCamelCase"
  ConstructorLike -> "UpperCamelCase"
  ValueLike -> "lowerCamelCase"
  FieldLike -> "lowerCamelCase"
  TypeVariableLike -> "lowerCamelCase"
