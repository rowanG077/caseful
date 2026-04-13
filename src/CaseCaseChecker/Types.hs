module CaseCaseChecker.Types (
  CheckReport (..),
  FileError (..),
  IdentifierRole (..),
  LocatedIdentifier (..),
  Violation (..),
) where

import GHC.Types.SrcLoc (RealSrcSpan)

data IdentifierRole
  = ModuleSegment
  | TypeLike
  | ConstructorLike
  | ValueLike
  | FieldLike
  | TypeVariableLike
  deriving (Eq, Ord, Show)

data LocatedIdentifier = LocatedIdentifier
  { identifierFile :: FilePath
  , identifierSpan :: RealSrcSpan
  , identifierRole :: IdentifierRole
  , identifierName :: String
  }
  deriving (Eq, Ord, Show)

data Violation = Violation
  { violationIdentifier :: LocatedIdentifier
  , violationSuggestion :: String
  }
  deriving (Eq, Ord, Show)

data FileError = FileError
  { fileErrorPath :: FilePath
  , fileErrorMessage :: String
  }
  deriving (Eq, Ord, Show)

data CheckReport = CheckReport
  { checkErrors :: [FileError]
  , checkViolations :: [Violation]
  }
  deriving (Eq, Show)
