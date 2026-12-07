{-# LANGUAGE OverloadedStrings #-}

-- | Error codes and stages defined by spec chapter 14.
module Language.Lask.ErrorCode
  ( ErrorCode (..),
    AdvisoryCode (..),
    Stage (..),
    codeText,
    advisoryText,
    stageText,
  )
where

import Data.Text (Text)

-- | @E-\<CATEGORY\>-\<DETAIL\>@ codes (spec 14.2, 14.4-14.6).
data ErrorCode
  = ESyntaxUnexpectedToken
  | ESyntaxCaseElse
  | ENameUndefined
  | ENameDuplicate
  | ETypeMismatch
  | ETypeArity
  | ETypeCall
  | ETypeCommandEnv
  | ETypeCommandNoEnv
  | ETypeCommandConflict
  | ETypeCommandEffect
  | ETypeCommandName
  | ETypeCommandDuplicate
  | ETypeCommandSyntax
  | ETypeCommandSchema
  | ETypeCommandOption
  | ETypeEnvConstruct
  | ETypeWithinSpec
  | ETypeWithinExceeded
  | ETypeWithinUnproven
  | ETypeAccess
  | ETypeFieldDuplicate
  | ETypeCaseDuplicate
  | ETypeKeyword
  | ETypeIllformed
  | ETypeSecretNonString
  | ETypeBound
  | ETypeInstance
  | ETypeRefinement
  | ETypeRefinementUnproven
  | EModuleCycle
  | EModuleUnresolved
  | EModuleDeepImport
  | EModuleLockStale
  | EModuleConfirmTarget
  | ERuntimeDivByZero
  | ERuntimeCommandNonzero
  | ERuntimeAccess
  | ERuntimeCast
  | ERuntimeRefinement
  | ERuntimeValue
  | ERuntimeRegex
  | ERuntimeTimeout
  | ERuntimeUntilExhausted
  | ERuntimeSessionClosed
  | ERuntimeInterrupted
  | ERuntimeWithinMissed
  | EIoStdinRead
  | EIoEnvResolve
  | EIoImageMissing
  | EIoImageDigest
  | EIoCommandMissing
  | EIoFs
  | EIoModuleHashMismatch
  | EIoModuleRevMoved
  | EIoDataDecode
  | EIoSecretProvider
  | EIoSecretRef
  | EIoSecretUnreachable
  | EIoSecretAuth
  | EIoSecretNotFound
  | ECliUsage
  | ECliNotConfirmed
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | @W-\<CATEGORY\>-\<DETAIL\>@ advisory codes (spec 14.2): a probable
-- mistake that is not an error.
data AdvisoryCode
  = WAsyncUnused
  | WAsyncUnawaited
  | WCommandOption
  | WCommandMisspelt
  | WSecretCommandLine
  | WRegexPattern
  | WDocParamUnknown
  | WCliParamShadowed
  | WExportInconsistent
  | WBoundRedundant
  | WRefinementRefuted
  | WWithinEmpty
  | WWithinRedundant
  | WObsExport
  deriving (Show, Eq, Ord, Enum, Bounded)

advisoryText :: AdvisoryCode -> Text
advisoryText c = case c of
  WAsyncUnused -> "W-ASYNC-UNUSED"
  WAsyncUnawaited -> "W-ASYNC-UNAWAITED"
  WObsExport -> "W-OBS-EXPORT"
  WCommandOption -> "W-COMMAND-OPTION"
  WCommandMisspelt -> "W-COMMAND-MISSPELT"
  WSecretCommandLine -> "W-SECRET-COMMAND-LINE"
  WRegexPattern -> "W-REGEX-PATTERN"
  WDocParamUnknown -> "W-DOC-PARAM-UNKNOWN"
  WCliParamShadowed -> "W-CLI-PARAM-SHADOWED"
  WExportInconsistent -> "W-EXPORT-INCONSISTENT"
  WBoundRedundant -> "W-BOUND-REDUNDANT"
  WRefinementRefuted -> "W-REFINEMENT-REFUTED"
  WWithinEmpty -> "W-WITHIN-EMPTY"
  WWithinRedundant -> "W-WITHIN-REDUNDANT"

-- | Error stage (spec 14.3).
data Stage
  = StageSyntax
  | StageStatic
  | StageRuntime
  | StageIo
  | StageCli
  deriving (Show, Eq, Ord, Enum, Bounded)

codeText :: ErrorCode -> Text
codeText c = case c of
  ESyntaxUnexpectedToken -> "E-SYNTAX-UNEXPECTED-TOKEN"
  ESyntaxCaseElse -> "E-SYNTAX-CASE-ELSE"
  ENameUndefined -> "E-NAME-UNDEFINED"
  ENameDuplicate -> "E-NAME-DUPLICATE"
  ETypeMismatch -> "E-TYPE-MISMATCH"
  ETypeArity -> "E-TYPE-ARITY"
  ETypeCall -> "E-TYPE-CALL"
  ETypeCommandEnv -> "E-TYPE-COMMAND-ENV"
  ETypeCommandNoEnv -> "E-TYPE-COMMAND-NOENV"
  ETypeCommandConflict -> "E-TYPE-COMMAND-CONFLICT"
  ETypeCommandEffect -> "E-TYPE-COMMAND-EFFECT"
  ETypeCommandName -> "E-TYPE-COMMAND-NAME"
  ETypeCommandDuplicate -> "E-TYPE-COMMAND-DUPLICATE"
  ETypeCommandSyntax -> "E-TYPE-COMMAND-SYNTAX"
  ETypeCommandSchema -> "E-TYPE-COMMAND-SCHEMA"
  ETypeCommandOption -> "E-TYPE-COMMAND-OPTION"
  ETypeEnvConstruct -> "E-TYPE-ENV-CONSTRUCT"
  ETypeWithinSpec -> "E-TYPE-WITHIN-SPEC"
  ETypeWithinExceeded -> "E-TYPE-WITHIN-EXCEEDED"
  ETypeWithinUnproven -> "E-TYPE-WITHIN-UNPROVEN"
  ETypeAccess -> "E-TYPE-ACCESS"
  ETypeFieldDuplicate -> "E-TYPE-FIELD-DUPLICATE"
  ETypeCaseDuplicate -> "E-TYPE-CASE-DUPLICATE"
  ETypeKeyword -> "E-TYPE-KEYWORD"
  ETypeIllformed -> "E-TYPE-ILLFORMED"
  ETypeSecretNonString -> "E-TYPE-SECRET-NON-STRING"
  ETypeBound -> "E-TYPE-BOUND"
  ETypeInstance -> "E-TYPE-INSTANCE"
  ETypeRefinement -> "E-TYPE-REFINEMENT"
  ETypeRefinementUnproven -> "E-TYPE-REFINEMENT-UNPROVEN"
  EModuleCycle -> "E-MODULE-CYCLE"
  EModuleUnresolved -> "E-MODULE-UNRESOLVED"
  EModuleDeepImport -> "E-MODULE-DEEP-IMPORT"
  EModuleLockStale -> "E-MODULE-LOCK-STALE"
  EModuleConfirmTarget -> "E-MODULE-CONFIRM-TARGET"
  ERuntimeDivByZero -> "E-RUNTIME-DIV-BY-ZERO"
  ERuntimeCommandNonzero -> "E-RUNTIME-COMMAND-NONZERO"
  ERuntimeAccess -> "E-RUNTIME-ACCESS"
  ERuntimeCast -> "E-RUNTIME-CAST"
  ERuntimeRefinement -> "E-RUNTIME-REFINEMENT"
  ERuntimeValue -> "E-RUNTIME-VALUE"
  ERuntimeRegex -> "E-RUNTIME-REGEX"
  ERuntimeTimeout -> "E-RUNTIME-TIMEOUT"
  ERuntimeUntilExhausted -> "E-RUNTIME-UNTIL-EXHAUSTED"
  ERuntimeSessionClosed -> "E-RUNTIME-SESSION-CLOSED"
  ERuntimeInterrupted -> "E-RUNTIME-INTERRUPTED"
  ERuntimeWithinMissed -> "E-RUNTIME-WITHIN-MISSED"
  EIoStdinRead -> "E-IO-STDIN-READ"
  EIoEnvResolve -> "E-IO-ENV-RESOLVE"
  EIoImageMissing -> "E-IO-IMAGE-MISSING"
  EIoImageDigest -> "E-IO-IMAGE-DIGEST"
  EIoCommandMissing -> "E-IO-COMMAND-MISSING"
  EIoFs -> "E-IO-FS"
  EIoModuleHashMismatch -> "E-IO-MODULE-HASH-MISMATCH"
  EIoModuleRevMoved -> "E-IO-MODULE-REV-MOVED"
  EIoDataDecode -> "E-IO-DATA-DECODE"
  EIoSecretProvider -> "E-IO-SECRET-PROVIDER"
  EIoSecretRef -> "E-IO-SECRET-REF"
  EIoSecretUnreachable -> "E-IO-SECRET-UNREACHABLE"
  EIoSecretAuth -> "E-IO-SECRET-AUTH"
  EIoSecretNotFound -> "E-IO-SECRET-NOT-FOUND"
  ECliUsage -> "E-CLI-USAGE"
  ECliNotConfirmed -> "E-CLI-NOT-CONFIRMED"

stageText :: Stage -> Text
stageText s = case s of
  StageSyntax -> "syntax"
  StageStatic -> "static"
  StageRuntime -> "runtime"
  StageIo -> "io"
  StageCli -> "cli"
