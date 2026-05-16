{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Post-typecheck source adapter.
--
-- This module operates on the typechecked AST (GhcTc) rather than the parsed
-- AST. The motivation is that the source-to-source transformation we want to
-- perform — wrapping every expression e with 'caf e' — can fail to type-check
-- in the parsed-AST plugin when the original program relies on subtle features
-- like impredicative type instantiation.
--
-- By operating after typechecking, we sidestep those problems: the typechecker
-- has already accepted the program and elaborated all type/dictionary
-- applications. We then add our wrappers as elaborated AST, including any
-- needed type applications via 'HsWrap'.
--
-- Pass A (current): walk the typechecked binds and collect coverable source
-- locations. Do NOT modify expressions yet. The point is to validate the
-- traversal against the e2e syntax test.
module Dekking.TypeCheckedAdapter
  ( adaptTcGblEnv,
    AdaptEnv (..),
    AdaptOutput (..),
    unitToString,
  )
where

import Control.Monad
import Control.Monad.Reader
import Control.Monad.Writer.Strict
import qualified Data.Set as S
import qualified Data.Text as T
import Dekking.Coverable
import GHC hiding (moduleName)
import GHC.Data.Bag
import GHC.Plugins as GHC
import GHC.Tc.Types (TcGblEnv (..))

data AdaptEnv = AdaptEnv
  { adaptEnvModule :: !GHC.Module,
    adaptEnvTopLevelBinding :: !(Maybe String)
  }

newtype AdaptOutput = AdaptOutput
  { adaptOutputCoverables :: S.Set (Coverable Expression)
  }

instance Semigroup AdaptOutput where
  a <> b = AdaptOutput (adaptOutputCoverables a `S.union` adaptOutputCoverables b)

instance Monoid AdaptOutput where
  mempty = AdaptOutput S.empty

type AdaptM = WriterT AdaptOutput (ReaderT AdaptEnv IO)

addExpression :: Coverable Expression -> AdaptM ()
addExpression e = tell (AdaptOutput (S.singleton e))

-- | Run a traversal of the typechecked global env. Returns the unchanged env
-- (Pass A: no modification yet) along with the collected coverables.
adaptTcGblEnv ::
  GHC.Module ->
  [CoverAnnotation] ->
  TcGblEnv ->
  IO (TcGblEnv, AdaptOutput)
adaptTcGblEnv moduule annotations tcg = do
  if DontCoverModule `elem` annotations
    then pure (tcg, mempty)
    else do
      putStrLn $ "Adapting module (typechecked): " ++ moduleNameString (moduleName moduule)
      ((), output) <-
        runReaderT
          ( runWriterT
              (traverseLBinds annotations (tcg_binds tcg))
          )
          AdaptEnv
            { adaptEnvModule = moduule,
              adaptEnvTopLevelBinding = Nothing
            }
      pure (tcg, output)

-- | Annotations that disable coverage; matches the GhcPs-side definition.
-- [ref:DisablingCoverage]
data CoverAnnotation
  = DontCoverModule
  | DontCoverFunction String
  deriving (Show, Eq)

-- TODO Pass B: gather 'NOCOVER' annotations from 'tcg_anns' (or from the
-- 'tcg_rn_decls' field, which preserves the original 'AnnD' declarations
-- if the plugin asks for them).

traverseLBinds :: [CoverAnnotation] -> LHsBinds GhcTc -> AdaptM ()
traverseLBinds annotations = mapBagM_ (traverseLBind annotations)

traverseLBind :: [CoverAnnotation] -> LHsBindLR GhcTc GhcTc -> AdaptM ()
traverseLBind annotations = traverse_ (traverseBind annotations) . unLocA
  where
    unLocA :: GenLocated l e -> e
    unLocA (L _ e) = e
    traverse_ f x = void (f x)

traverseBind :: [CoverAnnotation] -> HsBindLR GhcTc GhcTc -> AdaptM ()
traverseBind annotations = \case
  FunBind _ name matchGroup ->
    let bindName = occNameString (occName (unLoc name))
     in if DontCoverFunction bindName `elem` annotations
          then pure ()
          else
            local (\env -> env {adaptEnvTopLevelBinding = Just bindName}) $
              traverseMatchGroup matchGroup
  PatBind _ _ _ grhss -> traverseGRHSs grhss
  VarBind {} -> pure ()
  PatSynBind {} -> pure ()
  -- AbsBinds appears in GhcTc via the XHsBindsLR extension; it wraps a
  -- bag of binds with abstracted tyvars/dictionaries, see Note [AbsBinds].
  XHsBindsLR (AbsBinds {abs_binds = bs}) -> traverseLBinds annotations bs

traverseMatchGroup :: MatchGroup GhcTc (LHsExpr GhcTc) -> AdaptM ()
traverseMatchGroup = \case
  MG _ alts -> mapM_ (traverseLMatch . unLocA) (unLocA alts)
  where
    unLocA :: GenLocated l e -> e
    unLocA (L _ e) = e

traverseLMatch :: Match GhcTc (LHsExpr GhcTc) -> AdaptM ()
traverseLMatch = \case
  Match _ _ _ body -> traverseGRHSs body

traverseGRHSs :: GRHSs GhcTc (LHsExpr GhcTc) -> AdaptM ()
traverseGRHSs = \case
  GRHSs _ rhs localBinds -> do
    mapM_ (traverseGRHS . unLocA) rhs
    traverseHsLocalBinds localBinds
  where
    unLocA :: GenLocated l e -> e
    unLocA (L _ e) = e

traverseGRHS :: GRHS GhcTc (LHsExpr GhcTc) -> AdaptM ()
traverseGRHS = \case
  GRHS _ _ body -> traverseLExpr body

traverseHsLocalBinds :: HsLocalBinds GhcTc -> AdaptM ()
traverseHsLocalBinds = \case
  HsValBinds _ valBinds -> traverseValBinds valBinds
  _ -> pure ()

traverseValBinds :: HsValBindsLR GhcTc GhcTc -> AdaptM ()
traverseValBinds = \case
  ValBinds _ binds _ -> mapBagM_ (traverseLBind []) binds
  XValBindsLR (NValBinds binds _) ->
    forM_ binds $ \(_, bs) -> mapBagM_ (traverseLBind []) bs

traverseLExpr :: LHsExpr GhcTc -> AdaptM ()
traverseLExpr le = do
  let sp = getLocA le
  case spanLocation sp of
    Nothing -> pure ()
    Just loc -> traverseExpr loc (unLocA le)
  where
    unLocA :: GenLocated l e -> e
    unLocA (L _ e) = e

-- | The main traversal. For each "leaf-like" expression form we record a
-- coverable location. For compound forms we recurse into sub-expressions. We
-- never wrap anything in this pass (Pass A).
traverseExpr :: Location -> HsExpr GhcTc -> AdaptM ()
traverseExpr loc e = do
  topLevel <- asks adaptEnvTopLevelBinding
  let recordCoverable mName =
        addExpression
          Coverable
            { coverableValue =
                Expression
                  { expressionIdentifier = mName,
                    expressionTopLevelBinding = topLevel
                  },
              coverableLocation = loc
            }
  liftIO $ putStrLn $ "DEKKING-DEBUG: " ++ showCon e ++ " @ " ++ show (locationLine loc) ++ ":" ++ show (locationColumnStart loc) ++ "-" ++ show (locationColumnEnd loc)
  case e of
    HsVar _ (L _ idd) -> recordCoverable (Just (occNameString (occName idd)))
    HsUnboundVar {} -> pure ()
    HsRecSel {} -> pure ()
    HsOverLit {} -> recordCoverable Nothing
    HsLit {} -> recordCoverable Nothing
    HsLam _ _ mg -> traverseMatchGroup mg
    HsApp _ left right -> traverseLExpr left >> traverseLExpr right
    HsAppType _ body _ -> traverseLExpr body
    NegApp _ body _ -> traverseLExpr body
    HsPar _ body -> traverseLExpr body
    ExplicitTuple _ args _ -> mapM_ traverseTupArg args
    ExplicitSum _ _ _ body -> traverseLExpr body
    HsCase _ scrut mg -> traverseLExpr scrut >> traverseMatchGroup mg
    HsIf _ condE thenE elseE -> traverseLExpr condE >> traverseLExpr thenE >> traverseLExpr elseE
    HsMultiIf _ alts -> mapM_ (traverseGRHS . unLocA) alts
    HsLet _ lbs body -> traverseHsLocalBinds lbs >> traverseLExpr body
    HsDo _ _ stmts -> mapM_ (traverseExprLStmt . unLocA) (unLocA stmts)
    ExplicitList _ bodies -> mapM_ traverseLExpr bodies
    RecordCon _ _ binds -> traverseRecordBinds binds
    ArithSeq _ _ info -> traverseArithSeqInfo info
    HsTypedBracket {} -> pure ()
    HsUntypedBracket {} -> pure ()
    HsTypedSplice {} -> pure ()
    HsProc {} -> pure ()
    HsStatic _ body -> traverseLExpr body
    HsPragE _ _ body -> traverseLExpr body
    -- Forms whose 'GhcTc' extension is 'DataConCantHappen': the renamer or
    -- typechecker has rewritten these into other expressions, so they cannot
    -- appear here. Match them so the patterns are exhaustive.
    HsOverLabel x _ _ -> dataConCantHappen x
    HsIPVar x _ -> dataConCantHappen x
    OpApp x _ _ _ -> dataConCantHappen x
    SectionL x _ _ -> dataConCantHappen x
    SectionR x _ _ -> dataConCantHappen x
    RecordUpd x _ _ -> dataConCantHappen x
    HsGetField {gf_ext = x} -> dataConCantHappen x
    HsProjection {proj_ext = x} -> dataConCantHappen x
    HsUntypedSplice x _ -> dataConCantHappen x
    HsEmbTy x _ -> dataConCantHappen x
    ExprWithTySig _ body _ -> traverseLExpr body
    -- GhcTc-specific extension forms
    XExpr xtc -> traverseXExprGhcTc loc xtc
  where
    unLocA :: GenLocated l e -> e
    unLocA (L _ e') = e'

traverseXExprGhcTc :: Location -> XXExprGhcTc -> AdaptM ()
traverseXExprGhcTc _loc = \case
  WrapExpr (HsWrap _ inner) -> traverseExpr _loc inner
  ExpandedThingTc _ expanded -> traverseExpr _loc expanded
  ConLikeTc {} -> pure ()
  HsTick _ body -> traverseLExpr body
  HsBinTick _ _ body -> traverseLExpr body

traverseTupArg :: HsTupArg GhcTc -> AdaptM ()
traverseTupArg = \case
  Present _ body -> traverseLExpr body
  Missing _ -> pure ()

traverseRecordBinds :: HsRecordBinds GhcTc -> AdaptM ()
traverseRecordBinds = \case
  HsRecFields fields _ -> mapM_ (traverseHsRecField' . unLocA) fields
  where
    unLocA :: GenLocated l e -> e
    unLocA (L _ e) = e

traverseHsRecField' :: HsRecField id (LHsExpr GhcTc) -> AdaptM ()
traverseHsRecField' = \case
  HsFieldBind _ _ e _ -> traverseLExpr e

traverseArithSeqInfo :: ArithSeqInfo GhcTc -> AdaptM ()
traverseArithSeqInfo = \case
  From a -> traverseLExpr a
  FromThen a b -> traverseLExpr a >> traverseLExpr b
  FromTo a b -> traverseLExpr a >> traverseLExpr b
  FromThenTo a b c -> traverseLExpr a >> traverseLExpr b >> traverseLExpr c

traverseExprLStmt :: StmtLR GhcTc GhcTc (LHsExpr GhcTc) -> AdaptM ()
traverseExprLStmt = \case
  LastStmt _ e _ _ -> traverseLExpr e
  BindStmt _ _ e -> traverseLExpr e
  BodyStmt _ e _ _ -> traverseLExpr e
  LetStmt _ lbs -> traverseHsLocalBinds lbs
  ParStmt {} -> pure ()
  TransStmt {} -> pure ()
  RecStmt {} -> pure ()
  ApplicativeStmt {} -> pure ()

showCon :: HsExpr GhcTc -> String
showCon = \case
  HsVar {} -> "HsVar"
  HsUnboundVar {} -> "HsUnboundVar"
  HsRecSel {} -> "HsRecSel"
  HsOverLit {} -> "HsOverLit"
  HsLit {} -> "HsLit"
  HsLam {} -> "HsLam"
  HsApp {} -> "HsApp"
  HsAppType {} -> "HsAppType"
  NegApp {} -> "NegApp"
  HsPar {} -> "HsPar"
  ExplicitTuple {} -> "ExplicitTuple"
  ExplicitSum {} -> "ExplicitSum"
  HsCase {} -> "HsCase"
  HsIf {} -> "HsIf"
  HsMultiIf {} -> "HsMultiIf"
  HsLet {} -> "HsLet"
  HsDo {} -> "HsDo"
  ExplicitList {} -> "ExplicitList"
  RecordCon {} -> "RecordCon"
  ArithSeq {} -> "ArithSeq"
  HsTypedBracket {} -> "HsTypedBracket"
  HsUntypedBracket {} -> "HsUntypedBracket"
  HsTypedSplice {} -> "HsTypedSplice"
  HsProc {} -> "HsProc"
  HsStatic {} -> "HsStatic"
  HsPragE {} -> "HsPragE"
  ExprWithTySig {} -> "ExprWithTySig"
  XExpr xtc -> case xtc of
    WrapExpr {} -> "XExpr/WrapExpr"
    ExpandedThingTc {} -> "XExpr/ExpandedThingTc"
    ConLikeTc {} -> "XExpr/ConLikeTc"
    HsTick {} -> "XExpr/HsTick"
    HsBinTick {} -> "XExpr/HsBinTick"
  _ -> "Other"

spanLocation :: SrcSpan -> Maybe Location
spanLocation sp = case sp of
  RealSrcSpan s _ ->
    Just
      Location
        { locationLine = fromIntegral (srcSpanStartLine s),
          locationColumnStart = fromIntegral (srcSpanStartCol s),
          locationColumnEnd = fromIntegral (srcSpanEndCol s)
        }
  UnhelpfulSpan _ -> Nothing

-- We drop the hash because it differs in a cabal build versus a nix build.
unitToString :: GHC.Unit -> String
unitToString u =
  case reverse . T.splitOn "-" . T.pack $ unitString u of
    [] -> "-"
    [x] -> T.unpack x
    (_ : rest) -> T.unpack $ T.intercalate "-" $ reverse rest
