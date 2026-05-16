{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | Post-typecheck source adapter.
--
-- This module operates on the typechecked AST ('GhcTc') rather than the parsed
-- AST. The motivation is that the source-to-source transformation we want to
-- perform — wrapping every expression @e@ with @caf e@ — can fail to type-check
-- in the parsed-AST plugin when the original program relies on subtle features
-- like impredicative type instantiation.
--
-- By operating after type-checking, we sidestep those problems: the typechecker
-- has already accepted the program and elaborated all type/dictionary
-- applications. We then add our wrappers as elaborated AST, including the type
-- application via 'HsWrap'.
--
-- See 'ThePlanTM' for the value-level adapter we wrap with.
module Dekking.TypeCheckedAdapter
  ( adaptTcGblEnv,
    AdaptOutput (..),
    unitToString,
  )
where

import Control.Monad
import qualified Data.Set as S
import qualified Data.Text as T
import Dekking.Coverable
import GHC hiding (moduleName, typeKind)
import GHC.Core.Type (typeKind)
import GHC.Data.Bag
import GHC.Hs.Syn.Type (hsExprType)
import GHC.Iface.Env (lookupOrig)
import GHC.Iface.Load (loadSrcInterface)
import GHC.Plugins as GHC hiding (typeKind, (<>))
import GHC.Tc.Types (TcGblEnv (..), TcM)
import GHC.Tc.Types.Evidence (HsWrapper (..))
import GHC.Tc.Utils.Env (setGlobalTypeEnv, tcLookupId)
import GHC.Types.SourceText (SourceText (..))
import GHC.Types.TypeEnv (extendTypeEnvList)

-- | Output of the adapter pass, in addition to the rewritten 'TcGblEnv'.
newtype AdaptOutput = AdaptOutput
  { adaptOutputCoverables :: S.Set (Coverable Expression)
  }
  deriving (Show, Eq)

instance Semigroup AdaptOutput where
  a <> b = AdaptOutput (adaptOutputCoverables a `S.union` adaptOutputCoverables b)

instance Monoid AdaptOutput where
  mempty = AdaptOutput S.empty

-- | Annotations that disable coverage; matches the GhcPs-side definition.
-- See [ref:DisablingCoverage].
data CoverAnnotation
  = DontCoverModule
  | DontCoverFunction String
  deriving (Show, Eq)

-- | Environment threaded through the traversal.
data AdaptEnv = AdaptEnv
  { adaptEnvModule :: !GHC.Module,
    adaptEnvTopLevelBinding :: !(Maybe String),
    -- | The 'Id' of @Dekking.ValueLevelAdapter.adaptValue@, fully resolved.
    adaptEnvAdaptValueId :: !Id
  }

-- | Mutable accumulator: collected coverables, the list of new top-level
-- CAFs to splice into 'tcg_binds', and a per-module counter to disambiguate
-- multiple wrap sites that share a source location (e.g. expressions inside
-- a Template Haskell splice all carry the splice's location).
data AdaptAccum = AdaptAccum
  { adaptAccumOutput :: !AdaptOutput,
    adaptAccumNewIds :: ![Id],
    adaptAccumNewBinds :: ![LHsBindLR GhcTc GhcTc],
    adaptAccumCounter :: !Int
  }

-- | Run the post-typecheck adaptation: collect coverables, rewrite every
-- leaf expression to be wrapped by a per-location CAF, and synthesise the
-- CAFs themselves as new top-level bindings.
adaptTcGblEnv ::
  GHC.Module ->
  [CoverAnnotation] ->
  TcGblEnv ->
  TcM (TcGblEnv, AdaptOutput)
adaptTcGblEnv moduule annotations tcg
  | DontCoverModule `elem` annotations = pure (tcg, mempty)
  | otherwise = do
      liftIO $ putStrLn $ "Adapting module (typechecked): " ++ moduleNameString (moduleName moduule)
      adaptValueId <- lookupAdaptValue
      let env =
            AdaptEnv
              { adaptEnvModule = moduule,
                adaptEnvTopLevelBinding = Nothing,
                adaptEnvAdaptValueId = adaptValueId
              }
      (newBinds, accum) <- runStateT' initialAccum $ adaptLBinds env annotations (tcg_binds tcg)
      let extraBinds = listToBag (adaptAccumNewBinds accum)
          extraIds = adaptAccumNewIds accum
          tcg' = tcg {tcg_binds = newBinds `unionBags` extraBinds}
          newTypeEnv =
            extendTypeEnvList (tcg_type_env tcg') (map AnId extraIds)
      tcg'' <- setGlobalTypeEnv tcg' newTypeEnv
      pure (tcg'', adaptAccumOutput accum)
  where
    initialAccum =
      AdaptAccum
        { adaptAccumOutput = mempty,
          adaptAccumNewIds = [],
          adaptAccumNewBinds = [],
          adaptAccumCounter = 0
        }
    runStateT' :: AdaptAccum -> StateAdapt a -> TcM (a, AdaptAccum)
    runStateT' s m = runStateAdapt m s

-- A small handwritten StateT over TcM to avoid pulling in transformers'
-- StateT/WriterT into a module that already depends on a lot of GHC innards.
newtype StateAdapt a = StateAdapt {runStateAdapt :: AdaptAccum -> TcM (a, AdaptAccum)}

instance Functor StateAdapt where
  fmap f (StateAdapt g) = StateAdapt $ \s -> do
    (a, s') <- g s
    pure (f a, s')

instance Applicative StateAdapt where
  pure x = StateAdapt $ \s -> pure (x, s)
  StateAdapt f <*> StateAdapt g = StateAdapt $ \s -> do
    (h, s1) <- f s
    (a, s2) <- g s1
    pure (h a, s2)

instance Monad StateAdapt where
  return = pure
  StateAdapt g >>= k = StateAdapt $ \s -> do
    (a, s') <- g s
    runStateAdapt (k a) s'

liftTc :: TcM a -> StateAdapt a
liftTc m = StateAdapt $ \s -> do
  a <- m
  pure (a, s)

addCoverable :: Coverable Expression -> StateAdapt ()
addCoverable c = StateAdapt $ \s ->
  pure ((), s {adaptAccumOutput = adaptAccumOutput s <> AdaptOutput (S.singleton c)})

addCaf :: Id -> LHsBindLR GhcTc GhcTc -> StateAdapt ()
addCaf i b = StateAdapt $ \s ->
  pure
    ( (),
      s
        { adaptAccumNewIds = i : adaptAccumNewIds s,
          adaptAccumNewBinds = b : adaptAccumNewBinds s
        }
    )

-- | Bump and return the per-module wrap-site counter, used to disambiguate
-- the occ names of CAFs generated for distinct expressions that share a
-- single source location (e.g. inside a Template Haskell splice).
nextCounter :: StateAdapt Int
nextCounter = StateAdapt $ \s ->
  let n = adaptAccumCounter s
   in pure (n, s {adaptAccumCounter = n + 1})

-- | Look up 'Dekking.ValueLevelAdapter.adaptValue' as a fully-resolved 'Id',
-- using the finder to discover the actual installed unit-id (which carries a
-- hash, so we cannot guess it).
lookupAdaptValue :: TcM Id
lookupAdaptValue = do
  let modName = mkModuleName "Dekking.ValueLevelAdapter"
  iface <- loadSrcInterface (text "dekking plugin loading adaptValue") modName NotBoot NoPkgQual
  name <- lookupOrig (mi_module iface) (mkVarOcc "adaptValue")
  tcLookupId name

-- | Build the type @τ -> τ@ used for a per-location CAF that wraps an
-- expression of type @τ@.
--
-- We deliberately do NOT use the polymorphic type @forall a. a -> a@ here,
-- even though @adaptValue@ has that return type. Reason: a top-level CAF of
-- type @forall a. a -> a@ is parametrically @id@, and GHC's demand analyser
-- exploits this — concluding that the CAF's value is never demanded and
-- replacing its RHS with @absentError@. That kills the side-effecting
-- @adaptValue@ call. By specialising the CAF to @τ -> τ@ for the specific
-- type at the wrap site, we hide the parametricity from the analyser.
cafTypeFor :: Type -> Type
cafTypeFor ty = mkVisFunTyMany ty ty

-- | OPAQUE pragma to attach to the CAF Ids.
--
-- We use OPAQUE rather than NOINLINE because we need GHC to treat each CAF
-- as a completely uninterpreted top-level binding: the inliner must not
-- inline it (NOINLINE would suffice) AND the strictness/demand analyser must
-- not "see through" its definition to discover that the result is 'id'. If
-- it did, the wrappers around our wrapped expressions could be eliminated
-- via worker/wrapper, taking the coverage side-effect with them.
--
-- See Note [OPAQUE pragma] in GHC.Types.Basic for the underlying mechanism.
cafOpaquePragma :: InlinePragma
cafOpaquePragma =
  defaultInlinePragma
    { inl_inline = Opaque (SourceText (fsLit "OPAQUE"))
    }

-- | Construct a fresh top-level 'Id' for the CAF at a given location, with
-- type @τ -> τ@ where @τ@ is the type of the expression we are wrapping.
--
-- The 'Int' is a per-module wrap-site counter that disambiguates the occ
-- name when the same source location hosts multiple wrap sites (e.g.
-- expressions inside a Template Haskell splice all share the splice's
-- 'SrcSpan').
mkCafId :: GHC.Module -> Location -> Int -> Type -> TcM Id
mkCafId moduule loc n ty = do
  let occ = mkVarOcc (cafOccString moduule loc n)
      info = vanillaIdInfo `setInlinePragInfo` cafOpaquePragma
  uniq <- getUniqueM
  -- Use an /internal/ name (mkInternalName) rather than an external one
  -- (newGlobalBinder): per Note [Exported LocalIds] in GHC.Types.Id, an
  -- 'mkExportedLocalVar' is for compiler-internal Ids that the user never
  -- sees. The 'Exported' flag prevents dead-code elimination and keeps the
  -- demand analyser treating the binding as a root; the /internal/ name
  -- keeps the iface generator from trying to expose the CAF across modules.
  let name = mkInternalName uniq occ noSrcSpan
  pure $ mkExportedLocalVar VanillaId name (cafTypeFor ty) info

-- | Source-location- and counter-derived occ name for a CAF. We include the
-- module name to avoid collisions when one adapted module imports another,
-- and the counter to disambiguate multiple wrap sites sharing a 'SrcSpan'.
cafOccString :: GHC.Module -> Location -> Int -> String
cafOccString moduule Location {..} n =
  "_dekking_"
    ++ map sanitize (moduleNameString (moduleName moduule))
    ++ "_"
    ++ show locationLine
    ++ "_"
    ++ show locationColumnStart
    ++ "_"
    ++ show locationColumnEnd
    ++ "_"
    ++ show n
  where
    sanitize '.' = '_'
    sanitize c = c

-- | Construct the CAF binding for a given location:
--
-- > _dekking_…_… :: τ -> τ
-- > _dekking_…_… = adaptValue "<location-string>" \@τ
--
-- @adaptValue@ has type @String -> forall a. a -> a@, so we apply the
-- location string first and then specialise the result to @τ -> τ@ via
-- @HsWrap (WpTyApp τ)@. This pins the CAF to a specific type so the demand
-- analyser cannot conclude (via parametricity) that the CAF's value is
-- irrelevant.
mkCafBind :: Id -> Id -> Type -> String -> LHsBindLR GhcTc GhcTc
mkCafBind adaptValueId cafId ty locStr =
  let adaptValueApplied =
        HsApp
          NoExtField
          (noLocA (HsVar NoExtField (noLocA adaptValueId)))
          (noLocA (HsLit NoExtField (HsString NoSourceText (mkFastString locStr))))
      rhs = noLocA (mkHsWrap (WpTyApp ty) adaptValueApplied)
   in mkVarBind cafId rhs

mkLocString :: GHC.Module -> Location -> String
mkLocString moduule loc =
  unwords
    [ unitToString (moduleUnit moduule),
      moduleNameString (moduleName moduule),
      locationString loc
    ]

-- | Wrap a typechecked expression @e :: τ@ as @caf e@.
--
-- The CAF is already specialised to type @τ -> τ@ (see 'cafTypeFor'), so no
-- type application is needed at the call site.
applyCaf :: Id -> LHsExpr GhcTc -> LHsExpr GhcTc
applyCaf cafId le =
  noLocA $
    HsApp
      NoExtField
      (noLocA (HsVar NoExtField (noLocA cafId)))
      le

adaptLBinds :: AdaptEnv -> [CoverAnnotation] -> LHsBinds GhcTc -> StateAdapt (LHsBinds GhcTc)
adaptLBinds env annotations = mapBagM (adaptLBind env annotations)

adaptLBind :: AdaptEnv -> [CoverAnnotation] -> LHsBindLR GhcTc GhcTc -> StateAdapt (LHsBindLR GhcTc GhcTc)
adaptLBind env annotations (L l b) = L l <$> adaptBind env annotations b

adaptBind :: AdaptEnv -> [CoverAnnotation] -> HsBindLR GhcTc GhcTc -> StateAdapt (HsBindLR GhcTc GhcTc)
adaptBind env annotations = \case
  FunBind x name matchGroup ->
    let bindName = occNameString (occName (unLoc name))
     in if DontCoverFunction bindName `elem` annotations
          then pure (FunBind x name matchGroup)
          else
            FunBind x name
              <$> adaptMatchGroup (env {adaptEnvTopLevelBinding = Just bindName}) matchGroup
  PatBind x pat mult grhss -> PatBind x pat mult <$> adaptGRHSs env grhss
  b@VarBind {} -> pure b
  b@PatSynBind {} -> pure b
  -- 'AbsBinds' appears post-typecheck via XHsBindsLR.
  XHsBindsLR ab@AbsBinds {abs_binds = bs} -> do
    bs' <- adaptLBinds env annotations bs
    pure $ XHsBindsLR (ab {abs_binds = bs'})

adaptMatchGroup ::
  AdaptEnv ->
  MatchGroup GhcTc (LHsExpr GhcTc) ->
  StateAdapt (MatchGroup GhcTc (LHsExpr GhcTc))
adaptMatchGroup env = \case
  MG x (L l alts) -> do
    alts' <- mapM (adaptLMatch env) alts
    pure (MG x (L l alts'))

adaptLMatch ::
  AdaptEnv ->
  LMatch GhcTc (LHsExpr GhcTc) ->
  StateAdapt (LMatch GhcTc (LHsExpr GhcTc))
adaptLMatch env (L l m) = L l <$> adaptMatch env m

adaptMatch ::
  AdaptEnv ->
  Match GhcTc (LHsExpr GhcTc) ->
  StateAdapt (Match GhcTc (LHsExpr GhcTc))
adaptMatch env (Match x ctx pats body) = Match x ctx pats <$> adaptGRHSs env body

adaptGRHSs ::
  AdaptEnv ->
  GRHSs GhcTc (LHsExpr GhcTc) ->
  StateAdapt (GRHSs GhcTc (LHsExpr GhcTc))
adaptGRHSs env (GRHSs x rhs localBinds) = do
  rhs' <- mapM (adaptLGRHS env) rhs
  localBinds' <- adaptHsLocalBinds env localBinds
  pure (GRHSs x rhs' localBinds')

adaptLGRHS ::
  AdaptEnv ->
  LGRHS GhcTc (LHsExpr GhcTc) ->
  StateAdapt (LGRHS GhcTc (LHsExpr GhcTc))
adaptLGRHS env (L l (GRHS x guards body)) = L l . GRHS x guards <$> adaptLExpr env body

adaptHsLocalBinds :: AdaptEnv -> HsLocalBinds GhcTc -> StateAdapt (HsLocalBinds GhcTc)
adaptHsLocalBinds env = \case
  HsValBinds x vb -> HsValBinds x <$> adaptValBinds env vb
  lbs -> pure lbs

adaptValBinds :: AdaptEnv -> HsValBindsLR GhcTc GhcTc -> StateAdapt (HsValBindsLR GhcTc GhcTc)
adaptValBinds env = \case
  ValBinds x binds sigs -> do
    binds' <- mapBagM (adaptLBind env []) binds
    pure (ValBinds x binds' sigs)
  XValBindsLR (NValBinds groups sigs) -> do
    groups' <- forM groups $ \(rf, bs) -> do
      bs' <- mapBagM (adaptLBind env []) bs
      pure (rf, bs')
    pure (XValBindsLR (NValBinds groups' sigs))

-- | Wrap a leaf-like expression with our per-location CAF and record a
-- coverable.
--
-- Only wraps when:
--
-- * we have a real source location ('mLoc' is 'Just'), and
--
-- * the expression's type has kind 'Type' (lifted) and a fixed runtime
--   representation throughout.
--
-- The runtime-rep check recurses into nested 'forall' and function-result
-- positions, catching polymorphic types like @forall (r :: RuntimeRep) (a ::
-- TYPE r). Int -> a@ whose outer kind is 'Type' but whose contents are
-- rep-polymorphic. Without this guard, later GHC pipeline stages (e.g.
-- 'typePrimRep' during code generation) panic on the synthesised CAF's type
-- @τ -> τ@. 'adaptValue :: String -> forall (a :: Type). a -> a' is also
-- quantified only over lifted types.
wrapAsLeaf ::
  AdaptEnv ->
  Maybe Location ->
  LHsExpr GhcTc ->
  Maybe String ->
  StateAdapt (LHsExpr GhcTc)
wrapAsLeaf env mLoc le mIdent = case mLoc of
  Nothing -> pure le
  Just loc -> do
    let ty = hsExprType (unLoc le)
    if isLiftedTypeKind (typeKind ty) && typeHasFixedRuntimeRep ty
      then do
        addCoverable
          Coverable
            { coverableValue =
                Expression
                  { expressionIdentifier = mIdent,
                    expressionTopLevelBinding = adaptEnvTopLevelBinding env
                  },
              coverableLocation = loc
            }
        n <- nextCounter
        cafId <- liftTc $ mkCafId (adaptEnvModule env) loc n ty
        let locStr = mkLocString (adaptEnvModule env) loc
            bind = mkCafBind (adaptEnvAdaptValueId env) cafId ty locStr
        addCaf cafId bind
        pure (applyCaf cafId le)
      else pure le

-- | Traverse and rewrite an expression.
--
-- For "leaf-like" forms ('HsVar', 'HsLit', etc.) we record a coverable and
-- wrap the expression in a per-location CAF (provided we have a real source
-- location). For compound forms we recurse into sub-expressions.
adaptLExpr :: AdaptEnv -> LHsExpr GhcTc -> StateAdapt (LHsExpr GhcTc)
adaptLExpr env le = adaptExpr env (spanLocation (getLocA le)) le

-- | Adapt the located expression, given the optional source location of its
-- outer @LocatedA@ wrapper.
adaptExpr :: AdaptEnv -> Maybe Location -> LHsExpr GhcTc -> StateAdapt (LHsExpr GhcTc)
adaptExpr env mLoc le@(L l e) =
  case e of
    HsVar _ (L _ idd) -> wrapAsLeaf env mLoc le (Just (occNameString (occName idd)))
    HsUnboundVar {} -> pure le
    HsRecSel {} -> pure le
    HsOverLit {} -> wrapAsLeaf env mLoc le Nothing
    HsLit {} -> wrapAsLeaf env mLoc le Nothing
    HsLam x v mg -> rebuild $ HsLam x v <$> adaptMatchGroup env mg
    HsApp x left right -> rebuild $ HsApp x <$> adaptLExpr env left <*> adaptLExpr env right
    HsAppType x body wc -> rebuild $ (\b -> HsAppType x b wc) <$> adaptLExpr env body
    NegApp x body se -> rebuild $ (\b -> NegApp x b se) <$> adaptLExpr env body
    HsPar x body -> rebuild $ HsPar x <$> adaptLExpr env body
    ExplicitTuple x args boxity ->
      rebuild $ (\as -> ExplicitTuple x as boxity) <$> mapM (adaptTupArg env) args
    ExplicitSum x ct a body -> rebuild $ ExplicitSum x ct a <$> adaptLExpr env body
    HsCase x scrut mg ->
      rebuild $ HsCase x <$> adaptLExpr env scrut <*> adaptMatchGroup env mg
    HsIf x c t el ->
      rebuild $ HsIf x <$> adaptLExpr env c <*> adaptLExpr env t <*> adaptLExpr env el
    HsMultiIf x alts ->
      rebuild $ HsMultiIf x <$> mapM (adaptLGRHS env) alts
    HsLet x lbs body ->
      rebuild $ HsLet x <$> adaptHsLocalBinds env lbs <*> adaptLExpr env body
    HsDo x ctx (L sl stmts) -> rebuild $ do
      stmts' <- mapM (adaptExprLStmt env) stmts
      pure (HsDo x ctx (L sl stmts'))
    ExplicitList x bodies -> rebuild $ ExplicitList x <$> mapM (adaptLExpr env) bodies
    RecordCon x name binds -> rebuild $ RecordCon x name <$> adaptRecordBinds env binds
    ArithSeq x se info -> rebuild $ ArithSeq x se <$> adaptArithSeqInfo env info
    HsTypedBracket {} -> pure le
    HsUntypedBracket {} -> pure le
    HsTypedSplice {} -> pure le
    HsProc {} -> pure le
    HsStatic x body -> rebuild $ HsStatic x <$> adaptLExpr env body
    HsPragE x p body -> rebuild $ HsPragE x p <$> adaptLExpr env body
    ExprWithTySig x body sig -> rebuild $ (\b -> ExprWithTySig x b sig) <$> adaptLExpr env body
    -- Forms whose 'GhcTc' extension is 'DataConCantHappen'.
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
    XExpr xtc -> adaptXExprGhcTc env mLoc l xtc
  where
    -- Reconstruct a compound expression at the same location without wrapping.
    rebuild :: StateAdapt (HsExpr GhcTc) -> StateAdapt (LHsExpr GhcTc)
    rebuild me = L l <$> me

adaptXExprGhcTc ::
  AdaptEnv ->
  Maybe Location ->
  SrcSpanAnnA ->
  XXExprGhcTc ->
  StateAdapt (LHsExpr GhcTc)
adaptXExprGhcTc env mLoc l = \case
  -- A 'WrapExpr' attaches coercions, dictionary applications, or type
  -- applications to an inner expression. The inner expression's
  -- 'hsExprType' is the /pre-wrap/ type — e.g., 'forall a. a -> a' for the
  -- inner 'HsVar id' — but the elaborated, instantiated type is what we need
  -- to feed to our CAF.
  --
  -- Recursing into 'inner' would compute the CAF type from the inner's
  -- polymorphic type, mismatching the outer wrap. So we treat the whole
  -- 'WrapExpr' as a leaf-like wrap site itself.
  w@(WrapExpr {}) -> wrapAsLeaf env mLoc (L l (XExpr w)) Nothing
  ExpandedThingTc orig expanded -> do
    expanded' <- adaptExpr env mLoc (L l expanded)
    pure (L l (XExpr (ExpandedThingTc orig (unLoc expanded'))))
  c@ConLikeTc {} -> pure (L l (XExpr c))
  HsTick t body -> do
    body' <- adaptLExpr env body
    pure (L l (XExpr (HsTick t body')))
  HsBinTick a b body -> do
    body' <- adaptLExpr env body
    pure (L l (XExpr (HsBinTick a b body')))

adaptTupArg :: AdaptEnv -> HsTupArg GhcTc -> StateAdapt (HsTupArg GhcTc)
adaptTupArg env = \case
  Present x body -> Present x <$> adaptLExpr env body
  m@Missing {} -> pure m

adaptRecordBinds :: AdaptEnv -> HsRecordBinds GhcTc -> StateAdapt (HsRecordBinds GhcTc)
adaptRecordBinds env (HsRecFields fields md) = do
  fields' <- mapM (adaptLHsRecField env) fields
  pure (HsRecFields fields' md)

adaptLHsRecField ::
  AdaptEnv ->
  LHsRecField GhcTc (LHsExpr GhcTc) ->
  StateAdapt (LHsRecField GhcTc (LHsExpr GhcTc))
adaptLHsRecField env (L l (HsFieldBind ex i e b)) =
  L l . (\e' -> HsFieldBind ex i e' b) <$> adaptLExpr env e

adaptArithSeqInfo :: AdaptEnv -> ArithSeqInfo GhcTc -> StateAdapt (ArithSeqInfo GhcTc)
adaptArithSeqInfo env = \case
  From a -> From <$> adaptLExpr env a
  FromThen a b -> FromThen <$> adaptLExpr env a <*> adaptLExpr env b
  FromTo a b -> FromTo <$> adaptLExpr env a <*> adaptLExpr env b
  FromThenTo a b c -> FromThenTo <$> adaptLExpr env a <*> adaptLExpr env b <*> adaptLExpr env c

adaptExprLStmt :: AdaptEnv -> ExprLStmt GhcTc -> StateAdapt (ExprLStmt GhcTc)
adaptExprLStmt env (L l s) =
  L l <$> case s of
    LastStmt x e mb se -> (\e' -> LastStmt x e' mb se) <$> adaptLExpr env e
    BindStmt x p e -> BindStmt x p <$> adaptLExpr env e
    BodyStmt x e se1 se2 -> (\e' -> BodyStmt x e' se1 se2) <$> adaptLExpr env e
    LetStmt x lbs -> LetStmt x <$> adaptHsLocalBinds env lbs
    s'@ParStmt {} -> pure s'
    s'@TransStmt {} -> pure s'
    s'@RecStmt {} -> pure s'
    s'@ApplicativeStmt {} -> pure s'

spanLocation :: SrcSpan -> Maybe Location
spanLocation = \case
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
