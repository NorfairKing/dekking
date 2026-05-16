module Dekking.Plugin (plugin) where

import Control.Monad
import Control.Monad.IO.Class (liftIO)
import Data.List (isPrefixOf, stripPrefix)
import Data.Maybe (mapMaybe)
import Dekking.Coverable
import Dekking.TypeCheckedAdapter
import GHC
import qualified GHC.Data.EnumSet as EnumSet
import GHC.Driver.Env
import GHC.Driver.Plugins
import GHC.Tc.Types (TcGblEnv (..), TcM)
import Path
import Path.IO

plugin :: Plugin
plugin =
  defaultPlugin
    { driverPlugin = \_ -> pure . hscUpdateFlags fixDynFlags,
      typeCheckResultAction = adaptTypeCheckResult
    }

fixDynFlags :: DynFlags -> DynFlags
fixDynFlags =
  -- [tag:-XImpredicativeTypes]
  --
  -- Note: an older version of this plugin operated on the parsed AST and
  -- needed to turn 'ImpredicativeTypes' on so the source-to-source rewrite
  -- (e :: t  ⟶  id e :: t) would type-check for poly-typed expressions.
  -- See e2e-test/syntax/src/Lens.hs and the README for the explanation.
  --
  -- The typeCheckResultAction-based plugin no longer needs this: the rewrite
  -- is applied after type-checking, so we hand GHC fully-elaborated AST with
  -- explicit type applications, and impredicativity isn't checked again.
  -- We keep the tag here so existing references still resolve.
  let -- Turn off safe haskell, because we don't care about it for a coverage report.
      turnOffSafeHaskell fs = fs {safeHaskell = Sf_Ignore}
      -- Turn off inferring safe haskell, because we don't care about it for a coverage report.
      turnOffSafeInfer fs = fs {safeInfer = False}
      -- Turn off all warnings, because the resulting source may cause warnings.
      -- This doesn't seem to work anymore as of ghc 9.4 so we do this is nix/addCoverables.nix instead.
      -- See [tag:TurningOffWarnings]
      turnOffWarnings fs =
        fs
          { warningFlags = EnumSet.empty,
            fatalWarningFlags = EnumSet.empty,
            generalFlags = EnumSet.delete Opt_WarnIsError $ generalFlags fs
          }
   in turnOffWarnings
        . turnOffSafeInfer
        . turnOffSafeHaskell

adaptTypeCheckResult :: [CommandLineOption] -> ModSummary -> TcGblEnv -> TcM TcGblEnv
adaptTypeCheckResult es ms tcg = do
  let m = ms_mod ms
      mn = moduleName m
      exceptionModules = mapMaybe (stripPrefix "--exception=") es
  if "Paths_" `isPrefixOf` moduleNameString mn || moduleNameString mn `elem` exceptionModules
    then pure tcg
    else do
      -- Pass A: collect coverables only; do not modify tcg_binds.
      (tcg', output) <- liftIO $ adaptTcGblEnv m [] tcg
      let coverables = ModuleCoverables {moduleCoverablesExpressions = adaptOutputCoverables output}
      forM_ (ml_hs_file (ms_location ms)) $ \sourceFile ->
        liftIO $ do
          p <- resolveFile' sourceFile
          sourceCode <- readFile sourceFile
          coverablesFile <- addExtension coverablesExtension p
          putStrLn $
            unwords
              [ "Outputing coverables file",
                fromAbsFile coverablesFile,
                "for source file",
                fromAbsFile p
              ]
          writeModuleCoverablesFile coverablesFile $
            ModuleCoverablesFile
              { moduleCoverablesFilePackageName = unitToString (moduleUnit m),
                moduleCoverablesFileModuleName = moduleNameString mn,
                moduleCoverablesFileSource = sourceCode,
                moduleCoverablesFileCoverables = coverables
              }
      pure tcg'
