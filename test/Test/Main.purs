module Test.Main where

import Prelude
import Main

import Control.Monad.Error.Class (class MonadThrow)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.Reader (runReaderT)
import Data.Either (Either(..))
import Data.Identity (Identity)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Effect (Effect)
import Effect.Aff (Error, error)
import Test.Spec (it)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] do
  it "type is completely extracted from term" $ run_typecheckTm true
    Nothing
    (lamTm "x" (Just boolTy) (varTm "x"))

  it "redundant domain annotation" $ run_typecheckTm false
    (Just (arrTy (Just boolTy) (Just boolTy)))
    (lamTm "x" (Just boolTy) (varTm "x"))

  it "extract domain from domain annotation" $ run_typecheckTm true
    (Just (arrTy Nothing (Just boolTy)))
    (lamTm "x" (Just boolTy) (varTm "x"))

run_typecheckTm :: forall m. MonadThrow Error m => Boolean -> Maybe Ty -> Tm -> m Unit
run_typecheckTm success mb_ty tm = do
  let
    result = typecheckTm mb_ty tm
      # flip runReaderT { ctx: Map.empty }
      # runExceptT
      # (unwrap :: Identity _ -> _)
  case result of
    Left (TypecheckErr msg) | success -> throwError $ error $ msg
    Right ty | not success -> throwError $ error $ "Expected test to fail, but actually succeeded with type: " <> prettyMaybeTy ty
    _ -> pure unit

