module Main where

import Prelude

import Control.Alt ((<|>))
import Control.Monad.Error.Class (class MonadThrow, throwError)
import Control.Monad.Reader (class MonadReader, ask, local)
import Data.Eq.Generic (genericEq)
import Data.Generic.Rep (class Generic)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Show.Generic (genericShow)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

--------------------------------------------------------------------------------

main :: Effect Unit
main = do
  log "🍝"

--------------------------------------------------------------------------------

data Prog = Prog (Array Stmt)

data Stmt = DefTm Name Ty Tm

data Tm
  = VarTm VarTm
  | LamTm LamTm
  | AppTm AppTm

type VarTm = { ref :: Name }

varTm :: String -> Tm
varTm ref = VarTm { ref: Name ref }

type LamTm = { prm :: Name, mb_dom :: Maybe Ty, body :: Tm }

lamTm :: String -> Maybe Ty -> Tm -> Tm
lamTm prm mb_dom body = LamTm { prm: Name prm, mb_dom, body }

type AppTm = { apl :: Tm, arg :: Tm }

appTm :: Tm -> Tm -> Tm
appTm apl arg = AppTm { apl, arg }

derive instance Generic Tm _

instance Show Tm where
  show x = genericShow x

instance Eq Tm where
  eq x = genericEq x

data Ty
  = BaseTy BaseTy
  | ArrTy ArrTy

type ArrTy = { mb_dom :: Maybe Ty, mb_cod :: Maybe Ty }

arrTy :: Maybe Ty -> Maybe Ty -> Ty
arrTy mb_dom mb_cod = ArrTy { mb_dom, mb_cod }

boolTy :: Ty
boolTy = BaseTy BoolTy

derive instance Generic Ty _

instance Show Ty where
  show x = genericShow x

instance Eq Ty where
  eq x = genericEq x

data BaseTy = BoolTy

derive instance Generic BaseTy _

instance Show BaseTy where
  show x = genericShow x

instance Eq BaseTy where
  eq x = genericEq x

newtype Name = Name String

derive newtype instance Show Name

derive newtype instance Ord Name

derive newtype instance Eq Name

--------------------------------------------------------------------------------

prettyTm :: Tm -> String
prettyTm (VarTm var) = prettyName var.ref
prettyTm (LamTm lam) = "(fun " <> prettyName lam.prm <> (lam.mb_dom # maybe "" \dom -> " : " <> prettyTy dom) <> " => " <> prettyTm lam.body <> ")"
prettyTm (AppTm app) = "(" <> prettyTm app.apl <> " " <> prettyTm app.arg <> ")"

prettyTy :: Ty -> String
prettyTy (BaseTy base) = prettyBaseTy base
prettyTy (ArrTy arr) = "(" <> prettyMaybeTy arr.mb_dom <> " -> " <> prettyMaybeTy arr.mb_cod <> ")"

prettyBaseTy :: BaseTy -> String
prettyBaseTy BoolTy = "Bool"

prettyMaybeTy :: Maybe Ty -> String
prettyMaybeTy Nothing = "?"
prettyMaybeTy (Just ty) = prettyTy ty

prettyName :: Name -> String
prettyName (Name s) = s

--------------------------------------------------------------------------------

type TypecheckCtx = { ctx :: Map Name (Maybe Ty) }

newtype TypecheckErr = TypecheckErr String

derive newtype instance Show TypecheckErr

derive newtype instance Eq TypecheckErr

typecheckTm
  :: forall m
   . MonadReader TypecheckCtx m
  => MonadThrow TypecheckErr m
  => Maybe Ty
  -> Tm
  -> m (Maybe Ty)
-- VarTm
typecheckTm mb_ty tm@(VarTm var) = do
  { ctx } <- ask
  case mb_ty /\ (ctx # Map.lookup var.ref) of
    _ /\ Nothing -> throwError $ TypecheckErr $ "Unrecognized variable " <> prettyTm tm
    _ /\ Just Nothing -> pure Nothing
    Nothing /\ Just (Just ty') -> pure $ Just ty'
    Just ty /\ Just (Just ty') -> do
      unless (ty == ty') do throwError $ TypecheckErr $ prettyTm tm <> " was expected to have type " <> prettyTy ty <> " yes it actually has type " <> prettyTy ty'
      pure $ Just ty'
-- LamTm
typecheckTm (Just (ArrTy arr)) tm@(LamTm lam) =
  case lam.mb_dom /\ arr.mb_dom of
    Just dom /\ Just dom' -> throwError $ TypecheckErr $ "Redundant domain annotation for " <> prettyTm tm <> " since it's already expected to have domain " <> prettyTy dom <> " yes it's annotated to have domain " <> prettyTy dom'
    Nothing /\ Nothing -> throwError $ TypecheckErr $ "Unknown domain for " <> prettyTm tm <> " since it doesn't have an expected domain and doesn't have a domain annotation"
    mb_dom /\ mb_dom' -> do
      mb_cod <- local (\ctx -> ctx { ctx = ctx.ctx # Map.insert lam.prm mb_dom }) do
        typecheckTm arr.mb_cod lam.body
      pure $ Just $ ArrTy { mb_dom: mb_dom <|> mb_dom', mb_cod }
typecheckTm (Just ty) tm@(LamTm _) = throwError $ TypecheckErr $ "Term " <> prettyTm tm <> " was expected to have non-function type " <> prettyTy ty <> " yet it is a function"
typecheckTm Nothing (LamTm lam) = do
  mb_cod <- local (\ctx -> ctx { ctx = ctx.ctx # Map.insert lam.prm Nothing }) do
    typecheckTm Nothing lam.body
  pure $ Just $ ArrTy { mb_dom: lam.mb_dom, mb_cod }
-- AppTm
typecheckTm ty (AppTm app) = do
  arr <- typecheckTm (Just (ArrTy { mb_dom: Nothing, mb_cod: ty })) app.apl >>= case _ of
    Just (ArrTy arr) -> pure arr
    Just aplTy -> throwError $ TypecheckErr $ "Term " <> prettyTm app.apl <> " was expected to have a function type since it is applied to term " <> prettyTm app.arg <> " yet it actually has type non-function type " <> prettyTy aplTy
    Nothing -> throwError $ TypecheckErr $ "Term " <> prettyTm app.apl <> " was expected to have a function type since it is applied to term " <> prettyTm app.arg <> " yet it actually has an unknown type"
  _ <- typecheckTm arr.mb_dom app.arg
  pure arr.mb_cod
