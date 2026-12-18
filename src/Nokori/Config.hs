-- | The optional TOML configuration: parsing and validation, a pure
-- calculation from the file's bytes to a 'Config' or a list of errors.
-- Error messages name the key path and what is expected; they never echo a
-- configured value, and they quote a key only when it is a short plain
-- name.
module Nokori.Config
  ( Config (..)
  , CodexConfig (..)
  , CopilotConfig (..)
  , ClaudeConfig (..)
  , ClaudeMode (..)
  , modeKey
  , Billing (..)
  , defaultConfig
  , ConfigError (..)
  , decodeConfig
  , parseConfig
  , maxConfigBytes
  , providerEnabled
  , enabledProviders
  , metricEnabled
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isDigit)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Toml.Semantics (SemanticError (..), Table' (..), Value' (..), semantics, valueAnn)
import Toml.Syntax (Located (..), Position (..), parseRawToml)

import Nokori.Model (MetricId (..), ProviderId (..), allProviders, providerKey)
import Nokori.Money (parseBudget)
import Nokori.Token (isEnvVarName, isUserId)

data Config = Config
  { cfgCodex :: !CodexConfig
  , cfgCopilot :: !CopilotConfig
  , cfgClaude :: !ClaudeConfig
  }
  deriving stock (Eq, Show)

data CodexConfig = CodexConfig
  { codexEnabled :: !Bool
  , codexFiveHour :: !Bool
  , codexWeekly :: !Bool
  }
  deriving stock (Eq, Show)

data CopilotConfig = CopilotConfig
  { copilotEnabled :: !Bool
  , copilotPremium :: !Bool
  , copilotOther :: !Bool
  }
  deriving stock (Eq, Show)

data ClaudeConfig = ClaudeConfig
  { claudeEnabled :: !Bool
  , claudeMode :: !ClaudeMode
  , claudeFiveHour :: !Bool
  , claudeWeekly :: !Bool
  , claudeFable :: !Bool
  , claudeOtherWeekly :: !Bool
  , claudeSpend :: !Bool
  , claudeBilling :: !(Maybe Billing)
  }
  deriving stock (Eq, Show)

data ClaudeMode = ModeAuto | ModeSubscription | ModeEnterprise | ModeConsole
  deriving stock (Eq, Show, Enum, Bounded)

modeKey :: ClaudeMode -> Text
modeKey = \case
  ModeAuto -> "auto"
  ModeSubscription -> "subscription"
  ModeEnterprise -> "enterprise"
  ModeConsole -> "console"

-- | Admin billing settings. The key itself is never in the file: only the
-- name of the environment variable that holds it.
data Billing = Billing
  { billingKeyEnv :: !(Maybe Text)
  , billingUserId :: !(Maybe Text)
  , billingBudget :: !(Maybe Rational)
  }
  deriving stock (Eq, Show)

-- | No file: every provider and metric enabled, mode auto, no billing.
defaultConfig :: Config
defaultConfig =
  Config
    { cfgCodex = CodexConfig True True True
    , cfgCopilot = CopilotConfig True True True
    , cfgClaude = ClaudeConfig True ModeAuto True True True True True Nothing
    }

providerEnabled :: Config -> ProviderId -> Bool
providerEnabled cfg = \case
  Codex -> codexEnabled (cfgCodex cfg)
  Copilot -> copilotEnabled (cfgCopilot cfg)
  Claude -> claudeEnabled (cfgClaude cfg)

enabledProviders :: Config -> [ProviderId]
enabledProviders cfg = filter (providerEnabled cfg) allProviders

-- | Whether the switch that governs this metric is on. Each displayed
-- metric is governed by exactly one switch.
metricEnabled :: Config -> MetricId -> Bool
metricEnabled cfg = \case
  CodexFiveHour -> codexFiveHour (cfgCodex cfg)
  CodexWeekly -> codexWeekly (cfgCodex cfg)
  CopilotPremium -> copilotPremium (cfgCopilot cfg)
  CopilotOther _ -> copilotOther (cfgCopilot cfg)
  ClaudeFiveHour -> claudeFiveHour (cfgClaude cfg)
  ClaudeWeekly -> claudeWeekly (cfgClaude cfg)
  ClaudeFableWeekly -> claudeFable (cfgClaude cfg)
  ClaudeOtherWeekly _ -> claudeOtherWeekly (cfgClaude cfg)
  ClaudeSpend -> claudeSpend (cfgClaude cfg)

-- | A configuration problem: where (line and column, when known), which
-- key path, and what is expected.
data ConfigError = ConfigError
  { errPosition :: !(Maybe (Int, Int))
  , errPath :: !Text
  , errProblem :: !Text
  }
  deriving stock (Eq, Show)

-- | Configuration files larger than this are rejected.
maxConfigBytes :: Int
maxConfigBytes = 65536

-- | Decode the file's bytes: size bound, strict UTF-8, then 'parseConfig'.
decodeConfig :: ByteString -> Either [ConfigError] Config
decodeConfig bytes
  | BS.length bytes > maxConfigBytes =
      Left [ConfigError Nothing "" "the file is larger than 64 KiB"]
  | otherwise = case TE.decodeUtf8' bytes of
      Left _ -> Left [ConfigError Nothing "" "the file is not valid UTF-8"]
      Right txt -> parseConfig txt

-- | Parse and validate TOML text.
parseConfig :: Text -> Either [ConfigError] Config
parseConfig txt = case parseRawToml txt of
  Left located ->
    Left [ConfigError (Just (posPair (locPosition located))) "" "invalid TOML syntax"]
  Right exprs -> case semantics exprs of
    Left err ->
      Left [ConfigError (Just (posPair (errorAnn err))) "" "a key or table is defined more than once"]
    Right table -> validate table

type Tbl = Table' Position

type Val = Value' Position

posPair :: Position -> (Int, Int)
posPair p = (posLine p, posColumn p)

-- | Collects errors; the value is meaningful only when no error was added.
newtype V a = V ([ConfigError], a)

instance Functor V where
  fmap f (V (e, a)) = V (e, f a)

instance Applicative V where
  pure a = V ([], a)
  V (e1, f) <*> V (e2, a) = V (e1 <> e2, f a)

instance Monad V where
  V (e1, a) >>= k = let V (e2, b) = k a in V (e1 <> e2, b)

failAt :: Maybe Position -> Text -> Text -> V ()
failAt pos path problem = V ([ConfigError (posPair <$> pos) path problem], ())

validate :: Tbl -> Either [ConfigError] Config
validate top =
  let V (errs, cfg) = do
        checkKeys "" top ["providers"]
        provs <- optTable "providers" top "providers"
        maybe (pure ()) (\t -> checkKeys "providers" t (map providerKey allProviders)) provs
        codex <- providerTable provs "codex" codexKeys
        copilot <- providerTable provs "copilot" copilotKeys
        claude <- providerTable provs "claude" claudeKeys
        codexCfg <- codexConfig codex
        copilotCfg <- copilotConfig copilot
        claudeCfg <- claudeConfig claude
        let cfg' = Config codexCfg copilotCfg claudeCfg
        crossChecks cfg' claude
        pure cfg'
  in if null errs then Right cfg else Left (sortOn errPosition errs)
  where
    providerTable provs name keys = case provs of
      Nothing -> pure Nothing
      Just t -> do
        sub <- optTable ("providers." <> name) t name
        maybe (pure ()) (\s -> checkKeys ("providers." <> name) s keys) sub
        pure sub

codexKeys, copilotKeys, claudeKeys, billingKeys :: [Text]
codexKeys = ["enabled", "five_hour", "weekly"]
copilotKeys = ["enabled", "premium_requests", "other_quotas"]
claudeKeys = ["enabled", "mode", "five_hour", "weekly", "fable_weekly", "other_weekly", "spend", "billing"]
billingKeys = ["admin_key_env", "user_id", "monthly_budget_usd"]

-- | Report every key of the table that is not in the allowed list.
checkKeys :: Text -> Tbl -> [Text] -> V ()
checkKeys path (MkTable m) allowed =
  mapM_
    report
    [ (k, pos)
    | (k, (pos, _)) <- Map.toList m
    , k `notElem` allowed
    ]
  where
    report (k, pos) =
      failAt (Just pos) (joinPath path (shownKey k)) "unknown key"
    shownKey k
      | T.length k <= 32 && T.all (\c -> isAsciiLower c || isDigit c || c == '_') k && not (T.null k) = k
      | otherwise = "<key>"

joinPath :: Text -> Text -> Text
joinPath "" k = k
joinPath p k = p <> "." <> k

lookupKey :: Text -> Maybe Tbl -> Maybe (Position, Val)
lookupKey k = \case
  Nothing -> Nothing
  Just (MkTable m) -> Map.lookup k m

optTable :: Text -> Tbl -> Text -> V (Maybe Tbl)
optTable path (MkTable m) k = case Map.lookup k m of
  Nothing -> pure Nothing
  Just (_, Table' _ t) -> pure (Just t)
  Just (pos, _) -> do
    failAt (Just pos) path "expected a table"
    pure Nothing

optBool :: Text -> Maybe Tbl -> Text -> V Bool
optBool path tbl k = case lookupKey k tbl of
  Nothing -> pure True
  Just (_, Bool' _ b) -> pure b
  Just (_, v) -> do
    failAt (Just (valueAnn v)) (joinPath path k) "expected true or false"
    pure True

codexConfig :: Maybe Tbl -> V CodexConfig
codexConfig t =
  CodexConfig
    <$> optBool p t "enabled"
    <*> optBool p t "five_hour"
    <*> optBool p t "weekly"
  where
    p = "providers.codex"

copilotConfig :: Maybe Tbl -> V CopilotConfig
copilotConfig t =
  CopilotConfig
    <$> optBool p t "enabled"
    <*> optBool p t "premium_requests"
    <*> optBool p t "other_quotas"
  where
    p = "providers.copilot"

claudeConfig :: Maybe Tbl -> V ClaudeConfig
claudeConfig t = do
  enabled <- optBool p t "enabled"
  mode <- modeValue
  fiveHour <- optBool p t "five_hour"
  weekly <- optBool p t "weekly"
  fable <- optBool p t "fable_weekly"
  other <- optBool p t "other_weekly"
  spend <- optBool p t "spend"
  billing <- case t of
    Nothing -> pure Nothing
    Just tbl -> do
      sub <- optTable (p <> ".billing") tbl "billing"
      case sub of
        Nothing -> pure Nothing
        Just b -> do
          checkKeys (p <> ".billing") b billingKeys
          Just <$> billingConfig b
  pure (ClaudeConfig enabled mode fiveHour weekly fable other spend billing)
  where
    p = "providers.claude"
    modeValue = case lookupKey "mode" t of
      Nothing -> pure ModeAuto
      Just (_, Text' vp s) -> case lookup s [(modeKey m, m) | m <- [minBound .. maxBound]] of
        Just m -> pure m
        Nothing -> do
          failAt (Just vp) (p <> ".mode") "expected one of \"auto\", \"subscription\", \"enterprise\", \"console\""
          pure ModeAuto
      Just (_, v) -> do
        failAt (Just (valueAnn v)) (p <> ".mode") "expected a string: \"auto\", \"subscription\", \"enterprise\" or \"console\""
        pure ModeAuto

billingConfig :: Tbl -> V Billing
billingConfig b = do
  keyEnv <-
    optString "admin_key_env" isEnvVarName
      "expected the NAME of an environment variable (ASCII letters, digits and _, not starting with a digit), never the key itself"
  userId <-
    optString "user_id" isUserId
      "expected a billing user id of 1 to 64 ASCII letters, digits, _ or -"
  budget <- case lookupKey "monthly_budget_usd" (Just b) of
    Nothing -> pure Nothing
    Just (_, Text' vp s) -> case parseBudget s of
      Just v -> pure (Just v)
      Nothing -> budgetError vp
    Just (_, v) -> budgetError (valueAnn v)
  pure (Billing keyEnv userId budget)
  where
    p = "providers.claude.billing"
    budgetError pos = do
      failAt (Just pos) (p <> ".monthly_budget_usd")
        "expected a decimal string greater than zero with at most two decimals, such as \"100.00\""
      pure Nothing
    optString k ok problem = case lookupKey k (Just b) of
      Nothing -> pure Nothing
      Just (_, Text' vp s)
        | ok s -> pure (Just s)
        | otherwise -> failAt (Just vp) (p <> "." <> k) problem >> pure Nothing
      Just (_, v) -> failAt (Just (valueAnn v)) (p <> "." <> k) problem >> pure Nothing

-- | Checks across keys: admin modes need a key variable, an enabled
-- provider needs an enabled metric, and some provider must be enabled.
crossChecks :: Config -> Maybe Tbl -> V ()
crossChecks cfg claude = do
  let cl = cfgClaude cfg
      hasKeyEnv = isJust (billingKeyEnv =<< claudeBilling cl)
  if claudeMode cl `elem` [ModeEnterprise, ModeConsole] && not hasKeyEnv
    then
      failAt (fst <$> lookupKey "mode" claude) "providers.claude.mode"
        "mode \"enterprise\" or \"console\" needs providers.claude.billing.admin_key_env"
    else pure ()
  let allOff name enabled switches =
        if enabled && not (or switches)
          then failAt Nothing ("providers." <> name)
                 "every metric is disabled; set enabled = false instead"
          else pure ()
      cx = cfgCodex cfg
      cp = cfgCopilot cfg
  allOff "codex" (codexEnabled cx) [codexFiveHour cx, codexWeekly cx]
  allOff "copilot" (copilotEnabled cp) [copilotPremium cp, copilotOther cp]
  allOff "claude" (claudeEnabled cl)
    [claudeFiveHour cl, claudeWeekly cl, claudeFable cl, claudeOtherWeekly cl, claudeSpend cl]
  if null (enabledProviders cfg)
    then failAt Nothing "providers" "no provider is enabled"
    else pure ()
