-- | Which sources a run starts, from the configuration and the
-- environment, and how each one's cache identity is computed.
module Nokori.Sources
  ( Seams (..)
  , buildJobs
  , codexIdentity
  , copilotIdentity
  , codexTokenVariables
  , ghTokenVariables
  ) where

import qualified Data.ByteString.Char8 as BC
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import System.FilePath (isAbsolute, (</>))

import Nokori.Config
import Nokori.Coordinator (Job (..), sessionTtl)
import Nokori.Fingerprint (fingerprint)
import Nokori.Model
import Nokori.Provider.Claude
import Nokori.Provider.ClaudeAdmin (AdminSeams (..), adminJob)
import Nokori.Provider.Codex (fetchCodex)
import Nokori.Provider.Copilot (fetchCopilot)
import Nokori.Seam.Files
import Nokori.Seam.Http (Http)
import Nokori.Seam.Process (Processes)
import Nokori.Select (AdminKind (..), SpendPlan (..), spendPlan)

-- | The outside, as the sources see it. The environment is a snapshot.
data Seams = Seams
  { seamsProcesses :: Processes
  , seamsFiles :: Files
  , seamsHttp :: IO Http
  , seamsEnv :: String -> Maybe String
  , seamsClock :: IO UTCTime
  , seamsDarwin :: Bool
  }

-- | Variables that select a Codex account other than the stored login.
codexTokenVariables :: [String]
codexTokenVariables = ["OPENAI_API_KEY", "CODEX_API_KEY"]

-- | Variables that give gh a token other than the stored login.
ghTokenVariables :: [String]
ghTokenVariables = ["GH_TOKEN", "GITHUB_TOKEN", "GH_ENTERPRISE_TOKEN", "GITHUB_ENTERPRISE_TOKEN"]

nonEmpty :: (String -> Maybe String) -> String -> Maybe String
nonEmpty env v = case env v of
  Just s | not (null s) -> Just s
  _ -> Nothing

-- | Codex's cache identity: its home directory and the stat of its stored
-- login; none (not cached) when a key variable is set or the file is
-- missing. No content is read.
codexIdentity :: Files -> (String -> Maybe String) -> IO (Maybe Text)
codexIdentity files env
  | any (isJust . nonEmpty env) codexTokenVariables = pure Nothing
  | otherwise = case maybe ((</> ".codex") <$> nonEmpty env "HOME") Just (nonEmpty env "CODEX_HOME") of
      Nothing -> pure Nothing
      Just dir -> fmap (stamped ["codex-1", BC.pack dir]) <$> statFile files (dir </> "auth.json")

-- | Copilot's cache identity: gh's configuration directory, the target
-- host and the stat of gh's hosts file; none when a token variable is set
-- or the file is missing. No content is read.
copilotIdentity :: Files -> (String -> Maybe String) -> IO (Maybe Text)
copilotIdentity files env
  | any (isJust . nonEmpty env) ghTokenVariables = pure Nothing
  | otherwise = case dir of
      Nothing -> pure Nothing
      Just d -> fmap (stamped ["copilot-1", BC.pack d, BC.pack host]) <$> statFile files (d </> "hosts.yml")
  where
    host = maybe "github.com" id (nonEmpty env "GH_HOST")
    xdg = case nonEmpty env "XDG_CONFIG_HOME" of
      Just x | isAbsolute x -> Just (x </> "gh")
      _ -> Nothing
    dir = case nonEmpty env "GH_CONFIG_DIR" of
      Just d -> Just d
      Nothing -> maybe ((\h -> h </> ".config" </> "gh") <$> nonEmpty env "HOME") Just xdg

stamped :: [BC.ByteString] -> Stamp -> Text
stamped parts s =
  fingerprint (parts <> map (BC.pack . show) [stampDevice s, stampInode s, stampSize s, stampMtimeNs s])

-- | The jobs of each requested provider. A source runs only when an
-- enabled metric needs it. The configured admin key variable is removed
-- from every child's environment.
buildJobs :: Seams -> Config -> [ProviderId] -> IO [(ProviderId, [Job])]
buildJobs seams cfg = mapM (\p -> (,) p <$> jobsFor p)
  where
    env = seamsEnv seams
    procs = seamsProcesses seams
    files = seamsFiles seams
    claude = cfgClaude cfg
    removeEnv = maybe [] (\v -> [T.unpack v]) (billingKeyEnv =<< claudeBilling claude)
    jobsFor = \case
      Codex ->
        pure [Job SourceCodexAppServer sessionTtl (codexIdentity files env) (fetchCodex procs removeEnv (seamsClock seams))]
      Copilot ->
        pure [Job SourceCopilotUser sessionTtl (copilotIdentity files env) (fetchCopilot procs removeEnv (seamsClock seams))]
      Claude -> do
        let plan = spendPlan claude (\v -> T.pack <$> env (T.unpack v))
            servesSpend = plan == SpendFromSession
            windowsWanted = any (metricEnabled cfg) [ClaudeFiveHour, ClaudeWeekly, ClaudeFableWeekly, ClaudeOtherWeekly ""]
        session <-
          if windowsWanted || servesSpend
            then case resolveClaudeEnv env of
              Nothing -> pure [Job SourceClaudeSession sessionTtl (pure Nothing) (pure (Failed FailUnavailable ReasonIdentityUnknown))]
              Just cenv ->
                (: []) <$> sessionJob (ClaudeSeams procs files (seamsHttp seams) (seamsClock seams) (seamsDarwin seams) removeEnv) cenv (claudeMode claude) servesSpend
            else pure []
        let admin = case plan of
              SpendAdminNotContactable kind why -> [Job (adminSource kind) sessionTtl (pure Nothing) (pure (NotContactable why))]
              SpendFromAdmin kind var uid -> case nonEmpty env (T.unpack var) of
                Just key -> [adminJob (AdminSeams (seamsHttp seams) (seamsClock seams)) kind (claudeMode claude) uid (BC.pack key)]
                -- the plan saw the variable set; read again, it is not
                Nothing -> [Job (adminSource (Just kind)) sessionTtl (pure Nothing) (pure (NotContactable (ReasonBillingKeyUnset var)))]
              _ -> []
        pure (session <> admin)
    adminSource = \case
      Just AdminEnterprise -> SourceClaudeEnterprise
      Just AdminConsole -> SourceClaudeConsole
      Nothing -> SourceClaudeAdmin
