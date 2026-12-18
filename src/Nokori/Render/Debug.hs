-- | @--debug@ lines for stderr: per provider its status and reason code,
-- and per source its outcome, cache use and timing. Only codes and
-- numbers; no provider text.
module Nokori.Render.Debug
  ( renderDebug
  ) where

import Data.Text (Text)
import qualified Data.Text as T

import Nokori.Model

renderDebug :: [ProviderReport] -> Text
renderDebug = T.unlines . concatMap provider

provider :: ProviderReport -> [Text]
provider r =
  (prefix <> "status=" <> statusKey (reportStatus r) <> " reason=" <> maybe "-" reasonCode (reportReason r)
     <> " ignored_entries=" <> tshow (reportIgnored r))
    : map source (reportSources r)
  where
    prefix = "[debug] " <> providerKey (reportProvider r) <> ": "
    source run =
      prefix <> "source=" <> sourceKey (runSource run) <> " outcome=" <> outcome (runOutcome run)
        <> " cache=" <> cache (runCache run)
        <> " elapsed_ms=" <> maybe "-" (\e -> tshow (max 0 (truncate (e * 1000) :: Integer))) (runElapsed run)
    outcome = \case
      Answered _ -> "answered"
      Failed _ why -> "failed:" <> reasonCode why
      Inapplicable na -> "not_applicable:" <> naReasonCode na
      NotContactable why -> "not_contactable:" <> reasonCode why
    cache = \case
      Fresh -> "miss"
      FromCache age -> "hit(age_s=" <> tshow (max 0 (truncate age :: Integer)) <> ")"

tshow :: (Show a) => a -> Text
tshow = T.pack . show
