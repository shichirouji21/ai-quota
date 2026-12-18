-- | Where nokori takes the certificates it trusts for HTTPS: a calculation
-- over the environment and the system bundle files that exist. No process
-- is started and no library default store is used.
module Nokori.Trust
  ( TrustOrigin (..)
  , TrustChoice (..)
  , chooseTrust
  , systemBundles
  ) where

-- | Which rule chose the file.
data TrustOrigin = FromSslCertFile | FromNokoriBundle | FromSystemBundle
  deriving stock (Eq, Show)

data TrustChoice = TrustFile !TrustOrigin !FilePath | TrustNone
  deriving stock (Eq, Show)

-- | System bundle files, in the order they are tried.
systemBundles :: [FilePath]
systemBundles =
  [ "/etc/ssl/cert.pem"
  , "/etc/ssl/certs/ca-certificates.crt"
  , "/etc/pki/tls/certs/ca-bundle.crt"
  ]

-- | First match wins: @SSL_CERT_FILE@ when set and non-empty; then
-- @NOKORI_CA_BUNDLE@ when set and non-empty (the Nix package sets it by
-- default); then the first system bundle that exists. Whatever is chosen
-- must yield certificates, or HTTPS fails closed: there is no fallback from
-- an explicit choice. @SSL_CERT_DIR@ is not read.
chooseTrust :: (String -> Maybe String) -> [FilePath] -> TrustChoice
chooseTrust lookupVar existing
  | Just f <- nonEmpty "SSL_CERT_FILE" = TrustFile FromSslCertFile f
  | Just f <- nonEmpty "NOKORI_CA_BUNDLE" = TrustFile FromNokoriBundle f
  | (f : _) <- filter (`elem` existing) systemBundles = TrustFile FromSystemBundle f
  | otherwise = TrustNone
  where
    nonEmpty v = case lookupVar v of
      Just s | not (null s) -> Just s
      _ -> Nothing
