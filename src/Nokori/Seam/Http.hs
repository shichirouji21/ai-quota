-- | The HTTP seam: GET only, to one endpoint, for a fixed set of paths.
--
-- The production constructor ('newHttp') is fixed to
-- @https://api.anthropic.com@. TLS verifies the certificate chain and the
-- host name against a store nokori loads itself ("Nokori.Trust"); the
-- library's system-store loader, which can start a process, is never used.
-- Proxies from the environment are ignored and redirects are not followed.
-- Each request has a deadline and a bound on the response size.
module Nokori.Seam.Http
  ( Endpoint (..)
  , anthropic
  , Request (..)
  , Response (..)
  , HttpFailure (..)
  , Http (..)
  , HttpLimits (..)
  , defaultHttpLimits
  , allowedPaths
  , loadTrust
  , newHttp
  , newHttpFor
  ) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (filterM)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.CaseInsensitive as CI
import Data.X509.CertificateStore (CertificateStore, listCertificates, readCertificateStore)
import qualified Network.Connection as NC (TLSSettings (TLSSettings))
import Network.Connection.Internal (ConnectionContext (ConnectionContext))
import qualified Network.HTTP.Client as H
  ( HttpException (..)
  , HttpExceptionContent (..)
  , ManagerSettings (managerResponseTimeout)
  , Request (..)
  , Response (..)
  , brRead
  , defaultManagerSettings
  , defaultRequest
  , managerSetProxy
  , newManager
  , noProxy
  , responseTimeoutMicro
  , withResponse
  )
import qualified Network.HTTP.Client.TLS as HT (mkManagerSettingsContext)
import Network.HTTP.Types (renderSimpleQuery)
import Network.HTTP.Types.Status (statusCode)
import qualified Network.TLS as TLS (ClientParams (..), Shared (..), defaultParamsClient, defaultShared, defaultSupported)
import System.Directory (doesFileExist)
import System.Timeout (timeout)

import Nokori.Trust (TrustChoice (..), chooseTrust, systemBundles)

data Endpoint = Endpoint
  { endpointTls :: !Bool
  , endpointHost :: !String
  , endpointPort :: !Int
  }
  deriving stock (Eq, Show)

anthropic :: Endpoint
anthropic = Endpoint True "api.anthropic.com" 443

-- | A GET request: one of 'allowedPaths', its query (keys may repeat) and
-- headers.
data Request = Request
  { requestPath :: !ByteString
  , requestQuery :: ![(ByteString, ByteString)]
  , requestHeaders :: ![(ByteString, ByteString)]
  }
  deriving stock (Eq)

-- | Shows the path and the names of query parameters and headers, never
-- their values (the authorization header carries the token).
instance Show Request where
  showsPrec d r =
    showParen (d > 10) $
      showString "Request "
        . showsPrec 11 (requestPath r)
        . showString " query "
        . showsPrec 11 (map fst (requestQuery r))
        . showString " headers "
        . showsPrec 11 (map fst (requestHeaders r))

data Response = Response
  { responseStatus :: !Int
  , responseBody :: !ByteString
  }
  deriving stock (Eq, Show)

data HttpFailure
  = -- | Refused before any connection: the path is not allowed.
    HttpRefused
  | -- | No usable trusted certificates.
    HttpTrustUnavailable
  | HttpTimeout
  | -- | Connection, name resolution or TLS failure.
    HttpNetwork
  | HttpTooLarge
  deriving stock (Eq, Show)

newtype Http = Http {httpGet :: Request -> IO (Either HttpFailure Response)}

data HttpLimits = HttpLimits
  { httpSeconds :: !Double
  , httpMaxBody :: !Int
  }
  deriving stock (Eq, Show)

-- | 10 seconds per request, at most 1 MiB of response body.
defaultHttpLimits :: HttpLimits
defaultHttpLimits = HttpLimits 10 1048576

-- | The only paths nokori requests.
allowedPaths :: [ByteString]
allowedPaths =
  [ "/api/oauth/usage"
  , "/v1/organizations/spend_limits/effective"
  , "/v1/organizations/analytics/cost"
  ]

-- | Load the trusted certificates chosen by 'chooseTrust'. A chosen source
-- that yields no certificate fails closed.
loadTrust :: (String -> IO (Maybe String)) -> IO (Either HttpFailure CertificateStore)
loadTrust lookupVar = do
  sslCertFile <- lookupVar "SSL_CERT_FILE"
  bundle <- lookupVar "NOKORI_CA_BUNDLE"
  existing <- filterM doesFileExist systemBundles
  let vars v = case v of
        "SSL_CERT_FILE" -> sslCertFile
        "NOKORI_CA_BUNDLE" -> bundle
        _ -> Nothing
  case chooseTrust vars existing of
    TrustNone -> pure (Left HttpTrustUnavailable)
    TrustFile _ file -> do
      r <- trySync (readCertificateStore file)
      pure $ case r of
        Right (Just store) | not (null (listCertificates store)) -> Right store
        _ -> Left HttpTrustUnavailable

-- | The production client: @https://api.anthropic.com@ with the given trust.
newHttp :: HttpLimits -> Either HttpFailure CertificateStore -> IO Http
newHttp limits trust = newHttpFor limits anthropic (either (const Nothing) Just trust)

-- | A client for one endpoint. A TLS endpoint without a store refuses
-- every request with 'HttpTrustUnavailable' before connecting.
newHttpFor :: HttpLimits -> Endpoint -> Maybe CertificateStore -> IO Http
newHttpFor limits ep store
  | endpointTls ep, Nothing <- store = pure (Http (\_ -> pure (Left HttpTrustUnavailable)))
  | otherwise = do
      let timeoutSetting = H.responseTimeoutMicro (micros (httpSeconds limits))
          base = case store of
            Just s | endpointTls ep ->
              let params =
                    (TLS.defaultParamsClient (endpointHost ep) "")
                      { TLS.clientShared = TLS.defaultShared {TLS.sharedCAStore = s}
                      , TLS.clientSupported = TLS.defaultSupported
                      }
              in HT.mkManagerSettingsContext (Just (ConnectionContext s)) (NC.TLSSettings params) Nothing
            _ -> H.defaultManagerSettings
          settings = H.managerSetProxy H.noProxy base {H.managerResponseTimeout = timeoutSetting}
      manager <- H.newManager settings
      pure (Http (get manager))
  where
    get manager req
      | requestPath req `notElem` allowedPaths = pure (Left HttpRefused)
      | otherwise = do
          let hreq =
                H.defaultRequest
                  { H.secure = endpointTls ep
                  , H.host = BC.pack (endpointHost ep)
                  , H.port = endpointPort ep
                  , H.method = "GET"
                  , H.path = requestPath req
                  , H.queryString = renderSimpleQuery True (requestQuery req)
                  , H.requestHeaders = [(CI.mk k, v) | (k, v) <- requestHeaders req]
                  , H.redirectCount = 0
                  , H.checkResponse = \_ _ -> pure ()
                  , H.proxy = Nothing
                  }
          r <- timeout (micros (httpSeconds limits)) (trySync (H.withResponse hreq manager readBody))
          pure $ case r of
            Nothing -> Left HttpTimeout
            Just (Right result) -> result
            Just (Left e) -> Left (classify e)
    readBody resp = do
      let status = statusCode (H.responseStatus resp)
          loop acc n = do
            chunk <- H.brRead (H.responseBody resp)
            if BS.null chunk
              then pure (Right (Response status (BS.concat (reverse acc))))
              else
                if n + BS.length chunk > httpMaxBody limits
                  then pure (Left HttpTooLarge)
                  else loop (chunk : acc) (n + BS.length chunk)
      loop [] 0
    classify e = case fromException e of
      Just (H.HttpExceptionRequest _ content) -> case content of
        H.ResponseTimeout -> HttpTimeout
        H.ConnectionTimeout -> HttpTimeout
        _ -> HttpNetwork
      Just (H.InvalidUrlException _ _) -> HttpRefused
      Nothing -> HttpNetwork

-- | Catch synchronous exceptions only; asynchronous ones (a deadline,
-- Ctrl-C) pass.
trySync :: IO a -> IO (Either SomeException a)
trySync action = do
  r <- try action
  case r of
    Left e | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
    _ -> pure r

micros :: Double -> Int
micros s = max 0 (round (s * 1000000))
