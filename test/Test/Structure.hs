-- | A structural check of the product source: only the seam modules may
-- reach processes and the network; nothing may use a library's default
-- trust loader; and no HTTP method but GET is ever named.
module Test.Structure
  ( tests
  , violations
  ) where

import Control.Monad (forM)
import Data.List (isSuffixOf, sort)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

-- | Module prefixes that reach processes, and the one file allowed to use
-- them.
processModules :: [Text]
processModules = ["System.Process", "System.Posix.Process", "System.Posix.Signals"]

-- | Module prefixes that reach the network or TLS.
networkModules :: [Text]
networkModules = ["Network.HTTP.Client", "Network.Connection", "Network.TLS", "Network.Socket", "Data.X509", "System.X509"]

processSeam, httpSeam :: FilePath
processSeam = "src/Nokori/Seam/Process.hs"
httpSeam = "src/Nokori/Seam/Http.hs"

-- | Names that build a library's default trust store (it can start a
-- process) or send another method than GET.
forbidden :: [Text]
forbidden =
  [ "initConnectionContext"
  , "getSystemCertificateStore"
  , "globalConnectionContext"
  , "newTlsManager"
  , "tlsManagerSettings"
  , "mkManagerSettings "
  , "System.X509"
  , "methodPost"
  , "methodPut"
  , "methodDelete"
  , "methodPatch"
  , "\"POST\""
  , "\"PUT\""
  , "\"DELETE\""
  , "\"PATCH\""
  ]

-- | Every violation in the given files (path, contents).
violations :: [(FilePath, Text)] -> [String]
violations files = concatMap check files
  where
    check (path, txt) =
      [ path <> ": imports " <> T.unpack m
      | m <- imports txt
      , any (`T.isPrefixOf` m) processModules
      , path /= processSeam
      ]
        <> [ path <> ": imports " <> T.unpack m
           | m <- imports txt
           , any (`T.isPrefixOf` m) networkModules
           , path /= httpSeam
           ]
        <> [path <> ": foreign import" | "foreign import" `T.isInfixOf` txt, path /= processSeam]
        <> [path <> ": names " <> T.unpack f | f <- forbidden, f `T.isInfixOf` txt]
        <> [ path <> ": an HTTP method other than GET"
           | l <- T.lines txt
           , "H.method =" `T.isInfixOf` l
           , not ("H.method = \"GET\"" `T.isInfixOf` l)
           ]
    imports txt =
      [ m
      | l <- T.lines txt
      , Just rest <- [T.stripPrefix "import " (T.stripStart l)]
      , let ws = T.words rest
      , m <- take 1 (dropWhile (`elem` ["qualified", "safe", "{-# SOURCE #-}"]) ws)
      ]

sourceFiles :: FilePath -> IO [FilePath]
sourceFiles dir = do
  entries <- sort <$> listDirectory dir
  fmap concat . forM entries $ \e -> do
    let p = dir </> e
    isDir <- doesDirectoryExist p
    if isDir then sourceFiles p else pure [p | ".hs" `isSuffixOf` p]

tests :: TestTree
tests =
  testGroup
    "structure"
    [ testCase "only the seams reach processes and the network; GET only; no default trust loader" $ do
        paths <- sourceFiles "src"
        assertBool "the source tree was found" (processSeam `elem` paths && httpSeam `elem` paths && length paths >= 15)
        files <- forM paths $ \p -> (,) p <$> TIO.readFile p
        violations files @?= []
    , testCase "the check finds planted violations (control)" $ do
        seam <- TIO.readFile httpSeam
        let planted =
              [ ("src/Nokori/Select.hs", "module X where\nimport System.Process (proc)\n")
              , ("src/Nokori/Config.hs", "module X where\nimport qualified Network.HTTP.Client as H\n")
              , ("src/Nokori/App.hs", "module X where\nforeign import ccall \"x\" x :: IO ()\n")
              , (httpSeam, seam <> "\nx = HT.newTlsManager\n")
              , (httpSeam, T.replace "H.method = \"GET\"" "H.method = \"POST\"" seam)
              , (httpSeam, seam <> "\nimport System.X509 (getSystemCertificateStore)\n")
              ]
        map (length . violations . pure) planted @?= [1, 1, 1, 1, 2, 2]
    ]
