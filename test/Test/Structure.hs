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
processModules = ["System.Process", "System.Posix.Process", "System.Posix.Signals", "System.Cmd", "Data.Streaming.Process"]

-- | Modules that reach processes among others, named exactly (their
-- submodules are not prefixes of each other): the System.Posix umbrella
-- re-exports forkProcess and executeFile.
processUmbrellas :: [Text]
processUmbrellas = ["System.Posix"]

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

-- | Paths of the admin APIs that change or decide something: no product
-- file names them.
writePaths :: [Text]
writePaths = ["spend_limit_increase_requests", "/approve", "/deny", "spend_limits/{", "/v1/organizations/spend_limits\""]

-- | In the HTTP seam, these modules may be imported only with an explicit
-- list drawn from these names: whatever builds a connection context or a
-- manager by itself (and could load the library's default trust store)
-- stays out.
allowedImports :: [(Text, [Text])]
allowedImports =
  [ ("Network.HTTP.Client.TLS", ["mkManagerSettingsContext"])
  , ("Network.Connection", ["TLSSettings(TLSSettings)"])
  , ("Network.Connection.Internal", ["ConnectionContext(ConnectionContext)"])
  , ("Network.TLS", ["ClientParams(..)", "Shared(..)", "defaultParamsClient", "defaultShared", "defaultSupported"])
  , ( "Network.HTTP.Client"
    , [ "HttpException(..)", "HttpExceptionContent(..)", "ManagerSettings(managerResponseTimeout)", "Request(..)"
      , "Response(..)", "brRead", "defaultManagerSettings", "defaultRequest", "managerSetProxy", "newManager"
      , "noProxy", "responseTimeoutMicro", "withResponse"
      ]
    )
  , ("Data.X509.CertificateStore", ["CertificateStore", "listCertificates", "readCertificateStore"])
  ]

-- | Import declarations: module name and the items of its explicit list
-- (Nothing when the whole module is imported), whitespace removed.
importDecls :: Text -> [(Text, Maybe [Text])]
importDecls txt = map parse (collect (T.lines txt))
  where
    -- an import declaration continues on the following indented lines
    collect [] = []
    collect (l : rest)
      | "import " `T.isPrefixOf` l =
          let (more, rest') = span indented rest
          in T.unwords (l : more) : collect rest'
      | otherwise = collect rest
    indented l = not (T.null l) && T.head l == ' '
    parse decl =
      let body = T.strip (T.drop 7 (T.stripStart decl))
          ws = T.words body
          name = case dropWhile (== "qualified") ws of
            (m : _) -> T.takeWhile (/= '(') m
            [] -> ""
          listText = T.dropWhile (/= '(') (snd (T.breakOn name body))
      in (name, if T.null listText then Nothing else Just (items (T.filter (/= ' ') listText)))
    -- split the outer list at depth-1 commas
    items t =
      let inner = T.dropEnd 1 (T.drop 1 t)
          go acc cur d s' = case T.uncons s' of
            Nothing -> reverse (if T.null cur then acc else cur : acc)
            Just (c, r)
              | c == ',' && d == 0 -> go (cur : acc) "" d r
              | c == '(' -> go acc (T.snoc cur c) (d + 1) r
              | c == ')' -> go acc (T.snoc cur c) (d - 1) r
              | otherwise -> go acc (T.snoc cur c) d r
      in filter (not . T.null) (go [] "" (0 :: Int) inner)

-- | Every violation in the given files (path, contents).
violations :: [(FilePath, Text)] -> [String]
violations files = concatMap check files
  where
    check (path, txt) =
      allowlist path txt
        <> context path txt
        <> plain path txt
    allowlist path txt
      | path /= httpSeam = []
      | otherwise =
          concat
            [ case items of
                Nothing -> [path <> ": imports all of " <> T.unpack m]
                Just is -> [path <> ": imports " <> T.unpack i <> " from " <> T.unpack m | i <- is, i `notElem` allowed]
            | (m, items) <- importDecls txt
            , Just allowed <- [lookup m allowedImports]
            ]
    -- the one place that builds TLS manager settings passes the seam's own context
    context path txt =
      [ path <> ": mkManagerSettingsContext without the seam's own context"
      | l <- T.lines txt
      , not ("import " `T.isPrefixOf` T.stripStart l)
      , (_, after) <- [T.breakOn "mkManagerSettingsContext" l]
      , not (T.null after)
      , not ("mkManagerSettingsContext (Just (ConnectionContext " `T.isPrefixOf` after)
      ]
    plain path txt =
      [ path <> ": imports " <> T.unpack m
      | m <- imports txt
      , any (`T.isPrefixOf` m) processModules || m `elem` processUmbrellas
      , path /= processSeam
      ]
        -- only the HTTP seam names the constructor that takes an endpoint
        <> [path <> ": names newHttpFor" | "newHttpFor" `T.isInfixOf` txt, path /= httpSeam]
        -- directories are created with their mode, never with the umask's
        <> [ path <> ": imports createDirectory from System.Directory"
           | (m, items) <- importDecls txt
           , m == "System.Directory"
           , maybe True ("createDirectory" `elem`) items
           ]
        <> [ path <> ": imports " <> T.unpack m
           | m <- imports txt
           , any (`T.isPrefixOf` m) networkModules
           , path /= httpSeam
           ]
        <> [path <> ": foreign import" | "foreign import" `T.isInfixOf` txt, path /= processSeam]
        <> [path <> ": names " <> T.unpack f | f <- forbidden, f `T.isInfixOf` txt]
        <> [path <> ": names the admin path " <> T.unpack w | w <- writePaths, w `T.isInfixOf` txt]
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
        paths <- (<>) <$> sourceFiles "src" <*> sourceFiles "app"
        assertBool "the source tree was found" (processSeam `elem` paths && httpSeam `elem` paths && "app/Main.hs" `elem` paths && length paths >= 15)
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
    , testCase "process libraries in app/, System.Cmd, the System.Posix umbrella, newHttpFor and createDirectory are found (control)" $ do
        let planted =
              [ ("app/Main.hs", "module Main where\nimport System.Process (proc)\n")
              , ("src/Nokori/Select.hs", "module X where\nimport System.Cmd (system)\n")
              , ("src/Nokori/Select.hs", "module X where\nimport System.Posix (forkProcess, executeFile)\n")
              , ("src/Nokori/Wiring.hs", "module X where\nx = newHttpFor\n")
              , ("src/Nokori/Cache.hs", "module X where\nimport System.Directory (createDirectory, removeFile)\n")
              , ("src/Nokori/Cache.hs", "module X where\nimport System.Directory\n")
              , -- a submodule of the umbrella that does not reach processes (control)
                ("src/Nokori/Cache.hs", "module X where\nimport System.Posix.Files (fileMode)\n")
              , -- admin paths that change or decide something
                ("src/Nokori/Provider/ClaudeAdmin.hs", "module X where\nx = \"/v1/organizations/spend_limit_increase_requests\"\n")
              , ("src/Nokori/Provider/ClaudeAdmin.hs", "module X where\nx = \"/v1/organizations/spend_limits\"\n")
              , -- the read path itself is allowed (control)
                ("src/Nokori/Provider/ClaudeAdmin.hs", "module X where\nx = \"/v1/organizations/spend_limits/effective\"\n")
              , ("src/Nokori/Provider/ClaudeAdmin.hs", "module X where\nx = \"/v1/organizations/spend_limit_increase_requests/r1/approve\"\n")
              , ("src/Nokori/Provider/ClaudeAdmin.hs", "module X where\nx = \"/deny\"\n")
              , ("src/Nokori/Provider/ClaudeAdmin.hs", "module X where\nx = \"/v1/organizations/spend_limits/{spend_limit_id}\"\n")
              ]
        map (length . violations . pure) planted @?= [1, 1, 1, 1, 1, 1, 0, 1, 1, 0, 2, 1, 1]
    , testCase "the HTTP seam's import allowlist and context rule find planted violations (control)" $ do
        seam <- TIO.readFile httpSeam
        let planted =
              [ -- a manager settings call that builds its own context
                T.replace "HT.mkManagerSettingsContext (Just (ConnectionContext s))" "HT.mkManagerSettingsContext Nothing" seam
              , -- an extra name in the allowed list
                T.replace "as HT (mkManagerSettingsContext)" "as HT (mkManagerSettingsContext, newTlsManagerWith)" seam
              , -- a whole-module import
                T.replace "as HT (mkManagerSettingsContext)" "as HT" seam
              , -- the global manager
                T.replace "  , withResponse\n  )" "  , withResponse\n  , getGlobalManager\n  )" seam
              ]
        mapM_ (\p -> assertBool "planted change applied" (p /= seam)) planted
        let expected =
              [ httpSeam <> ": mkManagerSettingsContext without the seam's own context"
              , httpSeam <> ": imports newTlsManagerWith from Network.HTTP.Client.TLS"
              , httpSeam <> ": imports all of Network.HTTP.Client.TLS"
              , httpSeam <> ": imports getGlobalManager from Network.HTTP.Client"
              ]
            found = map (\p -> violations [(httpSeam, p)]) planted
        mapM_ (\(want, got) -> assertBool (want <> " in " <> show got) (want `elem` got)) (zip expected found)
    ]
