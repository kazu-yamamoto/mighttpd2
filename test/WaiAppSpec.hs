{-# LANGUAGE OverloadedStrings #-}

module WaiAppSpec where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (bracket)
import Control.Monad (forever, void)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS
import qualified Network.HTTP.Client as H
import Network.HTTP.Types (Status, statusCode)
import qualified Network.Socket as S
import qualified Network.Socket.ByteString as S
import Network.Wai.Application.Classic hiding ((</>))
import Network.Wai.Handler.Warp (testWithApplication)
import System.Directory
import System.FilePath ((</>))
import Test.Hspec

import Program.Mighty
import WaiApp

spec :: Spec
spec = do
    describe "isHiddenPath" $ do
        it "detects segments starting with a dot" $ do
            isHiddenPath "/foo/bar.html" `shouldBe` False
            isHiddenPath "/a.d/b" `shouldBe` False
            isHiddenPath "/.git/config" `shouldBe` True
            isHiddenPath "/foo/.htaccess" `shouldBe` True
            isHiddenPath "/foo/../bar" `shouldBe` True
        it "splits segments by backslash too" $
            isHiddenPath "/foo\\.git\\config" `shouldBe` True
        it "allows /.well-known/ but not hidden segments under it" $ do
            isHiddenPath "/.well-known/acme-challenge/x" `shouldBe` False
            isHiddenPath "/.well-known/.git/x" `shouldBe` True
            isHiddenPath "/foo/.well-known/x" `shouldBe` True

    describe "getBlock" $ do
        it "finds the block of the domain or the wildcard" $ do
            getBlock "localhost" db `shouldBe` Just [fileRoute]
            getBlock "example.org" db `shouldBe` Just [cgiRoute]
            getBlock "example.org" (take 1 db) `shouldBe` Nothing

    describe "getRoute" $ do
        let routes = [cgiRoute, fileRoute]
        it "finds the route whose source is a prefix" $ do
            getRoute "/cgi-bin/foo" routes `shouldBe` Found cgiRoute
            getRoute "/index.html" routes `shouldBe` Found fileRoute
        it "redirects to the mount point" $
            getRoute "/cgi-bin" routes `shouldBe` Redirect
        it "fails if no route matches" $
            getRoute "/foo" [cgiRoute] `shouldBe` Fail

    describe "fileCgiApp" $ around withSite $ do
        it "matches the domain case-insensitively" $ \site -> do
            get site "localhost" "/" `shouldReturn` 200
            get site "LOCALHOST" "/" `shouldReturn` 200
            get site "localhost." "/" `shouldReturn` 200
            get site "LocalHost:8080" "/" `shouldReturn` 200
        it "returns 412 for an unknown domain" $ \site ->
            get site "example.org" "/" `shouldReturn` 412
        it "rejects hidden files even if encoded" $ \site -> do
            get site "localhost" "/.git/config" `shouldReturn` 400
            get site "localhost" "/%2egit/config" `shouldReturn` 400
            get site "localhost" "/%5c.git/config" `shouldReturn` 400
        it "allows /.well-known/" $ \site ->
            get site "localhost" "/.well-known/acme/x" `shouldReturn` 200


    describe "revProxyApp" $ around withProxy $ do
        it "sends POST even if the upstream closed the last connection" $ \site -> do
            post site "foo" `shouldReturn` (200, "3")
            threadDelay 100000
            post site "foobar" `shouldReturn` (200, "6")
        it "sends POST after GET" $ \site -> do
            get site "localhost" "/" `shouldReturn` 200
            threadDelay 100000
            post site "foo" `shouldReturn` (200, "3")

----------------------------------------------------------------

fileRoute, cgiRoute :: Route
fileRoute = RouteFile "/" "/var/www/"
cgiRoute = RouteCGI "/cgi-bin/" "/var/cgi-bin/"

db :: RouteDB
db = [Block ["localhost"] [fileRoute], Block ["*"] [cgiRoute]]

-- | The port of 'fileCgiApp' and a manager shared by requests.
type Site = (Int, H.Manager)

-- | Running 'fileCgiApp' on a temporary document root.
withSite :: (Site -> IO ()) -> IO ()
withSite body = do
    tmp <- getTemporaryDirectory
    let root = tmp </> "mighty-waiapp-spec"
    bracket (mkSite root) removeDirectoryRecursive $ \_ -> do
        rdr <- newRouteDBRef [Block ["localhost"] [RouteFile "/" (fromString (root ++ "/"))]]
        mgr <- H.newManager H.defaultManagerSettings
        let cspec = ClassicAppSpec "Test" "/nonexistent/"
            filespec = FileAppSpec "index.html" (".html" `isSuffixOf`)
            cgispec = CgiAppSpec "index.cgi"
            app = fileCgiApp cspec filespec cgispec (RevProxyAppSpec mgr) (RevProxyAppSpec mgr) rdr
        testWithApplication (return app) $ \port -> body (port, mgr)
  where
    mkSite root = do
        removePathForcibly root
        createDirectoryIfMissing True $ root </> ".git"
        createDirectoryIfMissing True $ root </> ".well-known" </> "acme"
        writeFile (root </> "index.html") "top\n"
        writeFile (root </> ".git" </> "config") "secret\n"
        writeFile (root </> ".well-known" </> "acme" </> "x") "token\n"
        return root

-- | Sending GET with the Host header and the raw path.
get :: Site -> ByteString -> ByteString -> IO Int
get (port, mgr) host path = do
    req <- H.parseRequest $ "http://127.0.0.1:" ++ show port
    let req' = req{H.path = path, H.requestHeaders = [("Host", host)]}
    statusCode' . H.responseStatus <$> H.httpLbs req' mgr
  where
    statusCode' :: Status -> Int
    statusCode' = statusCode

-- | Running 'fileCgiApp' as a reverse proxy for 'withUpstream'.
withProxy :: (Site -> IO ()) -> IO ()
withProxy body = withUpstream $ \uport -> do
    rdr <- newRouteDBRef [Block ["localhost"] [RouteRevProxy "/" "/" "127.0.0.1" (fromIntegral uport)]]
    mgr <- H.newManager H.defaultManagerSettings
    fresh <- H.newManager H.defaultManagerSettings{H.managerIdleConnectionCount = 0}
    let cspec = ClassicAppSpec "Test" "/nonexistent/"
        filespec = FileAppSpec "index.html" (const False)
        cgispec = CgiAppSpec "index.cgi"
        app = fileCgiApp cspec filespec cgispec (RevProxyAppSpec mgr) (RevProxyAppSpec fresh) rdr
    testWithApplication (return app) $ \port -> body (port, mgr)

-- | An upstream returning the body length. It closes the connection after
--   one response without "Connection: close".
withUpstream :: (S.PortNumber -> IO ()) -> IO ()
withUpstream body = bracket open S.close $ \s ->
    bracket (forkIO $ forever $ S.accept s >>= void . forkIO . serve . fst) killThread $ \_ ->
        S.socketPort s >>= body
  where
    open = do
        s <- S.socket S.AF_INET S.Stream S.defaultProtocol
        S.bind s $ S.SockAddrInet 0 $ S.tupleToHostAddress (127, 0, 0, 1)
        S.listen s 5
        return s
    serve s = do
        len <- recvRequest s ""
        let ans = BS.pack $ show len
        S.sendAll s $
            BS.concat ["HTTP/1.1 200 OK\r\nContent-Length: ", BS.pack $ show $ BS.length ans, "\r\n\r\n", ans]
        S.close s
    recvRequest s buf = case BS.breakSubstring "\r\n\r\n" buf of
        (hdr, rest)
            | not (BS.null rest)
            , BS.length rest - 4 >= contentLength hdr ->
                return $ contentLength hdr
        _ -> do
            bs <- S.recv s 4096
            if BS.null bs then return (0 :: Int) else recvRequest s (buf <> bs)
    contentLength hdr =
        case [v | l <- BS.lines hdr, Just v <- [BS.stripPrefix "Content-Length: " l]] of
            v : _ | Just (n, _) <- BS.readInt v -> n
            _ -> 0

-- | Sending POST through the proxy.
post :: Site -> ByteString -> IO (Int, ByteString)
post (port, mgr) bdy = do
    req <- H.parseRequest $ "POST http://127.0.0.1:" ++ show port
    let req' = req{H.requestBody = H.RequestBodyBS bdy, H.requestHeaders = [("Host", "localhost")]}
    rsp <- H.httpLbs req' mgr
    return (statusCode (H.responseStatus rsp), BS.toStrict $ H.responseBody rsp)
