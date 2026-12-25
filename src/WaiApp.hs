{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

module WaiApp (
    fileCgiApp,

    -- * For testing
    Perhaps (..),
    isHiddenPath,
    getBlock,
    getRoute,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS
import Network.HTTP.Types (
    badRequest400,
    methodGet,
    methodHead,
    movedPermanently301,
    preconditionFailed412,
    urlDecode,
 )
import Network.Wai (Application, responseLBS)
import Network.Wai.Application.Classic
import Network.Wai.Internal

import Program.Mighty

data Perhaps a = Found a | Redirect | Fail deriving (Eq, Show)

fileCgiApp
    :: ClassicAppSpec
    -> FileAppSpec
    -> CgiAppSpec
    -> RevProxyAppSpec
    -- ^ Reusing connections
    -> RevProxyAppSpec
    -- ^ Not reusing connections
    -> RouteDBRef
    -> Application
fileCgiApp cspec filespec cgispec reusespec freshspec rdr req respond
    | dotFile = do
        let st = badRequest400
        fastResponse respond st defaultHeader "Bad Request\r\n"
    | otherwise = do
        um <- readRouteDBRef rdr
        case mmp um of
            Fail -> do
                let st = preconditionFailed412
                fastResponse respond st defaultHeader "Precondition Failed\r\n"
            Redirect -> do
                let st = movedPermanently301
                    hdr = defaultHeader ++ redirectHeader req
                fastResponse respond st hdr "Moved Permanently\r\n"
            Found (RouteFile src dst) ->
                fileApp cspec filespec (FileRoute src dst) req respond
            Found (RouteRedirect src dst) ->
                redirectApp cspec (RedirectRoute src dst) req respond
            Found (RouteCGI src dst) ->
                cgiApp cspec cgispec (CgiRoute src dst) req respond
            Found (RouteRevProxy src dst dom prt) ->
                revProxyApp
                    cspec
                    (if reusable then reusespec else freshspec)
                    (RevProxyRoute src dst dom (naturalToInt prt))
                    req
                    respond
  where
    host = normalizeDomain $ fst $ hostPort req
    rawpath = rawPathInfo req
    path = urlDecode False rawpath
    dotFile = isHiddenPath path
    mmp um = case getBlock host um of
        Nothing -> Fail
        Just blk -> getRoute path blk
    -- http-client resends a request if a reused connection is stale.
    -- This breaks a consumed body and is not allowed for POST.
    reusable = requestMethod req `elem` [methodGet, methodHead] && noBody
    noBody = case requestBodyLength req of
        KnownLength 0 -> True
        _ -> False
    fastResponse resp st hdr body = resp $ responseLBS st hdr body
    defaultHeader = [("Content-Type", "text/plain")]

-- | Whether the decoded path contains a segment starting with a dot.
--   Segments are split by both slash and backslash so that a backslash
--   cannot bypass this. "/.well-known/" is allowed for ACME.
isHiddenPath :: ByteString -> Bool
isHiddenPath path = any ("." `BS.isPrefixOf`) segs'
  where
    segs = BS.splitWith (\c -> c == '/' || c == '\\') path
    segs' = case segs of
        "" : ".well-known" : rest -> rest
        _ -> segs

getBlock :: ByteString -> RouteDB -> Maybe [Route]
getBlock _ [] = Nothing
getBlock key (Block doms maps : ms)
    | "*" `elem` doms = Just maps
    | key `elem` doms = Just maps
    | otherwise = getBlock key ms

getRoute :: ByteString -> [Route] -> Perhaps Route
getRoute _ [] = Fail
getRoute key (m : ms)
    | src `isPrefixOf` key = Found m
    | src `isMountPointOf` key = Redirect
    | otherwise = getRoute key ms
  where
    src = routeSource m

routeSource :: Route -> Src
routeSource (RouteFile src _) = src
routeSource (RouteRedirect src _) = src
routeSource (RouteCGI src _) = src
routeSource (RouteRevProxy src _ _ _) = src

isPrefixOf :: Path -> ByteString -> Bool
isPrefixOf src key = src `BS.isPrefixOf` key

isMountPointOf :: Path -> ByteString -> Bool
isMountPointOf src key =
    hasTrailingPathSeparator src
        && BS.length src - BS.length key == 1
        && key `BS.isPrefixOf` src
