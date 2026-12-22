{-# LANGUAGE OverloadedStrings #-}
module Http
  ( Manager
  , getManager
  , toUrl
  -- fetch
  , get
  , post
  , getRedirectTarget
  , Header
  , accept
  , Error(..)
  -- archives
  , Sha
  , shaToChars
  , getArchive
  , writePackage
  , isDamagedPackage
  -- upload
  , upload
  , filePart
  , jsonPart
  , stringPart
  , postBody -- @LAMDERA
  )
  where


import Prelude hiding (zip)
import qualified Codec.Archive.Zip as Zip
import Control.Exception (SomeException, handle)
import qualified Data.Binary as Binary
import qualified Data.Binary.Get as Binary
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Char8 as BS
import qualified Data.Digest.Pure.SHA as SHA
import qualified Data.String as String
import qualified Data.List as List
import Network.HTTP (urlEncodeVars)
import Network.HTTP.Client hiding (path)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Header (Header, hAccept, hAcceptEncoding, hLocation, hUserAgent)
import Network.HTTP.Types.Method (Method, methodGet, methodHead, methodPost)
import qualified Network.HTTP.Client as Multi (RequestBody(RequestBodyLBS))
import qualified Network.HTTP.Client.MultipartFormData as Multi
import qualified System.Directory as Dir
import qualified System.FilePath as FP
import System.FilePath ((</>))

import qualified Json.Encode as Encode
import qualified Elm.Version as V


import Lamdera
import qualified Lamdera.Relative
import qualified Data.Text as T

-- MANAGER


getManager :: IO Manager
getManager =
  newManager tlsManagerSettings



-- URL


toUrl :: String -> [(String,String)] -> String
toUrl url params =
  case params of
    []  -> url
    _:_ -> url ++ "?" ++ urlEncodeVars params



-- FETCH


get :: Manager -> String -> [Header] -> (Error -> e) -> (BS.ByteString -> IO (Either e a)) -> IO (Either e a)
get =
  fetch methodGet


post :: Manager -> String -> [Header] -> (Error -> e) -> (BS.ByteString -> IO (Either e a)) -> IO (Either e a)
post =
  fetch methodPost


-- lamdera: ask where a URL redirects to, without downloading the body. Used to tell
-- people where a renamed GitHub repo actually lives now, so a failed package download
-- can point at the new location instead of just saying "something moved".
--
-- Deliberately total: any failure at all (offline, DNS, timeout, weird proxy) comes
-- back as Nothing so the caller just falls back to a less specific message. This only
-- ever runs on a path that has already failed.
getRedirectTarget :: Manager -> String -> IO (Maybe String)
getRedirectTarget manager url =
  handle ignoreRedirectProbeFailure $
  do  req0 <- parseRequest url
      let req1 =
            req0
              { method = methodHead
              , requestHeaders = addDefaultHeaders []
              , redirectCount = 0
              , checkResponse = \_ _ -> return ()
              }
      withResponse req1 manager $ \response ->
        return $ fmap BS.unpack $ lookup hLocation (responseHeaders response)


ignoreRedirectProbeFailure :: SomeException -> IO (Maybe String)
ignoreRedirectProbeFailure _ =
  return Nothing


fetch :: Method -> Manager -> String -> [Header] -> (Error -> e) -> (BS.ByteString -> IO (Either e a)) -> IO (Either e a)
fetch methodVerb manager url headers onError onSuccess =
  handle (handleSomeException url onError) $
  handle (handleHttpException url onError) $
  do  req0 <- parseUrlThrow url
      let req1 =
            req0
              { method = methodVerb
              , requestHeaders = addDefaultHeaders headers
              }
      -- debug_ $ "HTTP:" <> BS.unpack methodVerb <> " " <> url -- @LAMDERA
      withResponse req1 manager $ \response ->
        do  chunks <- brConsume (responseBody response)
            onSuccess (debugNote "-->" $ BS.concat chunks)


postBody :: Manager -> String -> [Header] -> Encode.Value -> (Error -> e) -> (BS.ByteString -> IO (Either e a)) -> IO (Either e a)
postBody manager url headers request onError onSuccess =
  handle (handleSomeException url onError) $
  handle (handleHttpException url onError) $
  do  req0 <- parseUrlThrow url
      let req1 =
            req0
              { method = methodPost
              , requestBody = RequestBodyLBS $ B.toLazyByteString $ Encode.encodeUgly request
              , requestHeaders = addDefaultHeaders headers
              }
      -- debug_ $ "HTTP:POST " <> url -- @LAMDERA
      withResponse req1 manager $ \response ->
        do  chunks <- brConsume (responseBody response)
            onSuccess (debugPass "-->" (BS.concat chunks) (BS.concat chunks))


addDefaultHeaders :: [Header] -> [Header]
addDefaultHeaders headers =
  (hUserAgent, userAgent) : (hAcceptEncoding, "gzip") : headers


{-# NOINLINE userAgent #-}
userAgent :: BS.ByteString
userAgent =
  BS.pack ("elm/" ++ V.toChars V.compiler)


accept :: BS.ByteString -> Header
accept mime =
  (hAccept, mime)



-- EXCEPTIONS


data Error
  = BadUrl String String
  | BadHttp String HttpExceptionContent
  | BadMystery String SomeException


handleHttpException :: String -> (Error -> e) -> HttpException -> IO (Either e a)
handleHttpException url onError httpException =
  case httpException of
    InvalidUrlException _ reason ->
      return (Left (onError (BadUrl url reason)))

    HttpExceptionRequest _ content ->
      return (Left (onError (BadHttp url content)))


handleSomeException :: String -> (Error -> e) -> SomeException -> IO (Either e a)
handleSomeException url onError exception =
  return (Left (onError (BadMystery url exception)))



-- SHA


type Sha = SHA.Digest SHA.SHA1State


shaToChars :: Sha -> String
shaToChars =
  SHA.showDigest



-- FETCH ARCHIVE


getArchive
  :: Manager
  -> String
  -> (Error -> e)
  -> e
  -> ((Sha, Zip.Archive) -> IO (Either e a))
  -> IO (Either e a)
getArchive manager url onError err onSuccess =
  Lamdera.alternativeImplementation (lamderaGetArchive manager url onError err onSuccess) $
  handle (handleSomeException url onError) $
  handle (handleHttpException url onError) $
  do  req0 <- parseUrlThrow url
      let req1 =
            req0
              { method = methodGet
              , requestHeaders = addDefaultHeaders []
              }
      withResponse req1 manager $ \response ->
        do  result <- readArchive (responseBody response)
            case result of
              Nothing -> return (Left err)
              Just shaAndArchive -> onSuccess shaAndArchive


readArchive :: BodyReader -> IO (Maybe (Sha, Zip.Archive))
readArchive body =
  readArchiveHelp body $
    AS 0 SHA.sha1Incremental (Binary.runGetIncremental Binary.get)


data ArchiveState =
  AS
    { _len :: !Int
    , _sha :: !(Binary.Decoder SHA.SHA1State)
    , _zip :: !(Binary.Decoder Zip.Archive)
    }


readArchiveHelp :: BodyReader -> ArchiveState -> IO (Maybe (Sha, Zip.Archive))
readArchiveHelp body (AS len sha zip) =
  case zip of
    Binary.Fail _ _ _ ->
      return Nothing

    Binary.Partial k ->
      do  chunk <- brRead body
          readArchiveHelp body $
            AS
              { _len = len + BS.length chunk
              , _sha = Binary.pushChunk sha chunk
              , _zip = k (if BS.null chunk then Nothing else Just chunk)
              }

    Binary.Done _ _ archive ->
      return $ Just ( SHA.completeSha1Incremental sha len, archive )



-- WRITE PACKAGE


writePackage :: FilePath -> Zip.Archive -> IO ()
writePackage destination archive =
  case Zip.zEntries archive of
    [] ->
      return ()

    entry:entries ->
      -- @LAMDERA src/ is unpacked under another name and renamed when it is complete.
      -- Elm.Details.verifyDep takes a src/ that exists as a complete package, so a
      -- download cut short (Ctrl-C, a full disk, `lamdera reset` deleting ELM_HOME
      -- meanwhile) would otherwise be PROBLEM BUILDING DEPENDENCIES on every build after.
      do  let root = length (Zip.eRelativePath entry)
              partial = destination </> "src.partial"
              src = destination </> "src"
          Dir.removePathForcibly partial
          mapM_ (writeEntry destination root) entries
          hasSrc <- Dir.doesDirectoryExist partial
          if hasSrc
            then do
              Dir.removePathForcibly src
              Dir.renameDirectory partial src
            else return ()


writeEntry :: FilePath -> Int -> Zip.Entry -> IO ()
writeEntry destination root entry =
  let
    path = drop root (Zip.eRelativePath entry)
    -- @LAMDERA see writePackage
    target =
      if List.isPrefixOf "src/" path
        then destination </> "src.partial" </> drop 4 path
        else destination </> path
  in
  if List.isPrefixOf "src/" path && last path == '/'
  then Dir.createDirectoryIfMissing True target
  else
    if isPackageFile path
    then LBS.writeFile target (Zip.fromEntry entry)
    else return ()


isPackageFile :: FilePath -> Bool
isPackageFile path =
  List.isPrefixOf "src/" path && (FP.isExtensionOf "elm" path || List.isPrefixOf "src/Elm/Kernel/" path && FP.isExtensionOf "js" path)
  || path == "LICENSE"
  || path == "README.md"
  || path == "elm.json"


{- @LAMDERA Whether files of the archive are missing from an unpacked package, or are
there in part: cut short, or with NUL bytes where a crash lost the contents.

A file that merely differs is not damage: someone edited it, and it is not ours to undo.
-}
isDamagedPackage :: FilePath -> Zip.Archive -> IO Bool
isDamagedPackage destination archive =
  case Zip.zEntries archive of
    [] ->
      return False

    entry:entries ->
      let
        root = length (Zip.eRelativePath entry)

        anyDamaged files =
          case files of
            [] -> return False
            file:rest ->
              do  damaged <- isDamaged file
                  if damaged then return True else anyDamaged rest

        isDamaged (path, expected) =
          do  exists <- Dir.doesFileExist (destination </> path)
              if not exists
                then return True
                else
                  do  actual <- BS.readFile (destination </> path)
                      return $ actual /= expected && (BS.isPrefixOf actual expected || BS.elem '\0' actual)
      in
      anyDamaged
        [ (path, LBS.toStrict (Zip.fromEntry e))
        | e <- entries
        , let path = drop root (Zip.eRelativePath e)
        , isPackageFile path
        ]



-- UPLOAD


upload :: Manager -> String -> [Multi.Part] -> IO (Either Error ())
upload manager url parts =
  handle (handleSomeException url id) $
  handle (handleHttpException url id) $
  do  req0 <- parseUrlThrow url
      req1 <-
        Multi.formDataBody parts $
          req0
            { method = methodPost
            , requestHeaders = addDefaultHeaders []
            , responseTimeout = responseTimeoutNone
            }
      withResponse req1 manager $ \_ ->
        return (Right ())


filePart :: String -> FilePath -> Multi.Part
filePart name filePath =
  Multi.partFileSource (String.fromString name) filePath


jsonPart :: String -> FilePath -> Encode.Value -> Multi.Part
jsonPart name filePath value =
  let
    body =
      Multi.RequestBodyLBS $ B.toLazyByteString $ Encode.encodeUgly value
  in
  Multi.partFileRequestBody (String.fromString name) filePath body


stringPart :: String -> String -> Multi.Part
stringPart name string =
  Multi.partBS (String.fromString name) (BS.pack string)


-- @LAMDERA

{- Alternative implementation extended with support for local source overrides
to packages, which is helpful when doing local development of lamdera/core &
lamdera/codecs but wanting to test with existing projects without publishing

Enabled by adding `LOVR=~/lamdera/overrides` to CLI calls or via setEnv in tests

-}
lamderaGetArchive
  :: Manager
  -> String
  -> (Error -> e)
  -> e
  -> ((Sha, Zip.Archive) -> IO (Either e a))
  -> IO (Either e a)
lamderaGetArchive manager url onError err onSuccess =
  handle (handleSomeException url onError) $
  handle (handleHttpException url onError) $
  do  req0 <- parseUrlThrow url
      let req1 =
            req0
              { method = methodGet
              , requestHeaders = addDefaultHeaders []
              }

      isDebug <- Lamdera.isDebug
      pkgsPath <- Lamdera.getLamderaPkgPath
      let
        (package, version) =
          if stringContains "static.lamdera.com" url then
            url
              & T.pack
              & T.replace "https://static.lamdera.com/r/" ""
              & T.splitOn "/"
              & (\x ->
                  case x of
                    author:package:zippath:_ ->
                      ( "lamdera/" <> T.unpack package
                      , zippath
                          & T.replace ".zip" ""
                          & T.replace "pack-" ""
                          & T.unpack
                      )
                    _ ->
                      error $ "unexpected URL parts: " <> show x
              )
          else
            url
              & T.pack
              & T.replace "https://github.com/" ""
              & T.splitOn "/zipball/"
              & (\x ->
                  case x of
                    package:version:_ ->
                      (T.unpack package, version & T.replace "/" "" & T.unpack)
                    _ ->
                      error $ "unexpected URL parts: " <> show x
              )

        packageZip = concat [pkgsPath & withDefault "<no-packages-path-override-set>", "/packages/", package, "/pack-", version, ".zip"]
        packageZipBare = concat [pkgsPath & withDefault "<no-packages-path-override-set>", "/packages/", package, "/pack.zip"]
        -- packageRoot = concat [pkgsPath & withDefault "<no-packages-path-override-set>", "/packages/", package, "/", version]

      zipPath <- do
        overrideZipM <- Lamdera.Relative.findFile packageZip
        case overrideZipM of
          Just overrideZip -> pure overrideZip
          Nothing -> do
            -- Backwards compatible support for when pack.zip was used without a version number
            zipBareM <- Lamdera.Relative.findFile packageZipBare
            case zipBareM of
              Just zipBare -> pure zipBare
              Nothing -> pure ""

      -- debug_ $ "🔥: " <> show (package, packageZip, packageRoot, overrideExists, url)

      if (isDebug && zipPath /= "" && stringContains package url)
        then do
          debug_ $ "🔁 Using local package override: " <> zipPath
          zipBs <- bsReadFile zipPath
          onSuccess (SHA.sha1 $ bsToLazy zipBs, Zip.toArchive $ bsToLazy zipBs)

        else do
          debug_ $ "HTTP:GET " <> url

          withResponse req1 manager $ \response ->
            do  result <- readArchive (responseBody response)
                case result of
                  Nothing -> return (Left err)
                  Just shaAndArchive -> onSuccess shaAndArchive
