{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings        #-}

-- | The rzk logic core for the browser playground, compiled to WebAssembly
-- with the GHC wasm backend.
--
-- @rzkVersion@ returns the version of the linked Rzk library.
-- @rzkTypecheck@ takes the module source and returns a JSON string
-- @{"status": "ok"|"error", "result": <text>}@.
module Main (main, rzkVersion, rzkTypecheck) where

import           Data.Aeson           (encode, object, (.=))
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text            as T
import qualified Data.Text.Encoding   as T
import           GHC.Wasm.Prim        (JSString (..), fromJSString, toJSString)
import qualified Rzk.Main             as Rzk
import           Rzk.Version          (versionString)

foreign export javascript "rzkVersion"
  rzkVersion :: IO JSString

rzkVersion :: IO JSString
rzkVersion = pure (toJSString versionString)

foreign export javascript "rzkTypecheck"
  rzkTypecheck :: JSString -> IO JSString

rzkTypecheck :: JSString -> IO JSString
rzkTypecheck jsInput = do
  let input = T.pack (fromJSString jsInput)
  checked <- Rzk.typecheckStringSafe input
  let (status, result) = case checked of
        Left err -> ("error" :: T.Text, err)
        Right ok -> ("ok" :: T.Text, ok)
      json = encode (object ["status" .= status, "result" .= result])
  pure (toJSString (T.unpack (T.decodeUtf8 (BL.toStrict json))))

-- | Unused: this is a reactor module (see @-optl-mexec-model=reactor@), so no
-- @main@ is run; JavaScript drives it through the exported function.
main :: IO ()
main = pure ()
