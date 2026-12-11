module GuardSpec (spec) where

import Control.Exception (bracket, throwIO)
import Godot.Class (guarded)
import System.IO (hGetEncoding, hSetEncoding, mkTextEncoding, stderr)
import Test.Hspec

-- | Runs the action while stderr takes ASCII alone, as with the C locale
withAsciiStderr :: IO a -> IO a
withAsciiStderr action = do
  ascii <- mkTextEncoding "ASCII"
  bracket
    (hGetEncoding stderr <* hSetEncoding stderr ascii)
    (mapM_ (hSetEncoding stderr))
    (const action)

spec :: Spec
spec = describe "guarded" $ do
  it "returns the fallback when the action fails" $
    guarded "a test" (0 :: Int) (throwIO (userError "failed")) `shouldReturn` 0
  it "returns the fallback when the report is not ASCII and stderr takes ASCII alone" $
    withAsciiStderr (guarded "名前" (0 :: Int) (throwIO (userError "失敗した")))
      `shouldReturn` 0
  it "returns the fallback when the message of the exception fails itself" $
    guarded "a test" (0 :: Int) (ioError (userError (error "no message")))
      `shouldReturn` 0
