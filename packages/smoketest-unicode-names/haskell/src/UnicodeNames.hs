-- | A node whose method, property, signal and argument are named in Japanese.
-- The script of the scene calls the method, reads and writes the property, and
-- connects to the signal, which the node emits and connects to itself from
-- Haskell.
module UnicodeNames (unicodeNames) where

import Control.Concurrent (forkOS)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (replicateM, replicateM_)
import Data.IORef (readIORef)
import Data.Int (Int64)
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import Godot.Class
import Godot.ClassTags (nodeClass)
import Godot.ClassTypes (Node, NodeTag)
import Godot.Core (Context (names), GodotM, ObjectTag, askContext, liftIO, stringName)
import Godot.Member
import Godot.Signal (ObjectSignal, connect, declare, emit, signal)
import Godot.ValueType
import Godot.Virtuals.N (nodeVirtualReady)

data Jumper = Jumper
  { self :: Node,
    -- | The property 速さ
    speed :: Int64,
    -- | What the function connected from Haskell got, oldest first
    received :: [String]
  }

-- | Emitted by ジャンプ with the height
jumped :: ObjectSignal (ObjectTag (NodeTag ())) (Int64 -> GodotM ())
jumped = signal "跳んだ" (arg "高さ" int noMore)

unicodeNames :: ClassSpec Jumper
unicodeNames =
  ClassSpec
    { thisClass = extensionClass "UnicodeNames" nodeClass id,
      lifecycle =
        AtCreationWith
          [property "速さ" int speed (\v s -> s {speed = v})]
          (\o -> pure (Jumper o 3 [])),
      virtuals = [virtual nodeVirtualReady ready],
      methods =
        [ method "received" (returns string) (fmap (intercalate "|" . received) . getState),
          -- Text with a NUL in the middle, which a String of the engine cannot hold
          method "make_nul" (returns string) (\_ -> pure "a\0b"),
          -- Text with a lone surrogate, which cannot be encoded as UTF-8
          method "make_lone" (returns string) (\_ -> pure "a\xD800z"),
          -- The code points of the text which Haskell got
          method "codes" (arg "text" string $ returns string) (\_ text -> pure (show (map fromEnum text))),
          -- Asks for the same new names from several threads at once, and counts
          -- the names for which a thread got another pointer than the one which
          -- stays cached
          method "race_names" (returns int) $ \_ -> do
            ctx <- askContext
            liftIO $ do
              let keys = ["race-" ++ show k | k <- [0 .. 1999 :: Int]]
              start <- newEmptyMVar
              done <- replicateM 8 $ do
                finished <- newEmptyMVar
                _ <- forkOS $ do
                  takeMVar start
                  mapM (stringName ctx) keys >>= putMVar finished
                pure finished
              replicateM_ 8 (putMVar start ())
              got <- mapM takeMVar done
              cached <- readIORef (names ctx)
              pure . fromIntegral . length $
                [ () | (key, i) <- zip keys [0 ..], any (\pointers -> pointers !! i /= cached Map.! key) got
                ],
          -- Returns twice the height times the speed, and emits 跳んだ
          method "ジャンプ" (arg "高さ" int $ returns int) $ \ref height -> do
            s <- getState ref
            emit (self s) jumped height
            pure (2 * height * speed s)
        ],
      signals = [declare jumped]
    }
  where
    ready ref = do
      s <- getState ref
      _ <- connect (self s) jumped (self s) $ \height ->
        modifyState ref (\t -> t {received = received t ++ ["跳んだ " ++ show height]})
      pure ()
