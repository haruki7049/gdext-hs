-- | A node whose method, property, signal and argument are named in Japanese.
-- The script of the scene calls the method, reads and writes the property, and
-- connects to the signal, which the node emits and connects to itself from
-- Haskell.
module UnicodeNames (unicodeNames) where

import Data.Int (Int64)
import Data.List (intercalate)
import Godot.Class
import Godot.ClassTags (nodeClass)
import Godot.ClassTypes (Node, NodeTag)
import Godot.Core (GodotM, ObjectTag)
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
          -- The code points of the text which Haskell got
          method "codes" (arg "text" string $ returns string) (\_ text -> pure (show (map fromEnum text))),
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
