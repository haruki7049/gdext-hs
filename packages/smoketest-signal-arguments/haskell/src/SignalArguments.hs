-- | A node whose signals take a @float@ and a @String@, and which connects
-- Haskell functions to them, both with 'connect' and with 'await' in a task.
-- The script of the scene emits them with an @int@ and a @StringName@, which the
-- engine converts for the arguments of methods, and reads with @received@ what
-- the functions got.
module SignalArguments (signalProbe) where

import Data.List (intercalate)
import Godot.Class
import Godot.ClassTags (nodeClass)
import Godot.ClassTypes (Node, NodeTag)
import Godot.Core (GodotM, ObjectTag)
import Godot.Member
import Godot.Signal (ObjectSignal, connect, declare, signal)
import Godot.Task (await, startTask)
import Godot.ValueType
import Godot.Virtuals.N (nodeVirtualReady)

data Probe = Probe
  { self :: Node,
    -- | What the functions got, oldest first
    received :: [String]
  }

hit :: ObjectSignal (ObjectTag (NodeTag ())) (Double -> GodotM ())
hit = signal "hit" (arg "amount" double noMore)

said :: ObjectSignal (ObjectTag (NodeTag ())) (String -> GodotM ())
said = signal "said" (arg "text" string noMore)

note :: Ref Probe -> String -> GodotM ()
note ref x = modifyState ref (\s -> s {received = received s ++ [x]})

signalProbe :: ClassSpec Probe
signalProbe =
  ClassSpec
    { thisClass = extensionClass "SignalProbe" nodeClass id,
      lifecycle = AtCreation (\o -> pure (Probe o [])),
      virtuals = [virtual nodeVirtualReady ready],
      methods =
        [ method "received" (returns string) (fmap (intercalate "|" . received) . getState),
          -- Waits in a task for the next emission of hit
          method "await_hit" noMore $ \ref -> do
            s <- getState ref
            startTask (self s) $ do
              x <- await (self s) hit (\done x -> done x)
              note ref ("awaited hit " ++ show x)
        ],
      signals = [declare hit, declare said]
    }
  where
    ready ref = do
      s <- getState ref
      _ <- connect (self s) hit (self s) (\x -> note ref ("hit " ++ show x))
      _ <- connect (self s) said (self s) (\x -> note ref ("said " ++ x))
      pure ()
