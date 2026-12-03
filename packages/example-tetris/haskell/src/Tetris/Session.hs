-- | Everything about a running @Tetris@ node which changes, as one value, and
-- how a frame and an event change it. The node keeps the value, and does what it
-- says to the engine.
module Tetris.Session
  ( Session (..),
    SmokeLog (..),
    newSession,
    startFrame,
    advanceFrame,
    onEvent,
    takeTexts,
    verdict,
  )
where

import Data.Word (Word64)
import Tetris.Control
import Tetris.Game
import Tetris.Input (Raw)
import Tetris.Smoke (lastFrame, script)
import Tetris.View

data Session = Session
  { game :: Game,
    control :: Control,
    -- | The texts which the labels show
    shownTexts :: [String],
    -- | What the smoke test notes, while it runs
    smokeLog :: Maybe SmokeLog
  }

-- | What the smoke test has seen so far.
data SmokeLog = SmokeLog
  { -- | The number of frames which have begun
    frame :: Int,
    -- | The events which have reached the node
    received :: Int,
    sawGameOver :: Bool,
    -- | Whether a new game was played after one was over
    sawRestart :: Bool
  }
  deriving (Eq, Show)

-- | The start of a game with the seed of its bag, with or without the smoke test.
newSession :: Bool -> Word64 -> Session
newSession testing seed =
  Session (newGame seed) newControl [] (if testing then Just (SmokeLog 0 0 False False) else Nothing)

-- | Begins a frame: returns the events which the smoke test sends in it.
startFrame :: Session -> (Session, [Raw])
startFrame session = case smokeLog session of
  Nothing -> (session, [])
  Just log' ->
    ( session {smokeLog = Just log' {frame = frame log' + 1}},
      [raw | (at, raw) <- script, at == frame log']
    )

-- | Passes the time of a frame, in seconds.
advanceFrame :: Double -> Session -> Session
advanceFrame delta session = observe session {game = game', control = control'}
  where
    -- A long frame, such as the first one, must not make the pieces jump.
    dt = min 0.1 delta
    (control', effects) = advance dt (control session)
    game' = update dt (foldl (flip apply) (game session) effects)

-- | An event of the keyboard or of the gamepad.
onEvent :: Raw -> Session -> Session
onEvent raw session =
  session
    { game = foldl (flip apply) (game session) effects,
      control = control',
      smokeLog = fmap (\log' -> log' {received = received log' + 1}) (smokeLog session)
    }
  where
    (control', effects) = handle raw (control session)

-- | Notes what happened in the game, for the verdict of the smoke test.
observe :: Session -> Session
observe session = session {smokeLog = note <$> smokeLog session}
  where
    now = phase (game session)
    note log' =
      let over = sawGameOver log' || now == GameOver
       in log' {sawGameOver = over, sawRestart = sawRestart log' || (over && now == Playing)}

-- | The texts of the labels, if they have changed since the last call.
takeTexts :: Session -> (Session, Maybe [String])
takeTexts session
  | texts == shownTexts session = (session, Nothing)
  | otherwise = (session {shownTexts = texts}, Just texts)
  where
    texts = map labelText (labels (game session))

-- | In the last frame of the smoke test: a summary, and the checks with their
-- results.
verdict :: Session -> Maybe (String, [(String, Bool)])
verdict session = case smokeLog session of
  Just log' | frame log' == lastFrame -> Just (summary log', checks log')
  _ -> Nothing
  where
    expected = length script
    summary log' = "Events: " ++ show (received log') ++ "/" ++ show expected ++ ", score " ++ show (score (game session))
    checks log' =
      [ ("every event reached _input", received log' == expected),
        ("the game was over", sawGameOver log'),
        ("a new game was started", sawRestart log'),
        ("the new game scored its hard drop", score (game session) > 0)
      ]
