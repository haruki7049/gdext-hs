{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Code which waits for signals and goes on afterwards, in order, as @await@
-- does in GDScript:
--
-- > startTask self $ do
-- >   animationPlayerPlay player "open" (-1) 1 False
-- >   _ <- await player animationMixerSignalAnimationFinished (\done name -> done name)
-- >   made <- sceneTreeCreateTimer tree 1 True False False
-- >   for_ made $ \timer -> await timer sceneTreeTimerSignalTimeout noArguments
--
-- A task runs at once, up to its first 'await', and 'startTask' returns then. It
-- goes on when the signal is emitted, on the thread which emits it.
--
-- A task belongs to an owner, usually the node which starts it. If the owner or
-- the object whose signal is awaited is freed, or the extension is unloaded,
-- 'await' throws 'TaskCancelled', so that the cleanup of the task, such as of
-- 'Control.Exception.finally', runs. From then on, every 'await' of the task
-- throws it at once. This can happen while an object is being
-- freed or while the extension is unloaded: the cleanup must not touch objects
-- which may be gone. A task which does not catch the exception ends without a
-- report.
--
-- 'await' only works in a task, and not in a function which the engine calls
-- while the task runs, such as a virtual method or a connected function. Using
-- it elsewhere fails when it runs.
module Godot.Task
  ( startTask,
    await,
    noArguments,
    TaskCancelled (..),
  )
where

import Control.Exception (Exception (..), SomeException, catch, throwIO, try)
import Control.Monad (unless, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Word (Word64)
import Foreign.Ptr (nullPtr)
import GHC.Exts (PromptTag#, control0#, newPromptTag#, prompt#)
import GHC.IO (IO (..), unIO)
import Godot.Connections (isClosing)
import Godot.Core
import Godot.Custom (instanceId)
import Godot.Guard (guarded)
import Godot.Interface
import Godot.Signal.Internal
import System.IO.Unsafe (unsafePerformIO)

-- | The task can no longer go on: its owner or the object whose signal it waits
-- for is gone, or the extension is being unloaded.
data TaskCancelled = TaskCancelled
  deriving (Show)

instance Exception TaskCancelled where
  displayException TaskCancelled = "The task has been cancelled"

-- | How far a task has run
data Step
  = Finished
  | -- | It waits. The action arranges for it to go on, given the instance id of
    -- its owner, whether it has been cancelled, and the way to run what follows.
    Waiting (Word64 -> IORef Bool -> (IO Step -> IO ()) -> IO ())

-- | The prompt up to which 'await' takes the rest of a task
data Tag = Tag (PromptTag# Step)

tag :: Tag
tag = unsafePerformIO $ IO $ \s -> case newPromptTag# s of
  (# s', made #) -> (# s', Tag made #)
{-# NOINLINE tag #-}

runStep :: IO Step -> IO Step
runStep (IO action) = case tag of
  Tag t -> IO (prompt# t action)

-- | Leaves the task. The function gets the way to go on with it, with the action
-- which yields the result of this one, and yields how far the task has got.
suspend :: ((IO r -> IO Step) -> IO Step) -> IO r
suspend leave = case tag of
  Tag t ->
    IO $
      control0# t $ \rest ->
        unIO (leave (\(IO outcome) -> runStep (IO (rest outcome))))

-- | Runs the task for the owner, up to its first 'await'.
startTask :: Obj o -> GodotM () -> GodotM ()
startTask owner body = withContext $ \ctx -> do
  ownerId <- instanceId ctx owner
  cancelled <- newIORef False
  let drive step =
        step >>= \case
          Finished -> pure ()
          Waiting arrange -> arrange ownerId cancelled drive
      -- Inside of the prompt, so that the handlers go with the rest of the task
      whole = guarded "task" () (runGodot ctx body `catch` \TaskCancelled -> pure ())
  drive (runStep (Finished <$ whole))

-- | Waits in a task for the signal of the emitter. The function passes on what
-- the task is to get from the arguments of the signal:
--
-- > (score, level) <- await player died (\done score level -> done (score, level))
await :: Obj p -> ObjectSignal p f -> ((r -> GodotM ()) -> f) -> GodotM r
await emitter (ObjectSignal name arguments call _) passing = withContext $ \ctx ->
  suspend $ \resume -> pure . Waiting $ \ownerId cancelled continue -> do
    let goOn outcome = continue (resume outcome)
        cancel = writeIORef cancelled True >> goOn (throwIO TaskCancelled)
    -- A task which has been cancelled once does not wait again, as its owner may
    -- be in the middle of being freed.
    before <- readIORef cancelled
    unloading <- isClosing (connections ctx)
    owner <- objectGetInstanceFromId (interface ctx) ownerId
    if before || unloading || owner == nullPtr
      then cancel
      else do
        -- Whether the connection is up, and whether the task has gone on
        connected <- newIORef False
        resumed <- newIORef False
        let once action = do
              first <- atomicModifyIORef' resumed (\done -> (True, not done))
              when first action
            emitted given = liftIO . once $ do
              passed <- newIORef Nothing
              outcome <- try $ do
                runGodot ctx (call (passing (liftIO . writeIORef passed . Just)) given)
                readIORef passed
              goOn $ case outcome of
                Left (problem :: SomeException) -> throwIO problem
                Right (Just result) -> pure result
                Right Nothing -> throwIO (SignalFailure ("await passed no result on for " ++ name))
            released = do
              up <- readIORef connected
              when up (once cancel)
        attempt <- try (runGodot ctx (connectFunction [OneShot] ownerId name arguments emitter emitted released))
        case attempt of
          Left (problem :: SomeException) -> once (goOn (throwIO problem))
          Right _ -> do
            done <- readIORef resumed
            unless done (writeIORef connected True)

-- | For a signal without arguments:
--
-- > await timer timerSignalTimeout noArguments
noArguments :: (() -> GodotM ()) -> GodotM ()
noArguments done = done ()
