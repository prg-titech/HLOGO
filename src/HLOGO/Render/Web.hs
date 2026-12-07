{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | WebSocket renderer: broadcasts primitives to browsers as a text-line
-- protocol.
--
-- Protocol (one message per line):
--
-- @
-- LINE x1 y1 x2 y2 #rrggbb
-- TURTLE id x y heading
-- GONE id
-- UNDO n
-- TICK        (frame boundary of parallel streams: everything between two
--              TICKs belongs to one frame, played back to back on screen)
-- CLEAR
-- @
--
-- The server stays resident. On startup it waits for the first client to
-- connect before streaming. A client joining mid-playback receives CLEAR,
-- then an instant replay of everything sent so far, then follows the live
-- stream.
module HLOGO.Render.Web (serve) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (race_)
import Control.Concurrent.STM
  ( atomically
  , check
  , dupTChan
  , modifyTVar'
  , newTChanIO
  , newTVarIO
  , readTChan
  , readTVar
  , writeTChan
  , writeTVar
  )
import Control.Exception
  ( IOException
  , SomeException
  , handle
  , throwIO
  )
import Control.Monad (forM_, forever, when)
import qualified Data.Text as T
import GHC.IO.Exception (IOErrorType (ResourceBusy))
import HLOGO.Compile (Primitive (..))
import HLOGO.DSL (Color (..))
import qualified Network.Socket as S
import qualified Network.WebSockets as WS
import System.Exit (exitFailure)
import System.IO
  ( BufferMode (LineBuffering)
  , hPutStrLn
  , hSetBuffering
  , stderr
  , stdout
  )
import System.IO.Error (ioeGetErrorType)
import Text.Printf (printf)

-- | Start the render server.
--
-- * @port@: listen port (bound to 127.0.0.1)
-- * @delayMicros@: interval between primitives while streaming (0 =
--   instant)
-- * @prims@: the full primitive list to broadcast
serve :: Int -> Int -> [Primitive] -> IO ()
serve port delayMicros prims = do
  -- line buffering: status lines are visible immediately even when stdout
  -- is redirected
  hSetBuffering stdout LineBuffering
  sentVar <- newTVarIO []
  liveChan <- newTChanIO
  startedVar <- newTVarIO False
  -- the gate: playback starts when the first browser client connects
  _ <- forkIO $ do
    atomically $ readTVar startedVar >>= check
    streamAll sentVar liveChan
  handle bindFailed $ do
    -- bind once up front: a taken port must fail before the banner, or
    -- the log would claim a server that does not exist
    S.close =<< WS.makeListenSocket "127.0.0.1" port
    putStrLn ("HLOGO server listening on ws://127.0.0.1:" ++ show port)
    putStrLn "Waiting for a browser… (open index.html; playback starts on connect)"
    WS.runServer "127.0.0.1" port $ \pending ->
      -- a client disconnect (including a half-finished handshake): quietly
      -- end that connection's handler thread; the server keeps running
      handle (\(_e :: SomeException) -> pure ()) $ do
        conn <- WS.acceptRequest pending
        WS.withPingThread conn 30 (pure ()) $ do
          -- one STM transaction: take the backlog, dup the channel, and
          -- open the gate — guaranteeing nothing is lost or duplicated
          -- between replay and live stream
          (backlog, clientChan, firstClient) <- atomically $ do
            backlog <- reverse <$> readTVar sentVar
            clientChan <- dupTChan liveChan
            firstClient <- not <$> readTVar startedVar
            writeTVar startedVar True
            pure (backlog, clientChan, firstClient)
          when firstClient $ putStrLn "Browser connected, playback started."
          WS.sendTextData conn ("CLEAR" :: T.Text)
          mapM_ (WS.sendTextData conn) backlog
          -- the read pump exists only to notice the client leaving: browsers
          -- never send application messages, so receive returns (or throws)
          -- only when the connection closes — then race_ cancels the sender
          race_
            (forever $ atomically (readTChan clientChan) >>= WS.sendTextData conn)
            (forever $ WS.receive conn)
  where
    bindFailed :: IOException -> IO ()
    bindFailed e
      | ioeGetErrorType e == ResourceBusy = do
          hPutStrLn stderr $
            "cannot listen on port "
              ++ show port
              ++ ": already taken — is an old hlogo server still running?"
          exitFailure
      | otherwise = throwIO e

    streamAll sentVar liveChan =
      forM_ prims $ \p -> do
        let msg = renderPrimitive p
        atomically $ do
          writeTChan liveChan msg
          modifyTVar' sentVar (msg :)
        case p of
          -- parallel streams (with TICK): pause one beat at frame
          -- boundaries; all of a frame's primitives are sent back to back —
          -- the browser receives them in the same event-loop turn and
          -- composites them on one screen
          Tick -> threadDelay delayMicros
          -- non-parallel streams: only canvas-changing primitives (lines,
          -- backtrack erasures) take an animation beat; poses and cursor
          -- births/deaths are sent instantly, or turning in place would
          -- stutter
          Line {} | not hasTicks -> threadDelay delayMicros
          UndoLines {} | not hasTicks -> threadDelay delayMicros
          _ -> pure ()
    hasTicks = any (== Tick) prims

renderPrimitive :: Primitive -> T.Text
renderPrimitive (Line xa ya xb yb col) =
  T.pack $ unwords ["LINE", show xa, show ya, show xb, show yb, colorHex col]
renderPrimitive (TurtlePose wid x y h) =
  T.pack $ unwords ["TURTLE", show wid, show x, show y, show h]
renderPrimitive (Gone wid) =
  T.pack $ unwords ["GONE", show wid]
renderPrimitive (UndoLines n) =
  T.pack $ unwords ["UNDO", show n]
renderPrimitive Tick =
  "TICK"

colorHex :: Color -> String
colorHex (RGB r g b) = printf "#%02x%02x%02x" r g b
