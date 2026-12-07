module Main (main) where

import Control.Monad (forM_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import HLOGO.Compile (Primitive (..))
import HLOGO.DSL (Color (..))
import HLOGO.Examples (examples)
import HLOGO.Render.Web (serve)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode (WriteMode), hPutStrLn, withFile)
import Text.Read (readMaybe)

defaultExample :: String
defaultExample = "test"

-- | Default delay: draw instantly.
defaultDelayMicros :: Int
defaultDelayMicros = 0

-- | Usage:
--
-- @
-- stack run                  default example (test), drawn instantly
-- stack run -- 20            default example, 20ms per segment
-- stack run -- spiral        pick an example
-- stack run -- spiral 20     pick an example + 20ms per segment
-- stack run -- list          list all examples
-- @
--
-- Pass @--hide-cursor@ (short: @-hd@) anywhere to draw without the
-- cursor: @stack run -- spiral -hd@.
main :: IO ()
main = do
  args <- getArgs
  let hide = any (`elem` hideCursorFlags) args
      positional = filter (`notElem` hideCursorFlags) args
  case positional of
    ["dump", name, path] ->
      dumpTo hide name path
    ["list"] ->
      mapM_ (putStrLn . fst) examples
    [] ->
      run hide defaultExample defaultDelayMicros
    [a] ->
      case readMaybe a :: Maybe Int of
        Just ms -> run hide defaultExample (ms * 1000) -- a bare number = delay (ms)
        Nothing -> run hide a defaultDelayMicros       -- otherwise an example name
    [name, ms]
      | Just d <- readMaybe ms -> run hide name (d * 1000)
    _ -> do
      putStrLn "usage: stack run -- [example] [delay-ms] [--hide-cursor]   |   stack run -- list"
      exitFailure
  where
    hideCursorFlags = ["--hide-cursor", "-hd"]

    run hide name delayMicros = case lookup name examples of
      Just prims -> serve 9160 delayMicros (if hide then stripPoses prims else prims)
      Nothing -> do
        putStrLn ("unknown example: " ++ name ++ "\navailable:")
        mapM_ (putStrLn . ("  " ++) . fst) examples
        exitFailure

    -- | Offline rendering support: dump the primitive stream one per line
    -- in a trivially parseable form (tools/render.py turns it into a PNG):
    -- L x1 y1 x2 y2 r g b | P id x y heading | G id | U n | K
    dumpTo hide name path = case lookup name examples of
      Just prims -> do
        let out = if hide then stripPoses prims else prims
        writeFile path (unlines (map showPrim out))
        putStrLn (path ++ ": " ++ show (length out) ++ " primitives")
      Nothing -> do
        putStrLn ("unknown example: " ++ name)
        exitFailure

    -- | Display filter for @--hide-cursor@: drop every 'TurtlePose' from
    -- the stream — the renderer has no preset cursor, so a pose-free
    -- stream never shows one.
    stripPoses :: [Primitive] -> [Primitive]
    stripPoses = filter (not . isPose)
      where
        isPose TurtlePose {} = True
        isPose _ = False

    showPrim (Line x1 y1 x2 y2 (RGB r g b)) =
      unwords ["L", show x1, show y1, show x2, show y2, show r, show g, show b]
    showPrim (TurtlePose i x y h) = unwords ["P", show i, show x, show y, show h]
    showPrim (Gone i) = unwords ["G", show i]
    showPrim (UndoLines n) = unwords ["U", show n]
    showPrim Tick = "K"
