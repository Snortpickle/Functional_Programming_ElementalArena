{-# LANGUAGE CPP #-}
module Main where

import AI
import Battle
import Simulation
import Interface
import Data.Char (isPrint,toLower)
import System.Environment (getArgs,lookupEnv)
import System.Exit (die,exitSuccess)
import System.IO
import Text.Read (readMaybe)
import Text.Printf (printf)
import Control.Exception (finally)
import Control.Monad (when)
#ifdef mingw32_HOST_OS
import Foreign hiding (new)
foreign import ccall unsafe "GetStdHandle" handleOut :: Word32 -> IO (Ptr ())
foreign import ccall unsafe "GetConsoleMode" getMode :: Ptr () -> Ptr Word32 -> IO Int
foreign import ccall unsafe "SetConsoleMode" setMode :: Ptr () -> Word32 -> IO Int
#endif

-- Restore the Windows console flags even on Ctrl+C.
withScreen :: Bool -> (Bool -> IO ()) -> IO ()
#ifdef mingw32_HOST_OS
withScreen True run = alloca $ \ptr -> do
  h <- handleOut (fromIntegral (-11 :: Int))
  ok <- getMode h ptr
  if ok==0 then run False else do
    old <- peek ptr
    enabled <- setMode h (old .|. 4)
    run (enabled/=0) `finally` setMode h old
#endif
withScreen enabled run = run enabled

type Display = Screen -> String -> IO String

display :: Bool -> Paint -> Display
display live p rows msg = do
  putStr $ (if live then "\ESC[2J\ESC[H" else "") ++ unlines rows ++ "  " ++ p ice msg ++ " > "
  hFlush stdout
  eof <- isEOF
  if eof then exitSuccess else getLine

pages :: Display -> [Screen] -> IO ()
pages draw xs = go 0
  where go i = do
          input <- draw (xs !! i) (if length xs==1 then "Enter to return" else "Enter next   b back   q close")
          case input of
            "q" -> pure ()
            "b" -> go (max 0 (i-1))
            _ | i+1 < length xs -> go (i+1)
              | otherwise -> pure ()

logbook :: Display -> Paint -> [String] -> IO ()
logbook draw p entries = pages draw (chunks entries)
  where chunks xs = (header p "HISTORY   /   NEWEST FIRST" ++
                      if null xs then ["  No moves yet."] else map ("  "++) (take 7 xs))
                    : if length xs>7 then chunks (drop 7 xs) else []

entry :: Game -> Move -> Game -> String
entry g m next = printf "%02d  %s  %-8s   A %s   B %s" (ply next) (show s) title (diff A) (diff B)
  where
    s = turn g
    title = case m of
      Skill -> ability (element (fighter s g))
      Recover -> "Stunned"
      _ -> show m
    diff side = let d = hp (fighter side next) - hp (fighter side g)
                in if d==0 then "  -   " else printf "%+3d HP" d

duel :: Display -> Paint -> (Side -> String) -> (Side -> Bool) -> Game -> IO ()
duel draw p name bot = loop False [] ""
  where
    demo = bot A && bot B
    loop fast past err g = do
      let s = turn g
          view = board p name g past
          again = loop fast past "" g
          advance auto m = case step g m of
            Left _ -> loop fast past "Unavailable. Choose a lit move" g
            Right x -> loop auto (entry g m x:past) "" x
          cpu auto = maybe (die "No legal move") (advance auto) (choose 3 g)
          history = logbook draw p past >> again
      case result g of
        Just _ -> do
          x <- draw view "h history   Enter menu"
          when (x=="h") history
        Nothing
          | demo && not fast -> do
              x <- draw view "Enter step   a finish   h history   q exit"
              case x of
                "q" -> pure ()
                "h" -> history
                _ -> cpu (x=="a")
          | bot s || legal g==[Recover] -> cpu fast
          | otherwise -> do
              x <- draw (view ++ actions p g) (if null err then "Move   h history   ? guide   q exit" else err)
              case map toLower x of
                "q" -> pure ()
                "h" -> history
                "?" -> pages draw (guide p) >> again
                k -> case lookup k (zip ["1","2","3","4"] moves) of
                  Just m -> advance fast m
                  Nothing -> loop fast past "Use 1-4, h, ? or q" g

simulate :: Int -> IO String
simulate n = case traverse (play (choose 3)) (take n scenarios) of
  Left err -> die err
  Right games -> pure (summary games)

menu :: Paint -> Display -> IO ()
menu p draw = do
  mode <- draw (home p) "Choose 1-6"
  case mode of
    "6" -> exitSuccess
    "5" -> pages draw (guide p)
    "4" -> do
      raw <- draw (header p "SIMULATOR" ++ ["  Minimax   /   Depth 3   /   Paired starts",""]) "Battles 1-2028   Enter 1000"
      case readMaybe (if null raw then "1000" else raw) of
        Just n | n>=1 && n<=length scenarios -> do
          putStrLn ("  Simulating " ++ show n ++ " battles...")
          report <- simulate n
          length report `seq` pages draw [header p "RESULTS" ++ map ("  "++) (drop 2 (lines report))]
        _ -> pages draw [header p "Enter a number from 1 to 2028."]
    _ | mode `elem` ["1","2","3"] -> do
      let bot s = mode=="3" || (mode=="1" && s==B)
          setup s = do
            let def = (if bot s then "CPU " else "Player ") ++ show s
            let askName msg = do
                  raw <- draw (header p def) msg
                  let who = filter isPrint raw
                  if length who > nameLimit
                    then askName ("Too long. Enter up to " ++ show nameLimit ++ " characters")
                    else pure (if null who then def else who)
            nick <- if bot s then pure def else
                    askName ("Name (max " ++ show nameLimit ++ ")   Enter for default")
            let pick = do
                  x <- draw (roster p nick) "Element 1-4"
                  case lookup x (zip ["1","2","3","4"] elements) of
                    Just e -> pure (nick,new e)
                    Nothing -> pick
            pick
      (a,x) <- setup A
      (b,y) <- setup B
      duel draw p (\s -> if s==A then a else b) bot (Game x y A 0)
    _ -> pure ()
  menu p draw

main :: IO ()
main = do
  terminal <- hIsTerminalDevice stdout
  when (not terminal) (hSetEncoding stdout utf8)
  noColor <- lookupEnv "NO_COLOR"
  args <- getArgs
  case args of
    [] -> withScreen terminal $ \live -> do
      let p = if live && noColor==Nothing then colour else plain
      menu p (display live p)
    ["simulate",raw] | Just n <- readMaybe raw, n>=1 && n<=length scenarios -> simulate n >>= putStr
    ["rules"] -> mapM_ (putStrLn . unlines) (guide plain)
    _ -> die "Usage: runghc Main.hs [rules | simulate N] (1 <= N <= 2028)"


