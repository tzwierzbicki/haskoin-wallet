{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The terminal of the user while hw reads a secret from it: a mnemonic,
-- a passphrase, the shares of a backup, dice rolls, the private keys of a
-- sweep. Nothing typed or pasted there may show on the screen, answer a
-- later question, or reach the shell once hw has ended. The questions
-- themselves are in "Haskoin.Wallet.Cli.Prompt".
--
-- The terminal is the one of the process, its standard input, and so is
-- what this module keeps about it: nothing else in hw is kept so.
--
-- The echo stays off from the first secret that hw asks for until hw
-- asks a question whose answer is shown, starts a pager, or ends
-- ('hideInput', 'showInput'). hw once turned the echo off for one line
-- at a time. A terminal decides whether to show a byte when it takes the
-- byte in, and it takes in at most 4096 bytes ahead of the program that
-- reads them. So a pasted list of private keys was shown in part: the
-- keys that the terminal took in between two lines, when the echo was
-- back for a moment.
--
-- A terminal keeps what is typed before a program reads it, and gives
-- what hw did not read to the shell when hw ends: the shell shows it,
-- runs it as a command and keeps it in its history. A secret pasted with
-- a line too many would end there. So hw forgets what was typed ahead
-- when it ends, once it has asked for a secret ('forgetTypedSecrets').
--
-- Forgetting is done at one moment, and a long paste is not all there at
-- that moment: the program of the terminal writes it in pieces, and what
-- comes later was shown, answered the next question, or reached the
-- shell. A terminal cannot say that it has nothing more to write. It can
-- say where a paste starts and where it ends: with a bracketed paste,
-- which nearly every terminal of today has, and which shells and editors
-- use. hw asks for it while the input is hidden. The terminal then puts
-- a mark before a paste and one after it ('pasteStart', 'pasteEnd'). hw
-- takes the marks off the lines it reads ('unmarked'), and when it has
-- what it wanted of a paste, it reads the rest up to the mark of the end
-- and drops it (@dropPaste@), where it only discarded what had come.
--
-- A terminal without a bracketed paste ignores the request, and hw does
-- for it what it did before: one discard. The rejected alternatives: to
-- wait until the terminal is silent for a while, which is a guess and a
-- delay for every command that asks for a secret; and to read every key
-- pressed, with a line editor of hw's own in place of the terminal's.
--
-- The request is for the terminal that the secret is typed on, so hw
-- writes it there, on its standard input (@toTerminal@), and not on
-- stderr with the prompts: the errors of a command may go to a file or a
-- pipe, as in hw sweep 2>&1 | tee log, and the secret is still typed on
-- a terminal that marks its pastes.
--
-- Ctrl-Z stops hw at a question, and the shell then reads the same
-- terminal. hw gives it back as it found it for that time, with its echo
-- and without the marks, and hides it again when it continues
-- ('stoppedWithInputShown', 'hideInputAgain'), as sudo does at its
-- password. A shell turns the marks off for its own line, so hw asks for
-- them again each time it continues.
--
-- A terminal gives at most 4095 bytes of a line, and drops what comes
-- after them, up to the end of the line ('cutByTerminal'). A list of
-- private keys pasted on one line is cut so, without a sign.
module Haskoin.Wallet.Cli.HiddenInput
  ( hideInput,
    showInput,
    unmarked,
    cutByTerminal,
    forgetTypedAhead,
    forgetTypedSecrets,
    stoppedWithInputShown,
    hideInputAgain,
    pasteStart,
    pasteEnd,
    withoutPasteMarks,
  )
where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (IOException, bracket, bracket_, catch, finally)
import Control.Monad (forM_, unless, void, when)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef, newIORef, readIORef, writeIORef)
import Data.Maybe (isNothing)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import GHC.IO.Exception (IOErrorType (Interrupted))
import System.Environment (lookupEnv)
import qualified System.IO as IO
import System.IO.Error (ioeGetErrorType)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.IO (OpenFileFlags (noctty), OpenMode (WriteOnly), closeFd, defaultFileFlags, fdReadBuf, openFd, stdInput)
import System.Posix.IO.ByteString (fdWrite)
import System.Posix.Internals (get_saved_termios)
import System.Posix.Terminal
  ( QueueSelector (InputQueue),
    TerminalAttributes,
    TerminalMode (EnableEcho, ProcessInput),
    TerminalState (Immediately),
    discardData,
    getTerminalAttributes,
    getTerminalName,
    queryTerminal,
    setTerminalAttributes,
    terminalMode,
    withMinInput,
    withTime,
    withoutMode,
  )
import System.Posix.Types (Fd)

-- | What hw changed on the terminal to hide what is typed there, and
-- puts back when it shows the input again
data Hidden = Hidden
  { -- | The modes of the terminal before hw hid what is typed there: its
    -- echo, most of all
    modesBefore :: !TerminalAttributes,
    -- | Whether hw asked the terminal to mark its pastes
    pastesMarked :: !Bool,
    -- | Whether the terminal marked the start of a paste, and not yet
    -- its end: more of the paste is to come, or waits to be read
    pasteOpen :: !Bool
  }

-- | How the input of the terminal is hidden now, if it is
hidden :: IORef (Maybe Hidden)
hidden = unsafePerformIO (newIORef Nothing)
{-# NOINLINE hidden #-}

-- | Whether hw asked for a secret on the terminal of the user
secretAsked :: IORef Bool
secretAsked = unsafePerformIO (newIORef False)
{-# NOINLINE secretAsked #-}

-- | The lock of the changes hw makes to the terminal of the user. The
-- main thread hides and shows its input, and the thread of a signal that
-- stops hw or continues it does too: one at a time, so that neither puts
-- back what the other has just changed.
changing :: MVar ()
changing = unsafePerformIO (newMVar ())
{-# NOINLINE changing #-}

-- | Run a change of the terminal when no other one runs
oneAtATime :: IO a -> IO a
oneAtATime = withMVar changing . const

-- | Hide what is typed on the terminal from now on: before hw asks for a
-- secret. The echo goes off, and the terminal is asked to mark its
-- pastes. It notes that a secret was asked for, so that hw forgets what
-- was typed ahead when it ends. An input that is no terminal echoes
-- nothing, and is left alone.
--
-- Each step is noted before it is done. A signal that ends hw between
-- two steps then finds what to put back: hw once noted the two steps
-- after the second one, and a Ctrl-C between them left the echo off.
hideInput :: IO ()
hideInput = do
  writeIORef secretAsked True
  onTerminal <- queryTerminal stdInput
  when onTerminal . oneAtATime $ do
    already <- readIORef hidden
    when (isNothing already) $ do
      modes <- getTerminalAttributes stdInput
      writeIORef hidden (Just (Hidden modes False False))
      IO.hSetEcho IO.stdin False
      marks <- takesPasteMarks
      when marks $ do
        modifyIORef hidden (fmap (\now -> now {pastesMarked = True}))
        asked <- toTerminal marksOn
        unless asked $ modifyIORef hidden (fmap (\now -> now {pastesMarked = False}))

-- | Show what is typed on the terminal again, as it was shown before hw
-- hid it: before a question whose answer the user must see, before a
-- pager, which reads keys, and when hw ends. What is left of a paste is
-- dropped first, with the echo still off, and the terminal is then told
-- to mark its pastes no longer: an answer that is pasted comes as it is.
showInput :: IO ()
showInput = do
  dropPaste
  oneAtATime $ do
    state <- readIORef hidden
    forM_ state $ \was -> do
      when was.pastesMarked $ void (toTerminal marksOff)
      IO.hSetEcho IO.stdin (terminalMode EnableEcho was.modesBefore)
      writeIORef hidden Nothing

-- | Forget what was typed ahead on the terminal of the user, and that
-- nothing has read yet: once hw has the secret it asked for. The lines of
-- a pasted list that hw does not read would answer its next question. It
-- is the rest of a paste that the terminal marked, up to its end, then
-- what the terminal holds at this moment.
forgetTypedAhead :: IO ()
forgetTypedAhead = dropPaste >> discardTyped

{- A paste that the terminal marks -}

-- | Whether hw asks the terminal of its input to mark its pastes: unless
-- the terminal is one that shows a request it does not know. A terminal
-- named dumb, or not named, shows every byte, and shells do not ask it
-- either.
takesPasteMarks :: IO Bool
takesPasteMarks = (`notElem` [Nothing, Just "", Just "dumb"]) <$> lookupEnv "TERM"

-- | The request that has a terminal mark its pastes, and the one that
-- ends it
marksOn, marksOff :: BS.ByteString
marksOn = "\ESC[?2004h"
marksOff = "\ESC[?2004l"

-- | Write a request to the terminal that the secret is typed on, at
-- once, and tell whether it went there. The terminal is the input of hw,
-- which a shell opens for reading and writing. One opened for reading
-- alone, as in hw < \/dev\/pts\/3, is opened by its name for the request.
-- Nothing goes to stderr or stdout: they may be a file or a pipe, which
-- would keep the request.
--
-- A terminal that is gone, as after a hangup, takes none: hw is ending
-- then, and its end must not fail on it.
toTerminal :: BS.ByteString -> IO Bool
toTerminal request = do
  onInput <- written stdInput
  if onInput then return True else byName `catch` \(_ :: IOException) -> return False
  where
    written :: Fd -> IO Bool
    written terminal = (fdWrite terminal request >> return True) `catch` \(_ :: IOException) -> return False
    byName = do
      name <- getTerminalName stdInput
      bracket (openFd name WriteOnly defaultFileFlags {noctty = True}) closeFd written

-- | The mark that a terminal puts before a paste, and the one it puts
-- after it, once a program asked for them
pasteStart, pasteEnd :: BS.ByteString
pasteStart = "\ESC[200~"
pasteEnd = "\ESC[201~"

-- | A line read from a terminal that marks its pastes, without the
-- marks, and whether a paste is open after it, given whether one was
-- before it. A mark is anywhere in a line: a mnemonic pasted on a line
-- has one at each end, and the end of a paste whose last line is whole
-- comes at the start of the next line typed.
withoutPasteMarks :: Bool -> BS.ByteString -> (BS.ByteString, Bool)
withoutPasteMarks open line = case BS.breakSubstring "\ESC[20" line of
  (_, rest) | BS.null rest -> (line, open)
  (before, rest)
    | Just after <- BS.stripPrefix pasteStart rest -> first (before <>) (withoutPasteMarks True after)
    | Just after <- BS.stripPrefix pasteEnd rest -> first (before <>) (withoutPasteMarks False after)
    | otherwise -> first ((before <> BS.take 1 rest) <>) (withoutPasteMarks open (BS.drop 1 rest))

-- | A line that hw read from the terminal while its input was hidden,
-- without the marks of a paste, when hw asked the terminal for them. It
-- notes whether the paste goes on after the line.
unmarked :: BS.ByteString -> IO BS.ByteString
unmarked line = do
  state <- readIORef hidden
  case state of
    Just was | was.pastesMarked -> do
      let (text, open) = withoutPasteMarks was.pasteOpen line
      writeIORef hidden (Just was {pasteOpen = open})
      return text
    _ -> return line

-- | Read what is left of a paste that the terminal marked, up to the mark
-- of its end, and drop it. Nothing is done when no paste is open.
--
-- The terminal gives its input a line at a time, and the mark of the end
-- may be on a line that the user has not ended. So the bytes are read as
-- they come, for this moment only, and the terminal reads lines again
-- afterwards. What came right behind the mark, in the same piece, goes
-- with the paste: it was typed ahead, which hw forgets at these moments.
--
-- hw stops waiting when nothing came for 'quietTenths' tenths of a
-- second. Between two pieces of a paste a terminal takes milliseconds,
-- and one that marked a start marks the end. The limit is for a mark
-- that never comes: an Escape and its five characters typed by hand, a
-- terminal that failed, or a pasted line that the terminal cut, whose
-- end mark went with what it dropped ('cutByTerminal'). hw then does
-- what it does without the marks. A terminal that is gone has nothing
-- left to read.
dropPaste :: IO ()
dropPaste = do
  state <- readIORef hidden
  forM_ state $ \was -> when was.pasteOpen $ do
    readToEnd `catch` \(_ :: IOException) -> return ()
    modifyIORef hidden (fmap (\now -> now {pasteOpen = False}))
  where
    readToEnd = do
      lines' <- getTerminalAttributes stdInput
      let bytes = withTime (withMinInput (lines' `withoutMode` ProcessInput `withoutMode` EnableEcho) 0) 1
      bracket_ (setTerminalAttributes stdInput bytes Immediately) (setTerminalAttributes stdInput lines' Immediately) $
        allocaBytes pieceSize (\piece -> toEnd piece BS.empty quietTenths)
    pieceSize = 4096
    -- The end of what came so far, where a mark cut in two would be
    toEnd :: Ptr () -> BS.ByteString -> Int -> IO ()
    toEnd piece before quiet = when (quiet > 0) $ do
      -- A read of a tenth of a second at most; a terminal that is gone
      -- fails it, which ends the wait as silence does
      count <- fdReadBuf stdInput (castPtr piece) (fromIntegral pieceSize) `catch` \(_ :: IOException) -> return 0
      if count == 0
        then toEnd piece before (quiet - 1)
        else do
          came <- BS.packCStringLen (castPtr piece, fromIntegral count)
          let seen = before <> came
          unless (pasteEnd `BS.isInfixOf` seen) $
            toEnd piece (BS.takeEnd (BS.length pasteEnd - 1) seen) quietTenths

-- | How long hw waits for more of a paste when nothing comes, in tenths
-- of a second: two seconds
quietTenths :: Int
quietTenths = 20

-- | The most bytes that a terminal gives of one line. The manual of the
-- terminal interface of Linux, termios(3), says so of the canonical
-- mode, in which hw reads its lines: a line holds 4096 bytes at most
-- with the new line that ends it, and after 4095 bytes the terminal
-- drops what comes, up to the new line.
terminalLineBytes :: Int
terminalLineBytes = 4095

-- | Whether a line read from a terminal, given without its new line, was
-- cut by the terminal: it is as long as a terminal lets a line be, so
-- what came after is lost. A line of that very length reads as a cut
-- one: nothing tells them apart.
cutByTerminal :: BS.ByteString -> Bool
cutByTerminal line = BS.length line >= terminalLineBytes

{- A stop -}

-- | Stop hw by the action given, as Ctrl-Z asks, with the terminal of
-- the user as hw found it for as long as hw is stopped: its echo back,
-- and its pastes not marked. The shell reads that terminal meanwhile. A
-- shell that sets no modes of its own, as a plain sh, would otherwise
-- show nothing of the commands typed there. Once hw continues, the
-- terminal is as hw had it at the stop, and hw asks for the marks again:
-- the shell turned them off for its own line.
--
-- This runs on the thread of the signal, in the place of what the
-- runtime of GHC does at this signal: it notes the modes of the
-- terminal, stops, and puts them back, so that a menu still reads its
-- keys one by one after a stop. The modes are those of the standard
-- input, the one terminal hw changes. They are set on the descriptor: the
-- handle of the input is held by the read that waits for the secret.
--
-- A command that changed nothing on the terminal (@modesChanged@) only
-- stops, as the runtime has it: it has nothing to put back. The shell may
-- continue it in the background, where the system stops a program that
-- sets the modes of the terminal: a sync stopped and sent to the
-- background would never run there.
--
-- The action may not stop hw: the system does not stop a program that no
-- shell could continue. The terminal is then hidden again at once.
stoppedWithInputShown :: IO () -> IO ()
stoppedWithInputShown stop = oneAtATime $ do
  onTerminal <- queryTerminal stdInput
  changed <- modesChanged
  if not (onTerminal && changed)
    then stop
    else do
      state <- readIORef hidden
      now <- getTerminalAttributes stdInput
      let marked = maybe False (.pastesMarked) state
      forM_ state $ \was -> do
        when marked $ void (toTerminal marksOff)
        setModes was.modesBefore
      stop `finally` do
        setModes now
        when marked $ void (toTerminal marksOn)

-- | Whether hw changed the modes of the terminal of its standard input
-- since it started: its echo for a secret, or its line mode for a menu.
-- Both go through the handle of the input, and the runtime of GHC keeps
-- the modes from before the first change, to put them back when hw ends:
-- it has kept some once hw changed any.
modesChanged :: IO Bool
modesChanged = (/= nullPtr) <$> get_saved_termios 0

-- | Hide the input of the terminal again when hw continues after a stop,
-- if hw had hidden it, and ask for the marks of a paste again. It is for
-- a stop that hw did not see: the signal SIGSTOP tells a program
-- nothing, so the terminal kept its echo off, but the shell turned the
-- marks off before it continued hw. After a Ctrl-Z, 'stoppedWithInputShown'
-- has done the same already, and the terminal gets the request twice,
-- which changes nothing. A terminal that is gone is left alone.
hideInputAgain :: IO ()
hideInputAgain = oneAtATime $ do
  state <- readIORef hidden
  forM_ state $ \was -> again was `catch` \(_ :: IOException) -> return ()
  where
    again :: Hidden -> IO ()
    again was = do
      now <- getTerminalAttributes stdInput
      setModes (now `withoutMode` EnableEcho)
      when was.pastesMarked $ void (toTerminal marksOn)

-- | Set the modes of the terminal of the user on the thread of a signal.
-- A terminal that is gone takes none. A call that a signal cut short is
-- made again: when the shell continues hw in the background, the system
-- stops hw at this call, which changes the terminal of the program in
-- front, and the signal that continues hw later may cut the call short.
setModes :: TerminalAttributes -> IO ()
setModes modes =
  setTerminalAttributes stdInput modes Immediately `catch` \(failure :: IOException) ->
    when (ioeGetErrorType failure == Interrupted) (setModes modes)

{- The end of hw -}

-- | Forget what was typed ahead on the terminal of the user, when hw asked
-- for a secret there, and show its input again: hw runs this as it ends,
-- whether it failed or not. A command that asked for no secret leaves
-- what was typed ahead to the shell, as a user who types the next command
-- while hw works expects.
forgetTypedSecrets :: IO ()
forgetTypedSecrets = do
  asked <- readIORef secretAsked
  -- While the echo is still off: what comes in between the two steps is
  -- then not shown
  when asked forgetTypedAhead
  showInput

-- | Discard the input that the terminal of the user holds and that
-- nothing has read yet. An input that is no terminal is left alone: a
-- pipe holds what a script wrote for hw.
discardTyped :: IO ()
discardTyped = do
  onTerminal <- queryTerminal stdInput
  when onTerminal $ discardData stdInput InputQueue
