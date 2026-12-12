{-# LANGUAGE CPP #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

#if defined(mingw32_HOST_OS) || defined(__MINGW32__)

import Test.Tasty
import Test.Tasty.HUnit
import qualified System.File.PlatformPath as PFP
import System.IO
import System.IO.Temp

import Data.Bits
import System.OsPath.Windows ( WindowsPath, pstr )
import qualified System.OsPath.Windows as WS

import qualified System.Win32 as Win32
import qualified System.Win32.WindowsString.File as WS
import Control.Exception (bracket)
import Control.Monad (when, void)
#if defined(__IO_MANAGER_WINIO__)
import GHC.IO.SubSystem
#endif

-- Test that we can read concurrently without file lock
-- https://github.com/hasufell/file-io/issues/15
main :: IO ()
main = withSystemTempDirectory "tar-test" $ \baseDir' -> do
  baseDir <- WS.encodeFS baseDir'
  PFP.writeFile (baseDir WS.</> [pstr|foo|]) ""
  defaultMain $ testGroup "All"
    [ testGroup "System.File.OsPath (Windows)" $
      (map (\i -> testCase ("foo (Win32 API) " <> show i) (openFile32 (baseDir WS.</> [pstr|foo|]) ReadMode >>= Win32.closeHandle)) ([0..99] :: [Int]))
    , testGroup "Share modes (Windows)"
      [ testCase "ReadMode while another process can write the file"
          (readWhileOtherWrites (baseDir WS.</> [pstr|share1|]))
      , testCase "another process can write a file that is open in ReadMode"
          (otherWritesWhileRead (baseDir WS.</> [pstr|share2|]))
      ]
    ]

-- A file that is open in ReadMode must not stop another process from
-- writing it, and the reverse, as on POSIX. A raw Win32 handle plays the
-- other process: the RTS file lock does not know about it, but Windows
-- checks its share mode like the share mode of any other handle.

-- | Open the file like another process that uses file-io's ReadWriteMode.
openOtherWriter :: WindowsPath -> IO Win32.HANDLE
openOtherWriter fp =
    WS.createFile
      fp
      (Win32.gENERIC_READ .|. Win32.gENERIC_WRITE)
      (Win32.fILE_SHARE_READ .|. Win32.fILE_SHARE_WRITE .|. Win32.fILE_SHARE_DELETE)
      Nothing
      Win32.oPEN_EXISTING
      Win32.fILE_ATTRIBUTE_NORMAL
      Nothing

readWhileOtherWrites :: WindowsPath -> Assertion
readWhileOtherWrites fp = do
  PFP.writeFile fp "test"
  contents <- bracket (openOtherWriter fp) Win32.closeHandle $ \_ ->
    PFP.readFile' fp
  "test" @=? contents

otherWritesWhileRead :: WindowsPath -> Assertion
otherWritesWhileRead fp = do
  PFP.writeFile fp "test"
  PFP.withFile fp ReadMode $ \_ ->
    bracket (openOtherWriter fp) Win32.closeHandle (\_ -> pure ())

openFile32 :: WindowsPath -> IOMode -> IO Win32.HANDLE
openFile32 fp _iomode =
    WS.createFile
      fp
      Win32.gENERIC_READ
      Win32.fILE_SHARE_READ
      Nothing
      Win32.oPEN_EXISTING
#if defined(__IO_MANAGER_WINIO__)
      (case ioSubSystem of
        IoPOSIX -> Win32.fILE_ATTRIBUTE_NORMAL
        IoNative -> Win32.fILE_ATTRIBUTE_NORMAL .|. Win32.fILE_FLAG_OVERLAPPED
      )
#else
      Win32.fILE_ATTRIBUTE_NORMAL
#endif
      Nothing

#else

main :: IO ()
main = putStrLn "Skipping test on windows"

#endif

