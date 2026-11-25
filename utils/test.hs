#!/usr/bin/env cabal
{- cabal:
build-depends:
    base                 >= 4.20.2   && < 4.23
  , bytestring           >= 0.12.2   && < 0.13
  , conduit              >= 1.3.6.1  && < 1.4
  , conduit-extra        >= 1.3.8    && < 1.4
  , directory            >= 1.3.8.5  && < 1.4
  , filepath             >= 1.5.4    && < 1.6
  , optparse-applicative >= 0.19     && < 0.20
  , process              >= 1.6.26.1 && < 1.7
  , temporary            >= 1.3      && < 1.4
  , text                 >= 2.1.3    && < 2.2
  , time                 >= 1.12.2   && < 1.16
default-language: GHC2021
ghc-options: -Wall -Wcompat -threaded
-}
{- project:
--with-compiler: ghc-9.10.3
--with-compiler: ghc-9.12.4
--with-compiler: ghc-9.14.2
-}

{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Main (main) where

-- https://hackage.haskell.org/package/base
import Control.Concurrent.MVar (MVar)
import Control.Concurrent.MVar qualified as MVar
import Control.Monad (forM_, void, when)
import Data.Char qualified as Char
import Data.List qualified as List
import Data.Maybe qualified as Maybe
import Data.Void (Void)
import System.Environment qualified as Env
import System.Exit qualified as Exit
import System.IO qualified as IO
import Text.Printf (printf)

-- https://hackage.haskell.org/package/bytestring
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS

-- https://hackage.haskell.org/package/conduit
import Data.Conduit (ConduitT, (.|))
import Data.Conduit.Combinators qualified as CC

-- https://hackage.haskell.org/package/conduit-extra
import Data.Conduit.Process qualified as CP

-- https://hackage.haskell.org/package/directory
import System.Directory qualified as Dir

-- https://hackage.haskell.org/package/filepath
import System.FilePath ((</>))
import System.FilePath qualified as FilePath

-- https://hackage.haskell.org/package/optparse-applicative
import Options.Applicative qualified as OA
import Options.Applicative.Help.Pretty qualified as Pretty

-- https://hackage.haskell.org/package/process
import System.Process qualified as Process

-- https://hackage.haskell.org/package/temporary
import System.IO.Temp (withSystemTempDirectory)

-- https://hackage.haskell.org/package/text
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- https://hackage.haskell.org/package/time
import Data.Time.Clock qualified as Clock
import Data.Time.Format qualified as TF
import Data.Time.LocalTime qualified as LocalTime

------------------------------------------------------------------------------

main :: IO ()
main = do
    timestamp      <- formatTimestamp <$> LocalTime.getZonedTime
    Options{..}    <- parseOptions
    projectRootDir <- findProjectRoot
    checkSubmodules

    let prefix = "acc-nofib-" ++ optBackend ++ "-"
        logFile = formatFilename prefix optTag timestamp ".log"
        xmlFile = formatFilename prefix optTag timestamp ".xml"

    IO.withFile logFile IO.WriteMode $ \handle -> do
      lock <- MVar.newMVar ()
      let putLineLog = writeLine lock [handle]
          putLineOut = writeLine lock [IO.stdout, handle]
          putLineErr = writeLine lock [IO.stderr, handle]

      logTable putLineOut
        [ ["Timestamp:", timestamp]
        , ["Backend:",   optBackend]
        , ["Clean:",     show optClean]
        , ["Tag:",       show optTag]
        , ["Options:",   show optTestOptions]
        ]

      hr putLineLog "repository"
      void $ run NoLogTime DieOnError putLineLog putLineErr
        "git" ["log", "--max-count=1", "--oneline"]
      putLineLog BS.empty
      void $ run NoLogTime DieOnError putLineLog putLineErr
        "git" ["status", "--short", "--branch"]

      forM_ ["cabal.project", "cabal.project.local"] $ \configFile -> do
        let configPath = projectRootDir </> configFile
        found <- Dir.doesFileExist configPath
        when found $ do
          hr  putLineLog configFile
          cat putLineLog configPath

      when optClean $ do
        hr putLineOut "clean"
        void $ run NoLogTime DieOnError putLineOut putLineErr
          "cabal" ["clean"]

      hr putLineOut "accelerate-llvm"
      durationBuildLlvm <- run LogTime DieOnError putLineOut putLineErr
        "cabal" ["build", "accelerate-llvm"]

      let pkg = "accelerate-llvm-" ++ optBackend
      hr putLineOut pkg
      durationBuildBackend <- run LogTime DieOnError putLineOut putLineErr
        "cabal" ["build", pkg]

      let tst = pkg ++ ":test:nofib-llvm-" ++ optBackend
      hr putLineOut tst
      durationBuildTest <- run LogTime DieOnError putLineOut putLineErr
        "cabal" ["build", tst]

      hr putLineOut "test"
      bin <- getBin putLineErr tst
      durationRunTest <- withSystemTempDirectory prefix $ \tmpDir -> do
        logTable putLineOut
          [ ["Executable path:",     bin]
          , ["Temporary directory:", tmpDir]
          , []
          ]
        Env.setEnv "XDG_CACHE_HOME" tmpDir
        run LogTime LogError putLineOut putLineErr bin $
          ["--color", "never", "--xml", xmlFile] ++ optTestOptions

      hr putLineOut "fin"
      logTable putLineOut
        [ ["Build accelerate-llvm:", durationBuildLlvm]
        , ["Build backend:",         durationBuildBackend]
        , ["Build test:",            durationBuildTest]
        , ["Run test:",              durationRunTest]
        ]
      logTable putLineOut
        [ []
        , ["Log file:", logFile]
        , ["XML file:", xmlFile]
        ]

------------------------------------------------------------------------------

type Timestamp = String

formatTimestamp :: LocalTime.ZonedTime -> Timestamp
formatTimestamp = TF.formatTime TF.defaultTimeLocale "%Y%m%d%H%M%S"

------------------------------------------------------------------------------

type Backend    = String
type Tag        = String
type TestOption = String

data Options
  = Options
      { optBackend     :: Backend
      , optClean       :: Bool
      , optTag         :: Maybe Tag
      , optTestOptions :: [TestOption]
      }

-- NOTE: Cabal mangles arguments if they contain @--@, so a command is used to
-- delimit test options.
parseOptions :: IO Options
parseOptions = OA.execParser . OA.info (OA.helper <*> options) $ mconcat
    [ OA.fullDesc
    , OA.progDesc "accelerate-llvm test script"
    , OA.failureCode 2
    , OA.footerDoc $ Just backendHelp
    ]
  where
    backends :: [Backend]
    backends = ["native", "ptx"]

    defaultBackend :: Backend
    defaultBackend = "native"

    backendHelp :: Pretty.Doc
    backendHelp = Pretty.hsep $
      "Backends:" : Pretty.punctuate Pretty.comma (map Pretty.pretty backends)

    options :: OA.Parser Options
    options =
      Options
        <$> backendOption
        <*> cleanOption
        <*> OA.optional tagOption
        <*> (optsCommand OA.<|> pure [])

    backendOption :: OA.Parser Backend
    backendOption = OA.option (OA.eitherReader parseBackend) $ mconcat
      [ OA.long "backend"
      , OA.short 'b'
      , OA.metavar "BACKEND"
      , OA.value defaultBackend
      , OA.help $ "Backend to test (default: " ++ defaultBackend ++ ")"
      ]

    parseBackend :: String -> Either String Backend
    parseBackend s
      | s `elem` backends = Right s
      | otherwise = Left $ "unknown backend: " ++ s

    cleanOption :: OA.Parser Bool
    cleanOption = OA.switch $ mconcat
      [ OA.long "clean"
      , OA.short 'c'
      , OA.help "Run cabal clean before building"
      ]

    tagOption :: OA.Parser Tag
    tagOption = OA.option (OA.eitherReader parseTag) $ mconcat
      [ OA.long "tag"
      , OA.short 't'
      , OA.metavar "TAG"
      , OA.help "Filename tag (/^[0-9A-Z_a-z][-0-9A-Z_a-z]*$/)"
      ]

    parseTag :: String -> Either String Tag
    parseTag s
      | not (List.null s) && all isValidTagChar s = Right s
      | otherwise = Left $ "Invalid tag: " ++ s

    isValidTagChar :: Char -> Bool
    isValidTagChar c =
      let o = Char.ord c
      in  (||) (o == 0x2D) $  -- -
          (&&) (o >= 0x30) $
          (||) (o <= 0x39) $  -- [0-9]
          (&&) (o >= 0x41) $
          (||) (o <= 0x5A) $  -- [A-Z]
          (||) (o == 0x5F) $  -- _
          (&&) (o >= 0x61)
               (o <= 0x7A)    -- [a-z]

    optsCommand :: OA.Parser [TestOption]
    optsCommand
      = OA.hsubparser
      . OA.command "opts"
      . OA.info (OA.many testOption)
      $ mconcat
          [ OA.progDesc "Pass options to the test program"
          , OA.forwardOptions
          ]

    testOption :: OA.Parser TestOption
    testOption = OA.strArgument $ mconcat
      [ OA.metavar "TEST_OPTION ..."
      , OA.help "Options to pass to the test program"
      ]

------------------------------------------------------------------------------

findProjectRoot :: IO FilePath
findProjectRoot = go =<< Dir.getCurrentDirectory
  where
    go :: FilePath -> IO FilePath
    go dir = Dir.doesFileExist (dir </> "cabal.project") >>= \case
      True  -> pure dir
      False -> case FilePath.takeDirectory dir of
        dir'
          | dir' /= dir -> go dir'
          | otherwise   -> do
              IO.hPutStrLn IO.stderr
                "error: unable to find project root: cabal.project not found"
              Exit.exitWith $ Exit.ExitFailure 1

------------------------------------------------------------------------------

checkSubmodules :: IO ()
checkSubmodules = do
    (_, stdout, _) <- Process.readProcessWithExitCode
      "git" ["submodule", "status", "--recursive"] ""
    case filter isNotOK (lines stdout) of
      []         -> pure ()
      submodules -> do
        mapM_ (IO.hPutStrLn IO.stderr) $
          "error: git submodules out-of-sync or uninitialized:"
            : map ("  " ++) submodules
        Exit.exitWith $ Exit.ExitFailure 1
  where
    isNotOK :: String -> Bool
    isNotOK = (`elem` ["-", "+", "U"]) . take 1

------------------------------------------------------------------------------

type Prefix    = String
type Extension = String

formatFilename :: Prefix -> Maybe Tag -> Timestamp -> Extension -> FilePath
formatFilename prefix mTag timestamp = FilePath.addExtension $
    prefix ++ maybe "" (++ "-") mTag ++ timestamp

------------------------------------------------------------------------------

type PutLine = ByteString -> IO ()

writeLine :: MVar () -> [IO.Handle] -> PutLine
writeLine lock handles line = MVar.withMVar lock $ \() ->
    forM_ handles $ \handle -> do
      BS.hPut handle line
      BS.hPut handle $ BS.singleton 0x0A  -- newline
      IO.hFlush handle

encodeS :: String -> ByteString
encodeS = TE.encodeUtf8 . T.pack

logTable :: PutLine -> [[String]] -> IO ()
logTable putLine rows =
    mapM_ (putLine . encodeS . renderRow . zip widths) rows
  where
    widths :: [Int]
    widths = map (maximum . map length) (List.transpose rows)

    renderRow :: [(Int, String)] -> String
    renderRow = \case
      (width, col) : cols
        | null cols -> col
        | otherwise ->
            let space = List.replicate (width + 1 - length col) ' '
            in  col ++ space ++ renderRow cols
      [] -> ""

hr :: PutLine -> String -> IO ()
hr putLine label = do
    let l = "==|" ++ label ++ "|=="
        r = replicate (max 0 (80 - length l)) '='
    mapM_ (putLine . encodeS)
      [ ""
      , l ++ r
      , ""
      ]

------------------------------------------------------------------------------

data LogTime = NoLogTime | LogTime
  deriving (Eq, Show)

data OnError = DieOnError | LogError
  deriving (Eq, Show)

type Duration = String

run
  :: LogTime
  -> OnError
  -> PutLine
  -> PutLine
  -> FilePath
  -> [String]
  -> IO Duration
run timed onError putLineOut putLineErr cmd args = do
    timeBegin <- LocalTime.getZonedTime
    when (timed == LogTime) $ logTable putLineOut
      [ ["Begin time:", formatTime timeBegin]
      , []
      ]

    (exitCode, (), ()) <- CP.sourceProcessWithStreams
      (Process.proc cmd args)
      (pure ())
      (sinkLines putLineOut)
      (sinkLines putLineErr)

    timeEnd <- LocalTime.getZonedTime
    let duration = formatDuration $
          LocalTime.diffLocalTime
            (LocalTime.zonedTimeToLocalTime timeEnd)
            (LocalTime.zonedTimeToLocalTime timeBegin)
    when (timed == LogTime) $ logTable putLineOut
      [ []
      , ["End time:", formatTime timeEnd]
      , ["Duration:", duration]
      ]

    case exitCode of
      Exit.ExitSuccess   -> pure duration
      Exit.ExitFailure n -> do
        mapM_ (putLineErr . encodeS)
          [ ""
          , "error: calling " ++ unwords (cmd : args)
              ++ "exited with code " ++ show n
          ]
        if onError == DieOnError
          then Exit.exitWith $ Exit.ExitFailure (100 + n)
          else pure duration
  where
    sinkLines :: PutLine -> ConduitT ByteString Void IO ()
    sinkLines putLine = CC.linesUnboundedAscii .| CC.mapM_ putLine

formatTime :: LocalTime.ZonedTime -> String
formatTime = TF.formatTime TF.defaultTimeLocale "%Y-%m-%d %H:%M:%S"

formatDuration :: Clock.NominalDiffTime -> Duration
formatDuration ndt
    | totalSecs < 60 = printf "%d.%03d seconds" totalSecs ms
    | otherwise = unwords $ Maybe.catMaybes
        [ go hours   "hour"   "hours"
        , go minutes "minute" "minutes"
        , go seconds "second" "seconds"
        , Just $ printf "(%02d:%02d:%02d)" hours minutes seconds
        ]
  where
    totalMs :: Integer
    totalMs = abs $ round (ndt * 1_000)

    totalSecs, ms :: Integer
    (totalSecs, ms) = totalMs `divMod` 1_000

    roundedSecs :: Integer
    roundedSecs
      | ms < 500  = totalSecs
      | otherwise = totalSecs + 1

    hours, hSecs :: Integer
    (hours, hSecs) = roundedSecs `divMod` 3_600

    minutes, seconds :: Integer
    (minutes, seconds) = hSecs `divMod` 60

    go :: Integer -> String -> String -> Maybe String
    go n singular plural
      | n == 0    = Nothing
      | n == 1    = Just $ show n ++ ' ' : singular
      | otherwise = Just $ show n ++ ' ' : plural

------------------------------------------------------------------------------

cat :: PutLine -> FilePath -> IO ()
cat putLine path = BS.readFile path >>= \bs ->
    case BS.unsnoc bs of
      Just (bs', w)
        | w == 0x0A -> putLine bs'  -- newline
        | otherwise -> putLine bs
      Nothing       -> pure ()

------------------------------------------------------------------------------

getBin :: PutLine -> String -> IO FilePath
getBin putLineErr name = do
    path <- stripEnd <$> Process.readProcess "cabal" ["list-bin", name] ""
    when (null path) $ do
      putLineErr . encodeS $ "error: unable to find executable: " ++ name
      Exit.exitWith $ Exit.ExitFailure 1
    pure path
  where
    stripEnd :: String -> String
    stripEnd = List.dropWhileEnd Char.isSpace
