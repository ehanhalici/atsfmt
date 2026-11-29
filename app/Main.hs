{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Komut satırı. Davranış @rustfmt@'ı izler: dosyalar yerinde biçimlendirilir,
-- dosya verilmezse standart girdi okunur. İki fark: hiçbir parametre yokken ve
-- girdi bir terminalse yardım gösterilir; dizin verilirse (@cargo fmt@'in
-- yaptığı gibi) altındaki dosyalar toplanır.
module Main (main) where

import           Config                       (Config)
import qualified Config
import           Control.Arrow                (first)
import           Control.Exception            (IOException, SomeAsyncException,
                                               SomeException, evaluate,
                                               fromException, throwIO, try)
import           Control.Monad                (filterM, foldM, unless, when)
import           Data.IORef                   (newIORef, readIORef, writeIORef)
import           Data.List                    (intercalate, isInfixOf, partition)
import           Data.Maybe                   (fromMaybe)
import qualified Data.Set                     as S
import qualified Data.Text                    as T
import qualified Data.Text.IO                 as TIO
import           Data.Version                 (showVersion)
import qualified Diff
import           GHC.IO.Encoding              (mkTextEncoding,
                                               setFileSystemEncoding,
                                               setForeignEncoding,
                                               setLocaleEncoding)
import           GHC.IO.Exception             (IOException (ioe_description))
import           Language.ATS.Format          (FormatError (..), formatATS)
import           Paths_ats_format             (version)
import           System.Console.GetOpt
import           System.Directory             (canonicalizePath,
                                               doesDirectoryExist, doesFileExist,
                                               doesPathExist,
                                               getCurrentDirectory,
                                               makeAbsolute)
import           System.Environment           (getArgs, lookupEnv)
import           System.Exit                  (ExitCode (..), exitFailure,
                                               exitSuccess, exitWith)
import           System.FilePath              (takeDirectory)
import           System.IO                    (hIsTerminalDevice, hPutStr,
                                               hPutStrLn, hSetEncoding, stderr,
                                               stdin, stdout, utf8)
import qualified Syntax
import           System.Process               (readCreateProcess, shell)
import qualified Walk

data Flag = Check
          | Emit String
          | Backup
          | ConfigPath FilePath
          | PrintConfig String
          | FilesWithDiff
          | Set String
          | Colour String
          | Verbose
          | Quiet
          | Version
          | Help (Maybe String)
          deriving (Eq)

-- | Açıklamalar 'usage' içinde; 'getOpt'' yalnız adları kullanır.
flags :: [OptDescr Flag]
flags =
    [ Option "" ["check"] (NoArg Check) ""
    , Option "" ["emit"] (ReqArg Emit "files|stdout") ""
    , Option "" ["backup"] (NoArg Backup) ""
    , Option "" ["config-path"] (ReqArg ConfigPath "PATH") ""
    , Option "" ["print-config"] (ReqArg PrintConfig "KIND") ""
    , Option "l" ["files-with-diff"] (NoArg FilesWithDiff) ""
    , Option "" ["config"] (ReqArg Set "key=val,...") ""
    , Option "" ["color"] (ReqArg Colour "WHEN") ""
    , Option "v" ["verbose"] (NoArg Verbose) ""
    , Option "q" ["quiet"] (NoArg Quiet) ""
    , Option "V" ["version"] (NoArg Version) ""
    , Option "h" ["help"] (OptArg Help "TOPIC") ""
    ]

usage :: String
usage = unlines
    [ "Format ATS code"
    , ""
    , "usage: atsfmt [options] <file or directory>..."
    , ""
    , "Files are formatted in place. Without files, standard input is formatted"
    , "to standard output. Directories are searched recursively for .dats, .sats"
    , "and .hats files; hidden entries, symbolic links and git-ignored paths are"
    , "skipped (see `extensions`, `ignore` in --help=config)."
    , ""
    , "Files with syntax errors are left alone: the ATS2 compiler (patsopt) parses"
    , "them first. It must be on PATH or in $PATSHOME/bin (see `syntax-check`)."
    , ""
    , "Options:"
    , "        --check         Run in 'check' mode. Exits with 0 if input is"
    , "                        formatted correctly. Exits with 1 and prints a diff if"
    , "                        formatting is required."
    , "        --emit [files|stdout]"
    , "                        What data to emit and how"
    , "        --backup        Backup any modified files (to <file>.bk)."
    , "        --config-path PATH"
    , "                        A configuration file, or a directory searched upwards"
    , "                        for .atsfmt.toml"
    , "        --print-config [default|minimal|current] PATH"
    , "                        Dumps a default or minimal config to PATH. `current`"
    , "                        writes to stdout the config used for the file at PATH."
    , "    -l, --files-with-diff"
    , "                        Prints the names of mismatched files that were"
    , "                        formatted, or would be with `--check`."
    , "        --config key1=val1,key2=val2..."
    , "                        Set options from command line. These settings take"
    , "                        priority over .atsfmt.toml"
    , "        --color [always|never|auto]"
    , "                        Use colored output (if supported)"
    , "    -v, --verbose       Print verbose output"
    , "    -q, --quiet         Print less output"
    , "    -V, --version       Show version information"
    , "    -h, --help [=TOPIC] Show this message or help about a specific topic:"
    , "                        `config`"
    ]

configUsage :: String
configUsage = "Configuration Options:\n" ++ concatMap describe Config.settings
    where describe s =
            "    " ++ Config.sName s ++ " (" ++ Config.sValues s ++ ") Default: "
                ++ Config.sCurrent s Config.defaults ++ "\n        " ++ Config.sHelp s ++ "\n"

die :: String -> IO a
die msg = hPutStrLn stderr msg >> exitFailure

data Run = Run
    { check     :: Bool
    , toStdout  :: Bool
    , backup    :: Bool
    , listNames :: Bool
    , verbose   :: Bool
    , colour    :: Bool
    , configFor :: FilePath -> IO (Either String Config) -- ^ for a source directory
    , patsopt   :: IO FilePath                           -- ^ exits if there is none
    }

main :: IO ()
main = do
    setLocaleEncoding utf8
    -- dosya adları ve parametreler de: statik derlemede locale verisi bulunmaz
    names <- mkTextEncoding "UTF-8//ROUNDTRIP"
    setFileSystemEncoding names
    setForeignEncoding names
    mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]
    argv <- getArgs
    interactive <- hIsTerminalDevice stdin
    when (null argv && interactive) $ putStr usage >> exitSuccess
    case getOpt' Permute flags argv of
        (_, _, u:_, _) -> die ("Unrecognized option: '" ++ takeWhile (/= '=') (dropWhile (== '-') u) ++ "'")
        (_, _, _, e:_) -> die (optionError e)
        (given, files, [], []) -> dispatch given files

optionError :: String -> String
optionError e
    | "requires an argument" `isInfixOf` e = "Argument to option '" ++ option ++ "' missing"
    | otherwise = takeWhile (/= '\n') e
    where option = takeWhile (/= '\'') (dropWhile (== '-') (drop 1 (dropWhile (/= '`') e)))

dispatch :: [Flag] -> [FilePath] -> IO ()
dispatch given files = do
    case [ t | Help t <- given ] of
        (Just "config":_) -> putStr configUsage >> exitSuccess
        (Just t:_)        -> die ("Unknown help topic: `" ++ t ++ "`")
        (Nothing:_)       -> putStr usage >> exitSuccess
        []                -> pure ()
    when (Version `elem` given) $ putStrLn ("atsfmt " ++ showVersion version) >> exitSuccess
    when (Verbose `elem` given && Quiet `elem` given) $ die "Can't use both `--verbose` and `--quiet`"

    emit <- case [ e | Emit e <- given ] of
        []                              -> pure Nothing
        _ | Check `elem` given          -> die "Invalid to use `--emit` and `--check`"
        (e:_) | e `elem` ["files", "stdout"] -> pure (Just e)
        _                               -> die "Invalid value for `--emit`"

    term <- lookupEnv "TERM"
    useColour <- case [ c | Colour c <- given ] of
        ("always":_) -> pure True
        ("never":_)  -> pure False
        (c:_) | c /= "auto" -> die "Invalid value for `--color`"
        _            -> pure (maybe False (`notElem` ["", "dumb"]) term)

    overrides <- mapM (\case
        pair | '=' `notElem` pair -> die ("--config expects comma-separated list of key=val pairs, found `" ++ pair ++ "`")
             | Nothing <- Config.override Config.defaults pair -> die ("invalid key=val pair: `" ++ pair ++ "`")
             | otherwise -> pure pair)
        (concat [ listValues (splitCommas s) | Set s <- given ])

    base <- case [ p | ConfigPath p <- given ] of
        []    -> Config.cachedLoader
        (p:_) -> do
            loaded <- makeAbsolute p >>= Config.loadPath p
            either die (const (pure ())) loaded
            pure (const (pure loaded))

    found <- newIORef Nothing
    let findPatsopt = readIORef found >>= \case
            Just path -> pure path
            Nothing -> Syntax.findCompiler >>= \case
                Just path -> writeIORef found (Just path) >> pure path
                Nothing -> die $ intercalate "\n"
                    [ "error: syntax-check needs patsopt (the ATS2 compiler), found neither on PATH nor in $PATSHOME/bin"
                    , "install ATS2 or set PATSHOME, or run with --config syntax-check=false"
                    ]

    let withOverrides c = foldl (\acc o -> fromMaybe acc (Config.override acc o)) c overrides
        run = Run
            { check = Check `elem` given
            , toStdout = emit == Just "stdout"
            , backup = Backup `elem` given
            , listNames = FilesWithDiff `elem` given
            , verbose = Verbose `elem` given
            , colour = useColour
            , configFor = fmap (fmap withOverrides) . base
            , patsopt = findPatsopt
            }

    case [ k | PrintConfig k <- given ] of
        (which:_) -> printConfig run which files
        []
            | null files -> formatStdin run emit
            | otherwise -> do
                named <- filterM doesFileExist files >>= mapM canonicalizePath
                parsed <- preParse run named
                ok <- foldM (\good f -> (&& good) <$> formatArgument run parsed f) True files
                unless ok exitFailure

-- | @extensions=dats,sats@: "=" içermeyen parçalar önceki liste ayarınındır.
listValues :: [String] -> [String]
listValues [] = []
listValues (p:ps)
    | '=' `elem` p, Config.isList (takeWhile (/= '=') p) =
        let (more, others) = span ('=' `notElem`) ps
        in intercalate "," (p : more) : listValues others
    | otherwise = p : listValues ps

splitCommas :: String -> [String]
splitCommas s = case break (== ',') s of
    (a, _:more) -> a : splitCommas more
    (a, [])     -> [a]

printConfig :: Run -> String -> [FilePath] -> IO ()
printConfig run which paths = case (which, paths) of
    ("default", []) -> putStr (Config.documented Config.settings Config.defaults)
    ("default", out:_) -> writeFile out (Config.documented Config.settings Config.defaults)
    ("current", []) -> die "PATH required for `--print-config current`"
    ("current", p:_) -> do
        absolute <- makeAbsolute p
        isDir <- doesDirectoryExist absolute
        c <- load (if isDir then absolute else takeDirectory absolute)
        putStr (Config.documented Config.settings c)
    ("minimal", []) -> die "WARNING: PATH required for `--print-config minimal`."
    ("minimal", out:sources) -> do
        dir <- case sources of
            (s:_) -> takeDirectory <$> makeAbsolute s
            []    -> getCurrentDirectory
        c <- load dir
        let changed = [ s | s <- Config.settings, Config.sCurrent s c /= Config.sCurrent s Config.defaults ]
        writeFile out (Config.documented changed c)
    _ -> die "Invalid value for `--print-config`"
    where
        load dir = configFor run dir >>= either die pure

-- | Biçimlendirilmiş metin ya da kullanıcıya gösterilecek hata. @label@ iletilerde
-- kullanılır ve derleyici kipini belirler; @parsed@ girdinin önceden denetlendiğini söyler.
formatSource :: Run -> Config -> FilePath -> Bool -> String -> IO (Either String String)
formatSource run config label parsed src = do
    -- 'try' dışında: derleyicinin bulunamaması bütün çalıştırmayı durdurur
    compiler <- if Config.syntaxCheck config then Just <$> patsopt run else pure Nothing
    let parse text = maybe (pure Nothing) (\c -> Syntax.parseSource c label text) compiler
    result <- try $ do
        broken <- if parsed then pure Nothing else parse src
        case (broken, formatATS (Config.style config) src) of
            (Just problem, _) -> pure (Left (at ("syntax error\n" ++ problem)))
            (_, Left (Changed a b)) -> pure . Left . at $ concat
                [ "formatting would change the code: expected '", a, "', got '", b, "'" ]
            (_, Right out) -> do
                final <- if Config.clangFormat config then processClang out else pure out
                _ <- evaluate (length final)
                -- yazılacak ya da çıktıya verilecek metin de çözümlenebilmeli
                unparsable <- if check run || final == src then pure Nothing else parse final
                pure $ case unparsable of
                    Just problem -> Left (at ("formatted output would not parse\n" ++ problem))
                    Nothing      -> Right final
    case result of
        Right r -> pure r
        Left e
            | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
            | otherwise -> pure (Left (at (show (e :: SomeException))))
    where at message = "error: " ++ message ++ "\n --> " ++ label

-- | Dosyaları gruplar halinde derleyiciye çözümletir ve sorunsuz geçen grupların
-- dosyalarını döner. Kalanlar 'formatSource' içinde tek tek denetlenir.
preParse :: Run -> [FilePath] -> IO (S.Set FilePath)
preParse run files = do
    wanted <- filterM needed files
    if length wanted < 2
        then pure S.empty
        else do
            compiler <- patsopt run
            -- kipi belirsizler (.hats) ayrı gruplarda: statik bir parça diğerlerini
            -- tek tek denetime düşürmesin
            let (certain, others) = partition Syntax.singleMode wanted
            S.fromList . concat <$> mapM (passing compiler) (groups certain ++ groups others)
    where
        needed path = either (const False) Config.syntaxCheck <$> configFor run (takeDirectory path)
        passing compiler group = try (Syntax.parseFiles compiler group) >>= \case
            Right True               -> pure group
            Right False              -> pure []
            Left (_ :: IOException) -> pure []
        groups [] = []
        groups xs = let (group, more) = splitAt 200 xs in group : groups more

-- | @\\r\\n@ -> @\\n@. Yalnız satır sonları farklıysa dosya "değişmemiş" sayılır.
unixNewlines :: String -> String
unixNewlines ('\r':'\n':r) = '\n' : unixNewlines r
unixNewlines (c:r)         = c : unixNewlines r
unixNewlines []            = []

-- | Bir argümanı (dosya ya da dizin) işler; hata ya da @--check@ farkı varsa
-- 'False'. Bir dosyadaki hata diğerlerini durdurmaz.
formatArgument :: Run -> S.Set FilePath -> FilePath -> IO Bool
formatArgument run parsed given = do
    exists <- doesPathExist given
    isDir <- doesDirectoryExist given
    if not exists
        then failWith ("Error: file `" ++ given ++ "` does not exist")
        else do
            path <- canonicalizePath given
            if isDir
                then formatTree run path
                else formatFile run parsed path

formatTree :: Run -> FilePath -> IO Bool
formatTree run root = do
    (files, errors) <- Walk.collect (configFor run) root
    mapM_ (hPutStrLn stderr) errors
    when (null files && null errors) $
        hPutStrLn stderr ("Warning: no files to format under `" ++ root ++ "`")
    parsed <- preParse run files
    foldM (\good f -> (&& good) <$> formatFile run parsed f) (null errors) files

failWith :: String -> IO Bool
failWith msg = hPutStrLn stderr msg >> pure False

formatFile :: Run -> S.Set FilePath -> FilePath -> IO Bool
formatFile run parsed = process
    where
        process path = configFor run (takeDirectory path) >>= \case
            Left e -> failWith e
            Right config -> try (TIO.readFile path) >>= \case
                Left e -> failWith ("Error: " ++ path ++ ": " ++ ioe_description e)
                Right contents -> do
                    when (verbose run) $ putStrLn ("Formatting " ++ path)
                    let raw = T.unpack contents
                        src = unixNewlines raw
                    formatSource run config path (S.member path parsed) src >>= \case
                        Left e -> failWith e
                        Right out -> emitFile run path raw src out

emitFile :: Run -> FilePath -> String -> String -> String -> IO Bool
emitFile run path raw src out
    | check run = do
        when changed $
            if listNames run
                then putStrLn path
                else putStr (Diff.report (colour run) path src out)
        pure (not changed)
    | toStdout run = putStr (path ++ ":\n\n" ++ out) >> pure True
    | not changed = pure True
    | otherwise = do
        written <- try $ do
            when (backup run) $ writeFile (path ++ ".bk") raw
            writeFile path out
        case written of
            Left e -> do
                hPutStrLn stderr ("Error writing files: io error: " ++ path ++ ": " ++ ioe_description (e :: IOException))
                pure False
            Right () -> do
                when (listNames run) $ putStrLn path
                pure True
    where changed = src /= out

formatStdin :: Run -> Maybe String -> IO ()
formatStdin run emit = do
    when (emit == Just "files") $ die "Emit mode Files not supported with standard output."
    config <- getCurrentDirectory >>= configFor run >>= either die pure
    src <- unixNewlines . T.unpack <$> TIO.getContents
    formatSource run config "<stdin>" False src >>= \case
        Left e -> hPutStr stderr (e ++ "\n") >> exitWith (ExitFailure 1)
        Right out
            -- rustfmt gibi: standart girdide --check fark bulsa da 0 ile çıkar
            | check run -> when (src /= out) $ putStr (Diff.report (colour run) "<stdin>" src out)
            | otherwise -> putStr out

takeBlock :: String -> (String, String)
takeBlock ('%':'}':ys) = ("", ('%':) . ('}':) $ ys)
takeBlock (y:ys)       = first (y:) $ takeBlock ys
takeBlock []           = ([], [])

rest :: String -> IO String
rest xs = (<> (snd $ takeBlock xs)) <$> printClang (fst $ takeBlock xs)

printClang :: String -> IO String
printClang = readCreateProcess (shell "clang-format")

processClang :: String -> IO String
processClang ('%':'{':'^':xs) = ('%':) . ('{':) . ('^':) <$> rest xs
processClang ('%':'{':'#':xs) = ('%':) . ('{':) . ('#':) <$> rest xs
processClang ('%':'{':'$':xs) = ('%':) . ('{':) . ('$':) <$> rest xs
processClang ('%':'{':xs)     = ('%':) . ('{':) <$> rest xs
processClang (x:xs)           = (x:) <$> processClang xs
processClang []               = pure []
