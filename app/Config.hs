{-# LANGUAGE LambdaCase #-}

-- | Yapılandırma: ayar tablosu, @.atsfmt.toml@ dosyalarının aranması ve okunması.
-- Her yapılandırma dosyası bir kez okunur (ve bilinmeyen anahtarlar bir kez
-- bildirilir).
module Config ( Config (..)
              , Setting (..)
              , defaults
              , settings
              , documented
              , override
              , cachedLoader
              , loadPath
              , isList
              ) where

import           Control.Applicative ((<|>))
import           Control.Monad       (filterM, foldM)
import           Data.IORef          (modifyIORef', newIORef, readIORef)
import           Data.List           (intercalate, stripPrefix)
import qualified Data.Map            as M
import           Data.Maybe          (fromMaybe)
import qualified Data.Text           as T
import qualified Data.Text.IO        as TIO
import           Language.ATS.Format (ColonSpacing (..), NestedCase (..),
                                      Position (..), Style (..), defaultStyle)
import           System.Directory    (XdgDirectory (XdgConfig),
                                      doesDirectoryExist, doesFileExist,
                                      getHomeDirectory, getXdgDirectory)
import           System.FilePath     (takeDirectory, (</>))
import           System.IO           (hPutStrLn, stderr)
import qualified Toml
import           Text.Read           (readMaybe)

data Config = Config
    { style            :: Style
    , clangFormat      :: Bool
    , syntaxCheck      :: Bool     -- ^ biçimlendirmeden önce derleyiciye çözümlet
    , extensions       :: [String] -- ^ dizin taramasında alınan uzantılar
    , ignore           :: [String] -- ^ dizin taramasında atlanan desenler
    , ignoreBase       :: Maybe FilePath -- ^ @/@ içeren desenlerin göreli olduğu dizin
    , respectGitignore :: Bool
    , includeHidden    :: Bool
    } deriving (Eq)

defaults :: Config
defaults = Config defaultStyle False True ["dats", "sats", "hats"] [] Nothing True False

data Setting = Setting
    { sName    :: String
    , sValues  :: String -- ^ alabileceği değerler
    , sHelp    :: String
    , sCurrent :: Config -> String -- ^ TOML yazımı
    , sApply   :: String -> Config -> Maybe Config
    , sList    :: Bool -- ^ değeri virgülle ayrılan bir liste
    }

setting :: String -> String -> String -> (Config -> String) -> (String -> Config -> Maybe Config) -> Setting
setting name values help current apply = Setting name values help current apply False

-- | Biçimlendiriciye değil @atsfmt@'e ait bir evet/hayır ayarı.
toolFlag :: String -> String -> (Config -> Bool) -> (Bool -> Config -> Config) -> Setting
toolFlag name help get put = setting name "true, false" help (bool . get) $ \v c ->
    (`put` c) <$> lookup v booleans

-- | Dizgi listesi: TOML'da dizi, @--config@'te virgülle ayrılmış.
strings :: String -> String -> String -> (Config -> [String]) -> ([String] -> Config -> Config) -> Setting
strings name values help get put =
    Setting name values help (\c -> "[" ++ intercalate ", " (map show (get c)) ++ "]")
        (\v c -> Just (put (filter (not . null) (commas v)) c)) True
    where
        commas s = case break (== ',') s of
            (a, _:more) -> a : commas more
            (a, [])     -> [a]

-- | "dats", ".dats" ve "*.dats" aynı uzantıdır.
bareExtension :: String -> String
bareExtension e = fromMaybe e (stripPrefix "*." e <|> stripPrefix "." e)

number :: String -> String -> (Style -> Int) -> (Int -> Style -> Style) -> Setting
number name help get put = setting name "a non-negative integer" help (show . get . style) $ \v c ->
    case readMaybe v of
        Just n | n >= 0 -> Just c { style = put n (style c) }
        _               -> Nothing

flag :: String -> String -> (Style -> Bool) -> (Bool -> Style -> Style) -> Setting
flag name help get put = setting name "true, false" help (bool . get . style) $ \v c ->
    (\b -> c { style = put b (style c) }) <$> lookup v booleans

choice :: Eq a => String -> String -> [(String, a)] -> (Style -> a) -> (a -> Style -> Style) -> Setting
choice name help table get put = setting name (intercalate ", " [ show k | (k, _) <- table ]) help current $ \v c ->
    (\x -> c { style = put x (style c) }) <$> lookup v table
    where current c = concat [ show k | (k, x) <- table, x == get (style c) ]

bool :: Bool -> String
bool b = if b then "true" else "false"

booleans :: [(String, Bool)]
booleans = [("true", True), ("false", False)]

-- | Bütün ayarlar. @--print-config@ ve @--help=config@ buradan üretilir; yeni
-- ayar buraya eklenir.
settings :: [Setting]
settings =
    [ number "width" "Line width to aim for; lines that cannot be broken stay longer"
        maxWidth (\x s -> s { maxWidth = x })
    , number "indent" "Spaces per indentation level"
        indentWidth (\x s -> s { indentWidth = x })
    , number "blank-lines-upper-bound" "Consecutive blank lines kept from the source, at most"
        blankUpper (\x s -> s { blankUpper = x })
    , number "blank-lines-lower-bound" "Blank lines between top-level declarations, at least"
        blankLower (\x s -> s { blankLower = x })
    , number "blank-lines-between-groups" "Blank lines, at least, around function definitions, datatypes and blocks, and between groups of signatures, values, types and imports; 0 to keep the source as it is"
        blankGroups (\x s -> s { blankGroups = x })
    , choice "colon-spacing" "`x: t`, `x : t` or `x:t` (binders in {} and [] stay compact)"
        [("after", ColonAfter), ("both", ColonBoth), ("none", ColonNone)]
        colonSpacing (\x s -> s { colonSpacing = x })
    , flag "space-before-params" "`fun f (x)` rather than `fun f(x)`"
        spaceBeforeParams (\x s -> s { spaceBeforeParams = x })
    , flag "space-before-args" "`f (x)` rather than `f(x)` in calls and patterns"
        spaceBeforeArgs (\x s -> s { spaceBeforeArgs = x })
    , choice "arithmetic-spacing" "`i+1` or `i + 1`"
        [("compact", False), ("spaced", True)]
        spaceArithmetic (\x s -> s { spaceArithmetic = x })
    , choice "comma-style" "Where the commas go when a list is broken over lines"
        [("leading", Leading), ("trailing", Trailing)]
        commaStyle (\x s -> s { commaStyle = x })
    , choice "list-layout" "A list that does not fit: first all items on one indented line, or one item per line at once"
        [("fill", True), ("one-per-line", False)]
        listFill (\x s -> s { listFill = x })
    , number "short-list-item-width" "Lists of constants no wider than this are packed several to a line, and a line comment ends the line (data tables); 0 writes them like other lists"
        shortItemWidth (\x s -> s { shortItemWidth = x })
    , choice "proof-bar" "In a broken `(pf | x, y)` list: keep proofs on the line of the first value, or break at `|` like at a comma"
        [("same-line", True), ("break", False)]
        proofBarSameLine (\x s -> s { proofBarSameLine = x })
    , number "case-arm-indent" "Indentation of `|` relative to a `case` that starts its line"
        caseArmIndent (\x s -> s { caseArmIndent = x })
    , flag "case-on-new-line" "Start a `case` body on the line after `=`"
        caseOnNewLine (\x s -> s { caseOnNewLine = x })
    , number "case-arm-indent-after-opener" "Indentation of `|` when `case` follows `=` on the same line"
        caseArmAfterOpener (\x s -> s { caseArmAfterOpener = x })
    , flag "single-line-case" "Keep a `case` on one line when it fits"
        singleLineCase (\x s -> s { singleLineCase = x })
    , flag "single-line-if" "Keep an `if` on one line when it fits"
        singleLineIf (\x s -> s { singleLineIf = x })
    , flag "single-line-fn" "Keep `fun f (x) = e` on one line when it fits"
        singleLineFn (\x s -> s { singleLineFn = x })
    , choice "then-position" "`then` at the start of a line, or at the end of the `if` line"
        [("leading", Leading), ("trailing", Trailing)]
        thenPosition (\x s -> s { thenPosition = x })
    , number "if-one-line-width" "An `if ... else` longer than this is broken even if it fits the line"
        ifOneLineWidth (\x s -> s { ifOneLineWidth = x })
    , flag "hang-calls" "When a call after `=` or `=>` does not fit below either, keep its name on that line"
        hangCalls (\x s -> s { hangCalls = x })
    , flag "else-if-flat" "Write `else if` chains at one level"
        elseIfFlat (\x s -> s { elseIfFlat = x })
    , flag "let-on-same-line" "`= let` rather than `let` on its own line"
        letOnSameLine (\x s -> s { letOnSameLine = x })
    , flag "single-line-in-end" "`in e end` on one line when it fits"
        singleLineInEnd (\x s -> s { singleLineInEnd = x })
    , choice "nested-case-style" "A parenthesised `case`: parentheses on their own lines, or hugging it"
        [("block", Block), ("compact", Compact)]
        nestedCase (\x s -> s { nestedCase = x })
    , choice "datatype-style" "Constructors of a `datatype`"
        [("one-line-if-fits", True), ("one-per-line", False)]
        datatypeOneLine (\x s -> s { datatypeOneLine = x })
    , choice "record-type-style" "Fields of a record type in `typedef`, `vtypedef`, `assume` and the like"
        [("one-line-if-fits", True), ("one-per-line", False)]
        recordTypeOneLine (\x s -> s { recordTypeOneLine = x })
    , flag "keyword-on-own-line" "Put `fun` and `implement` on a line of their own"
        keywordOwnLine (\x s -> s { keywordOwnLine = x })
    , flag "where-brace-on-new-line" "Put the `{` of `where` on its own line"
        whereBraceOwnLine (\x s -> s { whereBraceOwnLine = x })
    , setting "where-indent" "a non-negative integer, \"indent\"" "Indentation inside `where { }`; \"indent\" follows `indent`"
        (maybe "\"indent\"" show . whereIndent . style) $ \v c ->
            case (v, readMaybe v) of
                ("indent", _)       -> Just c { style = (style c) { whereIndent = Nothing } }
                (_, Just n) | n >= 0 -> Just c { style = (style c) { whereIndent = Just n } }
                _                   -> Nothing
    , flag "indent-local" "Indent declarations inside `local ... in ... end`"
        indentLocal (\x s -> s { indentLocal = x })
    , toolFlag "syntax-check" "Let the ATS2 compiler (patsopt) parse each file; refuse files with syntax errors"
        syntaxCheck (\x c -> c { syntaxCheck = x })
    , toolFlag "clang-format" "Run clang-format on embedded C blocks (%{ ... %}); it must be on PATH"
        clangFormat (\x c -> c { clangFormat = x })
    , strings "extensions" "a list of file extensions, any of \"dats\", \"sats\", \"hats\", \"cats\", \"ats\" or your own"
        "File extensions picked up when a directory is formatted"
        extensions (\x c -> c { extensions = map bareExtension x })
    , strings "ignore" "a list of name or path patterns, e.g. \"vendor\", \"build/\", \"*_gen.dats\", \"tests/fixtures\""
        "Patterns skipped when a directory is formatted: without `/` a name at any depth, with `/` a path below the config file; `*`, `**`, `?`"
        ignore (\x c -> c { ignore = x })
    , toolFlag "respect-gitignore" "Skip what git ignores when a directory is formatted (inside a git repository)"
        respectGitignore (\x c -> c { respectGitignore = x })
    , toolFlag "include-hidden" "Also search entries whose name starts with a dot (never `.git`)"
        includeHidden (\x c -> c { includeHidden = x })
    ]

-- | Verilen ayarları açıklaması, alabileceği değerler ve varsayılanıyla yazar.
documented :: [Setting] -> Config -> String
documented which c = intercalate "\n"
    [ unlines [ "# " ++ sHelp s, "# Values: " ++ sValues s ++ ". Default: " ++ sCurrent s defaults, sName s ++ " = " ++ sCurrent s c ]
    | s <- which ]

find :: String -> Maybe Setting
find name = case [ s | s <- settings, sName s == name ] of
    (s:_) -> Just s
    []    -> Nothing

isList :: String -> Bool
isList = maybe False sList . find

-- | @--config key=val@. Komut satırından verilen @ignore@ desenleri taranan
-- dizine göredir.
override :: Config -> String -> Maybe Config
override c pair = case break (== '=') pair of
    (name, '=':v) -> rebase name <$> (find name >>= \s -> sApply s v c)
    _             -> Nothing
    where
        rebase "ignore" new = new { ignoreBase = Nothing }
        rebase _ new        = new

fileNames :: [FilePath]
fileNames = [".atsfmt.toml", "atsfmt.toml"]

inDirectory :: FilePath -> IO [FilePath]
inDirectory d = filterM doesFileExist (map (d </>) fileNames)

ancestors :: FilePath -> [FilePath]
ancestors d
    | takeDirectory d == d = [d]
    | otherwise = d : ancestors (takeDirectory d)

firstIn :: [FilePath] -> IO (Maybe FilePath)
firstIn = \case
    []     -> pure Nothing
    (d:ds) -> inDirectory d >>= \case
        (f:_) -> pure (Just f)
        []    -> firstIn ds

-- | rustfmt'ın arama sırası: dosyanın dizini ve üstleri, ev dizini, kullanıcı
-- yapılandırma dizini.
locate :: FilePath -> IO (Maybe FilePath)
locate dir = do
    home <- getHomeDirectory
    xdg <- getXdgDirectory XdgConfig "atsfmt"
    firstIn (ancestors dir ++ [home, xdg])

-- | Bir dizin için geçerli yapılandırmayı veren, okuduklarını saklayan işlev.
cachedLoader :: IO (FilePath -> IO (Either String Config))
cachedLoader = do
    seen <- newIORef M.empty
    pure $ \dir -> locate dir >>= \case
        Nothing -> pure (Right defaults)
        Just path -> readIORef seen >>= \known -> case M.lookup path known of
            Just loaded -> pure loaded
            Nothing -> do
                loaded <- readConfig path
                modifyIORef' seen (M.insert path loaded)
                pure loaded

-- | @--config-path@: bir dosya ya da yukarı doğru aranacak bir dizin.
loadPath :: FilePath -> FilePath -> IO (Either String Config)
loadPath given absolute = do
    isFile <- doesFileExist absolute
    isDir <- doesDirectoryExist absolute
    found <- if isFile
        then pure (Just absolute)
        else if isDir then firstIn (ancestors absolute) else pure Nothing
    maybe (pure (Left ("Error: unable to find a config file for the given path: `" ++ given ++ "`"))) readConfig found

readConfig :: FilePath -> IO (Either String Config)
readConfig path = do
    contents <- TIO.readFile path
    case Toml.decode contents :: Toml.Result String (M.Map T.Text Toml.Value) of
        Toml.Failure es -> pure (Left ("Could not parse TOML: " ++ path ++ ": " ++ intercalate "\n" es))
        Toml.Success _ table -> foldM apply (Right defaults) (M.toList table)
    where
        apply (Left e) _ = pure (Left e)
        apply (Right c) (key, v) = case find (T.unpack key) of
            Nothing -> do
                hPutStrLn stderr ("Warning: Unknown configuration option `" ++ T.unpack key ++ "`")
                pure (Right c)
            Just s -> pure $ maybe (invalid s) (Right . based s) (valueOf s v >>= \x -> sApply s x c)
        based s new
            | sName s == "ignore" = new { ignoreBase = Just (takeDirectory path) }
            | otherwise = new
        valueOf s v
            | sList s = case v of
                Toml.List' _ items -> intercalate "," <$> traverse text items
                _                  -> Nothing
            | otherwise = plain v
        text = \case
            Toml.Text' _ t -> Just (T.unpack t)
            _              -> Nothing
        invalid s = Left ("Could not parse TOML: " ++ path ++ ": invalid value for `" ++ sName s ++ "`, expected " ++ sValues s)
        plain = \case
            Toml.Integer' _ n -> Just (show n)
            Toml.Bool' _ b    -> Just (bool b)
            Toml.Text' _ t    -> Just (T.unpack t)
            _                 -> Nothing
