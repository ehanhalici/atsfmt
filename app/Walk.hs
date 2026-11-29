{-# LANGUAGE LambdaCase #-}

-- | Dizin taraması: @rustfmt@ için @cargo fmt@'in yaptığı dosya toplama işi.
--
-- Atlananlar: noktayla başlayanlar, git'in yok saydıkları, @ignore@ desenleri ve
-- sembolik bağlar. Her dizinde o dizin için geçerli yapılandırma kullanılır.
module Walk ( collect
            ) where

import           Config             (Config (..))
import           Control.Exception  (IOException, try)
import           Control.Monad      (filterM)
import           Data.List          (isPrefixOf, sort)
import           Data.Maybe         (fromMaybe)
import           GHC.IO.Exception   (IOException (ioe_description))
import           System.Directory   (doesDirectoryExist, doesPathExist,
                                     listDirectory, pathIsSymbolicLink)
import           System.Environment (getEnvironment)
import           System.Exit        (ExitCode (..))
import           System.FilePath    (makeRelative, splitDirectories,
                                     takeDirectory, takeExtension, takeFileName,
                                     (</>))
import           System.Process     (CreateProcess (..), proc,
                                     readCreateProcessWithExitCode)

-- | @collect load root@: @root@ altında biçimlendirilecek dosyalar (sıralı) ve
-- taranamayan yerler için hata iletileri.
collect :: (FilePath -> IO (Either String Config)) -> FilePath -> IO ([FilePath], [String])
collect load root = do
    -- doğrudan verilen dizin yok sayılmış olsa da taranır
    useGit <- not <$> rootIgnored root
    walk useGit root
    where
        walk useGit dir = load dir >>= \case
            Left e -> pure ([], [e])
            Right config -> try (listDirectory dir) >>= \case
                Left e -> pure ([], ["Error: " ++ dir ++ ": " ++ ioe_description e])
                Right names -> do
                    candidates <- wanted config dir (sort names)
                    ignored <- if useGit && respectGitignore config
                        then gitIgnored dir (map fst candidates)
                        else pure (Right [])
                    case ignored of
                        Left e -> pure ([], [e])
                        Right skip -> do
                            results <- traverse (visit useGit dir) [ c | c <- candidates, fst c `notElem` skip ]
                            pure (concatMap fst results, concatMap snd results)

        visit useGit dir (name, isDir)
            | isDir = walk useGit (dir </> name)
            | otherwise = pure ([dir </> name], [])

        -- ad, uzantı ve desen süzgeçleri; (ad, dizin mi)
        wanted config dir names = do
            let visible n = n /= ".git" && (includeHidden config || not ("." `isPrefixOf` n))
            real <- filterM (fmap not . pathIsSymbolicLink . (dir </>)) (filter visible names)
            typed <- traverse (\n -> (,) n <$> doesDirectoryExist (dir </> n)) real
            let base = fromMaybe root (ignoreBase config)
                skipped (n, isDir) = any (matches isDir (makeRelative base (dir </> n))) (ignore config)
                ofType (n, isDir) = isDir || drop 1 (takeExtension n) `elem` extensions config
            pure [ c | c <- typed, ofType c, not (skipped c) ]

-- | @/@ içermeyen desen yalnız ada, içeren desen göreli yolun tamamına uyar.
-- Sondaki @/@ yalnız dizinleri seçer.
matches :: Bool -> FilePath -> String -> Bool
matches isDir relative pattern
    | dirOnly && not isDir = False
    | '/' `notElem` body = glob body (takeFileName relative)
    | otherwise = path (segments (dropWhile (== '/') body)) (splitDirectories relative)
    where
        dirOnly = take 1 (reverse pattern) == "/"
        body = if dirOnly then init pattern else pattern
        segments s = case break (== '/') s of
            (a, _:more) -> a : segments more
            (a, [])     -> [a]
        path [] rest = null rest
        path ("**":ps) rest = path ps rest || (not (null rest) && path ("**" : ps) (drop 1 rest))
        path (p:ps) (r:rs) = glob p r && path ps rs
        path _ [] = False

-- | @*@ ve @?@ ile ad eşleme.
glob :: String -> String -> Bool
glob [] s          = null s
glob ('*':ps) s    = glob ps s || (not (null s) && glob ('*' : ps) (drop 1 s))
glob ('?':ps) (_:s) = glob ps s
glob (p:ps) (c:s)  = p == c && glob ps s
glob _ []          = False

inRepository :: FilePath -> IO Bool
inRepository dir = do
    here <- doesPathExist (dir </> ".git")
    if here || takeDirectory dir == dir
        then pure here
        else inRepository (takeDirectory dir)

-- | @git check-ignore@; @GIT_DIR@ gibi değişkenler depoyu değiştirmesin.
checkIgnore :: FilePath -> [String] -> String -> IO (Either IOException (ExitCode, String, String))
checkIgnore dir arguments input = do
    environment <- getEnvironment
    let clean = [ v | v@(name, _) <- environment, name `notElem` ["GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE", "GIT_COMMON_DIR"] ]
        command = (proc "git" ("-C" : dir : "check-ignore" : arguments)) { env = Just clean }
    try (readCreateProcessWithExitCode command input)

-- | Verilen adlardan git'in yok saydıkları. Depo içinde git çalışmazsa hata:
-- neyin yok sayıldığı bilinmeden dosya yazılmaz.
gitIgnored :: FilePath -> [String] -> IO (Either String [String])
gitIgnored _ [] = pure (Right [])
gitIgnored dir names = inRepository dir >>= \case
    False -> pure (Right [])
    True -> checkIgnore dir ["-z", "--stdin"] (concatMap (\n -> "./" ++ n ++ "\0") names) >>= \case
        Left e -> pure (failed ("cannot run git: " ++ ioe_description e))
        Right (ExitSuccess, out, _) -> pure (Right (map (drop 2) (zeros out)))
        Right (ExitFailure 1, _, _) -> pure (Right [])
        Right (_, _, err) -> pure (failed (takeWhile (/= '\n') err))
    where
        failed why = Left ("Error: cannot read .gitignore for `" ++ dir ++ "`: " ++ why
                           ++ " (use --config respect-gitignore=false to search anyway)")
        zeros s = case break (== '\0') s of
            ("", "")     -> []
            (a, _:more) -> a : zeros more
            (a, [])     -> [a]

rootIgnored :: FilePath -> IO Bool
rootIgnored root = inRepository parent >>= \case
    False -> pure False
    True -> checkIgnore parent ["-q", "./" ++ takeFileName root] "" >>= \case
        Right (ExitSuccess, _, _) -> pure True
        _ -> pure False
    where parent = takeDirectory root
