-- | Sözdizimi denetimi ATS2 derleyicisine bırakılır. @patsopt --depgen@ dosyayı
-- yalnız çözümler; @staload@ ve @#include@ edilenleri ve tipleri aramaz.
module Syntax ( findCompiler
              , parseSource
              , parseFiles
              , singleMode
              ) where

import           Data.List          (intercalate, isInfixOf)
import           System.Directory   (doesFileExist, findExecutable)
import           System.Environment (lookupEnv)
import           System.Exit        (ExitCode (..))
import           System.FilePath    (takeExtension, (</>))
import           System.Process     (readProcessWithExitCode)

-- | @patsopt@: önce @PATH@'te, sonra @$PATSHOME/bin@'de.
findCompiler :: IO (Maybe FilePath)
findCompiler = findExecutable "patsopt" >>= \found -> case found of
    Just path -> pure (Just path)
    Nothing -> lookupEnv "PATSHOME" >>= \home -> case home of
        Just dir | not (null dir) -> do
            let path = dir </> "bin" </> "patsopt"
            exists <- doesFileExist path
            pure (if exists then Just path else Nothing)
        _ -> pure Nothing

-- | Dosyanın çözümlenebileceği kipler. @.hats@ parçaları hem dinamik hem statik
-- bağlamda @#include@ edilebilir; türü bilinmeyenler de ikisiyle denenir.
modes :: FilePath -> [String]
modes name = case takeExtension name of
    ".sats" -> ["-s"]
    ".dats" -> ["-d"]
    _       -> ["-d", "-s"]

-- | Kipi adından belli olan dosya.
singleMode :: FilePath -> Bool
singleMode = (== 1) . length . modes

-- | Kaynağı denetler: sorun yoksa 'Nothing', varsa derleyicinin iletisi.
-- @name@ iletilerde kullanılır ve kipi belirler.
parseSource :: FilePath -> FilePath -> String -> IO (Maybe String)
parseSource compiler name src = go (modes name) Nothing
    where
        go [] problem = pure problem
        go (mode:others) problem = do
            (code, _, err) <- readProcessWithExitCode compiler ["--depgen", mode, "/dev/stdin"] src
            case code of
                ExitSuccess -> pure Nothing
                -- birden çok kip denendiyse ilkinin iletisi gösterilir
                ExitFailure n -> go others (maybe (Just (report n err)) Just problem)

        report n err =
            let relevant = [ rename l | l <- lines err, "error" `isInfixOf` l, not ("exit(ATS)" `isInfixOf` l) ]
                shown = case relevant of
                    [] | null err -> ["patsopt exited with code " ++ show n]
                       | otherwise -> lines err
                    _ -> relevant
                hidden = length shown - limit
            in intercalate "\n" (map ("  " ++) (take limit shown ++ [ "... " ++ show hidden ++ " more" | hidden > 0 ]))

        limit = 5 :: Int

        rename l = case breakOn "/dev/stdin" l of
            Just (before, after) -> before ++ name ++ after
            Nothing              -> l

        breakOn needle = search ""
            where
                search _ "" = Nothing
                search seen s@(c:r)
                    | take (length needle) s == needle = Just (reverse seen, drop (length needle) s)
                    | otherwise = search (c : seen) r

-- | Hepsi tek süreçte, her biri ilk kipiyle çözümlenir; biri bile geçmezse
-- 'False'. Tek tek çağrıların her biri derleyicinin açılış süresini (~50 ms) öder.
parseFiles :: FilePath -> [FilePath] -> IO Bool
parseFiles compiler files = do
    let arguments = concat [ [mode, file] | file <- files, mode <- take 1 (modes file) ]
    (code, _, _) <- readProcessWithExitCode compiler ("--depgen" : arguments) ""
    pure (code == ExitSuccess)
