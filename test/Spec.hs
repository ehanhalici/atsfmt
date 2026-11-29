{-# LANGUAGE ScopedTypeVariables #-}
-- vim: syntax=hspec

-- Golden testler: her kaynak dosya yazdırılır ve yanındaki .out ile karşılaştırılır.
-- 
import           Control.Monad    (forM, forM_)
import           Data.List        (isSuffixOf, sort)
import           Language.ATS.Format (defaultStyle, formatATS)
import           System.Directory (doesFileExist, listDirectory)
import           Test.Hspec

isATS :: FilePath -> Bool
isATS x = any (`isSuffixOf` x) [".ats", ".dats", ".sats", ".hats", ".cats"]

goldenOf :: FilePath -> FilePath
goldenOf = (++ ".out") . reverse . drop 1 . dropWhile (/= '.') . reverse

-- | atsfmt'in varsayılan biçimlendirmesi; reddedilirse 'Nothing'.
render :: String -> Maybe String
render = either (const Nothing) Just . formatATS defaultStyle

-- | İkinci biçimlendirme çıktıyı değiştirmemeli.
stable :: String -> Bool
stable out = render out == Just out

main :: IO ()
main = do
    files <- fmap concat . forM ["test/golden", "test/golden/upstream", "test/golden/upstream/stdlib", "test/golden/upstream/stdlib/DATS"] $ \d ->
        map ((d ++ "/") ++) . sort . filter isATS <$> listDirectory d
    hspec $ describe "pretty-print" $
        forM_ files $ \f ->
            it f $ do
                src <- readFile f
                has <- doesFileExist (goldenOf f)
                if has
                    then do
                        expected <- readFile (goldenOf f)
                        render src `shouldBe` Just expected
                        expected `shouldSatisfy` stable
                    else pendingWith "no golden file"
