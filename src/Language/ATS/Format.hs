-- | ATS2 biçimlendirici. Kodun token'larına ve yorumlarına dokunmaz; yalnız
-- satır kırma, girinti ve boşlukları yeniden kurar.
module Language.ATS.Format ( formatATS
                           , formatUnchecked
                           , FormatError (..)
                           , Style (..)
                           , ColonSpacing (..)
                           , Position (..)
                           , NestedCase (..)
                           , defaultStyle
                           ) where

import           Language.ATS.Format.Doc   (render)
import           Language.ATS.Format.Rules (layout)
import           Language.ATS.Format.Style
import           Language.ATS.Format.Token
import           Language.ATS.Format.Tree  (declarationKeywords, parseTree)

-- | Çıktı token ya da yorum kaybedecekti (beklenen, bulunan).
data FormatError = Changed String String

-- | Sözdizimini denetlemez; bu derleyicinin işidir.
formatATS :: Style -> String -> Either FormatError String
formatATS style src = do
    let out = formatUnchecked style src
    same (codeTexts src) (codeTexts out)
    same (commentTexts src) (commentTexts out)
    pure out
    where
        same (x:xs) (y:ys)
            | x == y = same xs ys
            | otherwise = Left (Changed x y)
        same [] [] = Right ()
        same (x:_) [] = Left (Changed x "<end of file>")
        same [] (y:_) = Left (Changed "<end of file>" y)

-- | Güvence denetimleri olmadan yerleşim; testler ve hata ayıklama için.
formatUnchecked :: Style -> String -> String
formatUnchecked style src = finish (render (maxWidth style) (layout style items eof))
    where
        (items, eof) = parseTree (adopt (tokenize src))
        finish s = reverse (dropWhile (== '\n') (reverse s)) ++ "\n"

-- | Bir bildirimin sonuna yazılmış ama ardından aynı satırda yeni bildirim
-- gelen yorum, sonraki bildirimindir.
adopt :: [Tok] -> [Tok]
adopt (a:b:rest)
    | tText b `elem` declarationKeywords, (kept, moved@(_:_)) <- break cInline (tTrailing a) =
        a { tTrailing = kept } : adopt (b { tLeading = moved ++ tLeading b } : rest)
    | otherwise = a : adopt (b : rest)
adopt ts = ts
