{-# LANGUAGE LambdaCase #-}

-- | Küçük bir yerleşim cebiri. Bir 'group' satıra sığıyorsa tek satırda,
-- sığmıyorsa ya da içinde zorunlu kırma varsa kırılarak yazılır.
module Language.ATS.Format.Doc ( Doc
                               , text
                               , lineComment
                               , line
                               , softline
                               , hardline
                               , ensureLine
                               , blank
                               , raw
                               , nest
                               , align
                               , group
                               , leading
                               , ifBreak
                               , render
                               , isEmpty
                               , forced
                               , hang
                               , breakParent
                               , flatten
                               , flatWidth
                               ) where

data Doc
    = Nil
    | Text String
    | LineComment String -- ^ ardından satır sonu zorunludur
    | Line String        -- ^ düz kipte verilen metin, kırık kipte satır sonu
    | Hard
    | Ensure             -- ^ satır boş değilse satır sonu
    | Blank Int          -- ^ en az bu kadar boş satır
    | Raw Int String     -- ^ kendi satırında, verilen sütunda
    | Cat Doc Doc
    | Nest Int Doc
    | Align Doc
    | Group Bool Doc     -- ^ içinde zorunlu kırma var mı
    | IfBreak Doc Doc
    | Hang Int (Maybe Int) Doc -- ^ @=@ ya da @=>@ sonrası gövde (girinti; baş aynı satırda kalabiliyorsa ek girintisi)
    | BreakParent        -- ^ içinde bulunduğu grubu kırar
    | Leading Doc        -- ^ bir token'ın önündeki yorumlar; grubun dışına alınır

instance Semigroup Doc where
    Nil <> b = b
    a <> Nil = a
    a <> b = Cat a b

instance Monoid Doc where
    mempty = Nil

text :: String -> Doc
text "" = Nil
text s  = Text s

lineComment :: String -> Doc
lineComment = LineComment

line, softline, hardline, ensureLine :: Doc
line = Line " "
softline = Line ""
hardline = Hard
ensureLine = Ensure

blank :: Int -> Doc
blank n
    | n <= 0 = Nil
    | otherwise = Blank n

raw :: Int -> String -> Doc
raw = Raw

nest :: Int -> Doc -> Doc
nest _ Nil = Nil
nest i d   = Nest i d

align :: Doc -> Doc
align = Align

leading :: Doc -> Doc
leading Nil = Nil
leading d   = Leading d

-- | Grubun başındaki ve sonundaki yorumlar dışarıda kalır; yoksa her yorumlu
-- bildirim tek satıra sığsa da kırılırdı.
group :: Doc -> Doc
group d = case hoist d of
    (before, rest) -> let (body, comment) = splitTail rest in before <> Group (forced body) body <> comment
    where
        hoist = \case
            Leading a -> (Leading a, Nil)
            Cat a b -> case hoist a of
                (before, Nil) -> let (before', rest) = hoist b in (before <> before', rest)
                (before, rest) -> (before, rest <> b)
            Nest i a -> let (before, rest) = hoist a in (Nest i before, nest i rest)
            other -> (Nil, other)

ifBreak :: Doc -> Doc -> Doc
ifBreak = IfBreak

-- | rustfmt'ın atama kuralı: aynı satıra sığıyorsa orada; sığmıyor ama alt
-- satıra sığıyorsa orada; ikisi de değilse ve gövde bir çağrıysa çağrının adı
-- aynı satırda kalıp argümanlar açılır.
hang :: Int -> Maybe Int -> Doc -> Doc
hang indent hug d = let (body, comment) = splitTail d in Hang indent hug body <> comment

breakParent :: Doc
breakParent = BreakParent

-- | Sondaki satır yorumunu ayırır: ifadenin sonundaki yorum onu kırmamalı. Yorum
-- yazım sırasında yine aynı yerdedir; yalnız kırma kararına katılmaz.
splitTail :: Doc -> (Doc, Doc)
splitTail d = case d of
    Cat a b
        | isEmpty b -> splitTail a
        | otherwise -> let (b', c) = splitTail b in (a <> b', c)
    Nest n a -> let (a', c) = splitTail a in (Nest n a', c)
    Align a -> let (a', c) = splitTail a in (Align a', c)
    LineComment _ -> (Nil, d)
    _ -> (d, Nil)

-- | Bütün kırma noktalarını kaldırır.
flatten :: Doc -> Doc
flatten = \case
    Line s -> Text s
    Cat a b -> flatten a <> flatten b
    Nest _ a -> flatten a
    Align a -> flatten a
    Group _ a -> flatten a
    IfBreak _ f -> flatten f
    Hang _ _ a -> Text " " <> flatten a
    Leading a -> Leading a
    other -> other

-- | Tek satırda yazılırsa uzunluk; zorunlu kırma içeriyorsa 'Nothing'.
flatWidth :: Doc -> Maybe Int
flatWidth whole
    | forced d = Nothing
    | otherwise = Just (count (flatten d))
    where
        d = fst (splitTail whole)
        count = \case
            Text s -> length s
            Cat a b -> count a + count b
            _ -> 0

isEmpty :: Doc -> Bool
isEmpty Nil = True
isEmpty _   = False

-- | Zorunlu kırma içeriyor mu. İç gruplarda saklanan sonuç kullanılır.
forced :: Doc -> Bool
forced d = case d of
    Hard          -> True
    Ensure        -> True
    Blank _       -> True
    Raw _ _       -> True
    LineComment _ -> True
    Text s        -> '\n' `elem` s
    Cat a b       -> forced a || forced b
    Nest _ a      -> forced a
    Align a       -> forced a
    Group f _     -> f
    IfBreak _ f   -> forced f
    Hang _ _ a    -> forced a
    BreakParent   -> True
    Leading a     -> forced a
    Nil           -> False
    Line _        -> False

data Mode = Flat | Break
    deriving (Eq)

data Out = Out
    { column  :: Int
    , pending :: Maybe Int -- ^ satır başında henüz yazılmamış girinti
    , gap     :: String    -- ^ henüz yazılmamış boşluk; satır sonunda atılır
    , mustEnd :: Bool      -- ^ satır sonu yorumu yazıldı
    , blanks  :: Int       -- ^ sondaki boş satır sayısı
    , started :: Bool
    }

render :: Int -> Doc -> String
render width doc = go (Out 0 (Just 0) "" False 0 False) [(0, Break, doc)]
    where
        go _ [] = ""
        go st ((i, m, d):rest) = case d of
            Nil -> go st rest
            Cat a b -> go st ((i, m, a) : (i, m, b) : rest)
            Nest j a -> go st ((i + j, m, a) : rest)
            Align a -> go st ((current st, m, a) : rest)
            Text s -> emit False st i s rest
            LineComment s -> emit True st i s rest
            Line flat -> case m of
                Flat -> emit False st i flat rest
                Break -> newline st i rest
            Hard -> newline st i rest
            Ensure -> case pending st of
                Just _ -> go st { pending = Just i } rest
                Nothing -> newline st i rest
            Blank n -> blankLines st i n rest
            Raw col s ->
                let prefix = case pending st of
                        Just _  -> ""
                        Nothing -> "\n"
                in prefix ++ replicate col ' ' ++ s
                    ++ go st { column = col + length s, pending = Nothing, gap = "", mustEnd = True, blanks = 0, started = True } rest
            Group isForced a
                | not isForced, fits (width - current st) ((i, Flat, a) : rest) -> go st ((i, Flat, a) : rest)
                | otherwise -> go st ((i, Break, a) : rest)
            IfBreak b f -> go st ((i, m, case m of Break -> b; Flat -> f) : rest)
            Leading a -> go st ((i, m, a) : rest)
            BreakParent -> go st rest
            Hang j hug a
                | m == Flat -> go st ((i, Flat, Text " " <> a) : rest)
                | not (forced a), fits (width - current st - 1) ((i, Flat, a) : rest) ->
                    go st ((i, Flat, Text " " <> a) : rest)
                | not (forced a), fits (width - (i + j)) ((i + j, Flat, a) : rest) ->
                    go st ((i + j, Break, Hard) : (i + j, Flat, a) : rest)
                | Just extra <- hug -> go st ((i + extra, Break, Text " " <> a) : rest)
                | otherwise -> go st ((i + j, Break, Hard <> a) : rest)

        current st = maybe (column st + length (gap st)) id (pending st)

        emit comment st i s rest
            | null s = go st rest
            | all (== ' ') s = case pending st of
                Just _  -> go st rest
                Nothing -> go st { gap = s } rest
            -- satır sonu yorumundan sonra metin aynı satıra yazılamaz
            | mustEnd st = "\n" ++ emit comment st { mustEnd = False, pending = Just i, column = 0, gap = "", blanks = 0 } i s rest
            | otherwise =
                let (pad, col, body) = case pending st of
                        Just ind -> (replicate ind ' ', ind, dropWhile (== ' ') s)
                        Nothing  -> (gap st, column st + length (gap st), s)
                    trimmed = reverse (dropWhile (== ' ') (reverse body))
                    after = replicate (length body - length trimmed) ' '
                    end = case break (== '\n') (reverse trimmed) of
                        (lastRev, _:_) -> length lastRev
                        _              -> col + length trimmed
                in pad ++ trimmed ++ go st { column = end, pending = Nothing, gap = after, mustEnd = comment, blanks = 0, started = True } rest

        newline st i rest =
            let blankCount = case pending st of
                    Just _  -> blanks st + 1
                    Nothing -> 0
            in "\n" ++ go st { pending = Just i, column = 0, gap = "", mustEnd = False, blanks = blankCount } rest

        blankLines st i n rest
            | not (started st) = go st rest
            | otherwise =
                let (prefix, have) = case pending st of
                        Just _  -> ("", blanks st)
                        Nothing -> ("\n", 0)
                    extra = max 0 (n - have)
                in prefix ++ replicate extra '\n' ++ go st { pending = Just i, column = 0, gap = "", blanks = have + extra, mustEnd = False } rest

        -- ilk satırın sonuna kadar sığıyor mu
        fits :: Int -> [(Int, Mode, Doc)] -> Bool
        fits w _ | w < 0 = False
        fits _ [] = True
        fits w ((i, m, d):rest) = case d of
            Nil -> fits w rest
            Cat a b -> fits w ((i, m, a) : (i, m, b) : rest)
            Nest j a -> fits w ((i + j, m, a) : rest)
            Align a -> fits w ((i, m, a) : rest)
            Text s -> case break (== '\n') s of
                (a, []) -> fits (w - length a) rest
                (a, _)  -> w >= length a
            LineComment _ -> True -- yorum genişliğe sayılmaz
            Line flat -> case m of
                Flat -> fits (w - length flat) rest
                Break -> True
            Hard -> True
            Ensure -> True
            Blank _ -> True
            Raw _ _ -> True
            Group isForced a -> fits w ((i, if isForced then Break else m, a) : rest)
            IfBreak b f -> fits w ((i, m, case m of Break -> b; Flat -> f) : rest)
            Leading a -> fits w ((i, m, a) : rest)
            BreakParent -> fits w rest
            Hang _ _ a -> case m of
                Flat -> fits (w - 1) ((i, Flat, a) : rest)
                Break -> True
