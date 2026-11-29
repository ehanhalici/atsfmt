{-# LANGUAGE LambdaCase #-}

-- | Token'lardan yerleşim için yeterli bir ağaç kurar: parantez grupları,
-- bildirimler ve @let@, @case@, @if@ gibi yapılar. Tip denetimi ya da tam
-- sözdizimi çözümlemesi yapmaz; hiçbir token'ı düşürmez ve yerini değiştirmez.
module Language.ATS.Format.Tree ( Term (..)
                                , Expr
                                , Part (..)
                                , Arm (..)
                                , Item (..)
                                , parseTree
                                , firstTok
                                , mapFirst
                                , lastTok
                                , termToks
                                , declarationKeywords
                                ) where

import           Language.ATS.Format.Token

data Term
    = Atom Tok
    | Group Tok [Part] (Maybe Tok)          -- ^ parantezler
    | Items Tok [Item] (Maybe Tok)          -- ^ bildirim içeren @{ }@
    | Template Tok [Term] Tok               -- ^ @<...>@ şablon argümanı ya da efekt
    | Let Tok [Item] (Maybe Tok) [Item] (Maybe Tok) -- ^ @let@/@local ... in ... end@
    | Begin Tok [Item] (Maybe Tok)
    | Case Tok Expr (Maybe Tok) [Arm]       -- ^ @case@, @try@, @ifcase@
    | If Tok Expr (Maybe Tok) Expr (Maybe (Tok, Expr))
    | Where Tok Term                        -- ^ @where { ... }@

type Expr = [Term]

-- | Grup içindeki bir parça ve onu izleyen ayırıcı (@,@ @;@ @|@).
data Part = Part Expr (Maybe Tok)

data Arm = Arm (Maybe Tok) Expr (Maybe Tok) Expr

-- | Bir bildirim ya da @;@ ile ayrılan bir ifade.
data Item = Item Expr (Maybe Tok)

declarationKeywords :: [String]
declarationKeywords =
    [ "val", "val+", "val-", "var", "fun", "fn", "fnx", "and", "implement", "implmnt", "primplmnt", "primplement"
    , "extern", "static", "staload", "dynload", "#include", "#staload", "#dynload", "typedef", "vtypedef", "viewtypedef"
    , "datatype", "datavtype", "dataviewtype", "dataprop", "dataview", "datasort", "absvtype", "absviewtype", "abstype"
    , "absview", "absprop", "abst@ype", "abst0ype", "absvt@ype", "absviewt@ype", "assume", "absimpl", "reassume"
    , "overload", "symintr", "macdef", "sortdef", "propdef", "viewdef", "stadef", "stacst", "local", "prval", "prvar"
    , "praxi", "prfun", "prfn", "castfn", "exception", "infixl", "infixr", "infix", "prefix", "postfix", "nonfix"
    , "tkindef", "typekindef", "extvar", "#symload", "symload" ]

-- | Kendisinden sonra gelen bildirim anahtar sözcüğüyle birleşenler.
prefixes :: [String]
prefixes = ["extern", "static"]

isDecl :: Tok -> Bool
isDecl t = tKind t == Word && tText t `elem` declarationKeywords

caseWords, ifWords, arrows :: [String]
caseWords = ["case", "case+", "case-", "scase", "scase+", "scase-", "ifcase", "try"]
ifWords = ["if", "sif"]
arrows = ["=>", "=>>", "=/=>", "=/=>>"]

-- | Bir ifadeyi bitiren token'lar; çağıran ek durak ekleyebilir.
closes :: Tok -> Bool
closes t = tKind t `elem` [Close, End] || tText t `elem` ["in", "end"]

parseTree :: [Tok] -> ([Item], Tok)
parseTree = go []
    where
        -- en üst düzeyde eşi olmayan kapanış, @in@ ya da @end@ olduğu gibi geçer
        go acc toks =
            let (items, rest) = parseItems toks
            in case rest of
                (t:more)
                    | tKind t == End -> (acc ++ items, t)
                    | otherwise -> go (acc ++ items ++ [Item [Atom t] Nothing]) more
                [] -> (acc ++ items, error "tokenize always ends with End")

-- | @in@, @end@, kapanış ya da dosya sonuna kadar bildirimler.
parseItems :: [Tok] -> ([Item], [Tok])
parseItems = \case
    [] -> ([], [])
    toks@(t:ts)
        | closes t -> ([], toks)
        -- "local" bildirim sözcüğüdür ama kendi bloğunu açar
        | tText t == "local" ->
            let (block, rest) = parseTerm (const False) Nothing t ts
                (more, final) = parseItems rest
            in (Item [block] Nothing : more, final)
        -- "%{ ... %}" kendi başına bir bildirimdir
        | tKind t == Extern ->
            let (more, rest) = parseItems ts
            in (Item [Atom t] Nothing : more, rest)
        | tKind t == Separator ->
            let (more, rest) = parseItems ts
            in (Item [] (Just t) : more, rest)
        | otherwise ->
            let (expr, rest) = parseExpr stop (start toks)
                (prefix, _) = startToks toks
                whole = prefix ++ expr
                (separator, rest') = case rest of
                    (s:r) | tKind s == Separator -> (Just s, r)
                    _                            -> (Nothing, rest)
                -- hiçbir token tüketilmediyse (beklenmeyen of/then/...) biri alınır
                (item, rest'') = case (whole, separator, rest') of
                    ([], Nothing, x:xs) -> (Item [Atom x] Nothing, xs)
                    _                   -> (Item whole separator, rest')
                (more, final) = parseItems rest''
            in (item : more, final)
    where
        stop x = isDecl x || tKind x == Separator
        -- bildirimin anahtar sözcüğü (ve varsa @extern@) ifadeye durak sayılmaz
        startToks (a:b:r) | tText a `elem` prefixes, isDecl b = ([Atom a, Atom b], r)
        startToks (a:r) | isDecl a, tText a /= "local" = ([Atom a], r)
        startToks r = ([], r)
        start = snd . startToks

-- | Durak token'ına kadar terimler.
parseExpr :: (Tok -> Bool) -> [Tok] -> (Expr, [Tok])
parseExpr stop = go []
    where
        go acc toks = case toks of
            [] -> (reverse acc, [])
            (t:_)
                | closes t || (stop t && not (continues acc t)) -> (reverse acc, toks)
                | tKind t == Extern, not (null acc) -> (reverse acc, toks)
            (t:ts)
                | tText t == "where", (o:more) <- ts, tText o == "{" ->
                    let (body, rest) = parseBraces o more
                    in go (Where t body : acc) rest
                | otherwise ->
                    let (term, rest) = parseTerm stop (previous acc) t ts
                    in go (term : acc) rest
        previous (a:_) = Just (lastTok a)
        previous []    = Nothing
        -- @fun@ bir fonksiyon tipi içinde de geçebilir; şimdilik yalnız gerçek durak
        continues _ _ = False

-- | @{@ ... @}@: bildirimle başlıyorsa bildirim listesi, değilse grup.
parseBraces :: Tok -> [Tok] -> (Term, [Tok])
parseBraces open ts = case ts of
    (t:_) | isDecl t ->
        let (items, rest) = parseItems ts
        in case rest of
            (c:r) | tKind c == Close -> (Items open items (Just c), r)
            _                        -> (Items open items Nothing, rest)
    _ -> parseGroup open ts

parseGroup :: Tok -> [Tok] -> (Term, [Tok])
parseGroup open = go []
    where
        go parts toks = case toks of
            (c:r) | tKind c == Close -> (Group open (reverse parts) (Just c), r)
            (c:_) | tKind c == End -> (Group open (reverse parts) Nothing, toks)
            (s:r) | isSeparator s -> go (Part [] (Just s) : parts) r
            [] -> (Group open (reverse parts) Nothing, [])
            (t:ts) ->
                let (expr, rest) = parseExpr isSeparator toks
                in if null expr
                    -- grup içinde beklenmeyen in/end/of: olduğu gibi al
                    then go (Part [Atom t] Nothing : parts) ts
                    else case rest of
                        (s:r) | isSeparator s -> go (Part expr (Just s) : parts) r
                        _                     -> go (Part expr Nothing : parts) rest
        isSeparator s = tKind s == Separator || tText s == "|"

parseTerm :: (Tok -> Bool) -> Maybe Tok -> Tok -> [Tok] -> (Term, [Tok])
parseTerm stop prev t ts
    | tKind t == Open, tText t == ".<" = parseGroup t ts
    | tKind t == Open, tText t == "{" = parseBraces t ts
    | tKind t == Open = parseGroup t ts
    | tText t `elem` [":<", "-<", "=<"], Just (inside, close, rest) <- matchAngle True ts = (Template t inside close, rest)
    | tText t == "<", tGlued t, maybe False templateHead prev, Just (inside, close, rest) <- matchAngle False ts = (Template t inside close, rest)
    | tText t `elem` ["let", "local"] = letLike
    | tText t == "begin" =
        let (items, rest) = parseItems ts
            (end, rest') = expect "end" rest
        in (Begin t items end, rest')
    | tText t `elem` caseWords = caseLike
    | tText t `elem` ifWords = ifLike
    | otherwise = (Atom t, ts)
    where
        templateHead p = tKind p == Word || tText p `elem` ["}", ")", ">"]
        expect name (x:r) | tText x == name = (Just x, r)
        expect _ r = (Nothing, r)

        letLike =
            let (items, rest) = parseItems ts
                (inTok, rest1) = expect "in" rest
                (items2, rest2) = maybe ([], rest1) (const (parseItems rest1)) inTok
                (end, rest3) = expect "end" rest2
            in (Let t items inTok items2 end, rest3)

        caseLike
            | tText t == "ifcase" =
                let (arms, rest) = parseArms ts
                in (Case t [] Nothing arms, rest)
            | otherwise =
                let joiner = if tText t == "try" then "with" else "of"
                    (scrutinee, rest) = parseExpr (\x -> tText x == joiner) ts
                in case rest of
                    (j:r) | tText j == joiner ->
                        let (arms, rest') = parseArms r
                        in (Case t scrutinee (Just j) arms, rest')
                    _ -> (Case t scrutinee Nothing [], rest)

        parseArms toks =
            let (bar, afterBar) = case toks of
                    (b:r) | tText b == "|" -> (Just b, r)
                    _                      -> (Nothing, toks)
                (pat, rest) = parseExpr (\x -> tText x `elem` arrows || isDecl x) afterBar
            in case rest of
                (a:r) | tText a `elem` arrows ->
                    let (body, rest') = parseExpr armStop r
                        arm = Arm bar pat (Just a) body
                    in case rest' of
                        (b:_) | tText b == "|" -> let (more, final) = parseArms rest' in (arm : more, final)
                        _ -> ([arm], rest')
                _ -> ([Arm bar pat Nothing []], rest)

        armStop x = tText x == "|" || tText x == "where" || stop x || isDecl x

        ifLike =
            let (cond, rest) = parseExpr (\x -> tText x == "then" || isDecl x) ts
            in case rest of
                (th:r) | tText th == "then" ->
                    let (yes, rest') = parseExpr (\x -> tText x == "else" || tText x == "where" || stop x) r
                    in case rest' of
                        (el:r') | tText el == "else" ->
                            let (no, rest'') = parseExpr (\x -> tText x == "where" || stop x) r'
                            in (If t cond (Just th) yes (Just (el, no)), rest'')
                        _ -> (If t cond (Just th) yes Nothing, rest')
                _ -> (If t cond Nothing [] Nothing, rest)

-- | @<@ ile eşleşen @>@. İçinde şablon argümanında bulunamayacak bir token
-- görülürse bu bir karşılaştırmadır. İçerik düz token dizisi olarak döner;
-- aralığı yerleşim sırasında olduğu gibi korunur.
matchAngle :: Bool -> [Tok] -> Maybe (Expr, Tok, [Tok])
matchAngle effect = go (0 :: Int) (0 :: Int) []
    where
        go _ _ _ [] = Nothing
        go depth nest acc (x:xs)
            | tText x == ">", depth == 0, nest == 0 = Just (map Atom (reverse acc), x, xs)
            | tText x == ">>", depth == 1, nest == 0 = Just (map Atom (reverse acc), x, xs)
            | forbidden nest x = Nothing
            | otherwise =
                let nest' = nest + fromEnum (tKind x == Open) - fromEnum (tKind x == Close)
                    depth' = case tText x of
                        "<"  -> depth + 1
                        ">"  -> depth - 1
                        ">>" -> depth - 2
                        _    -> depth
                in if nest' < 0 || depth' < 0 then Nothing else go depth' nest' (x : acc) xs
        forbidden nest x =
            tKind x == End
            || (not effect && isDecl x)
            || tText x `elem` ["then", "else", "in", "end", "of", "=>", "&&", "||", "andalso", "orelse", "let", "if", "case"]
            || (nest == 0 && tText x `elem` ["=", ";"])

firstTok :: Term -> Tok
firstTok = \case
    Atom t -> t
    Group o _ _ -> o
    Items o _ _ -> o
    Template o _ _ -> o
    Let k _ _ _ _ -> k
    Begin k _ _ -> k
    Case k _ _ _ -> k
    If k _ _ _ _ -> k
    Where k _ -> k

-- | Terimin ilk token'ını değiştirir ('firstTok' ile aynı token).
mapFirst :: (Tok -> Tok) -> Term -> Term
mapFirst f = \case
    Atom t -> Atom (f t)
    Group o a b -> Group (f o) a b
    Items o a b -> Items (f o) a b
    Template o a b -> Template (f o) a b
    Let k a b c d -> Let (f k) a b c d
    Begin k a b -> Begin (f k) a b
    Case k a b c -> Case (f k) a b c
    If k a b c d -> If (f k) a b c d
    Where k a -> Where (f k) a

lastTok :: Term -> Tok
lastTok = last . termToks

-- | Terimin token'ları, kaynak sırasıyla.
termToks :: Term -> [Tok]
termToks = \case
    Atom t -> [t]
    Group o ps c -> o : concatMap part ps ++ opt c
    Items o is c -> o : concatMap item is ++ opt c
    Template o es c -> o : exprToks es ++ [c]
    Let k is i js e -> k : concatMap item is ++ opt i ++ concatMap item js ++ opt e
    Begin k is e -> k : concatMap item is ++ opt e
    Case k s j arms -> k : exprToks s ++ opt j ++ concatMap arm arms
    If k c th y el -> k : exprToks c ++ opt th ++ exprToks y ++ maybe [] (\(e, n) -> e : exprToks n) el
    Where k b -> k : termToks b
    where
        opt = maybe [] pure
        exprToks = concatMap termToks
        part (Part e s) = exprToks e ++ opt s
        item (Item e s) = exprToks e ++ opt s
        arm (Arm b p a e) = opt b ++ exprToks p ++ opt a ++ exprToks e
