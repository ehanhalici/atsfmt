{-# LANGUAGE LambdaCase #-}

-- | Ağaçtan yerleşime. Girdiden yalnız token'lar, yorumların yeri ve boş
-- satırlar okunur; satır kırma ve boşluklar burada yeniden kurulur.
module Language.ATS.Format.Rules ( layout
                                 ) where

import           Data.Char                 (isUpper, toLower)
import           Data.Maybe                (fromMaybe, isJust, isNothing)
import           Language.ATS.Format.Doc
import           Language.ATS.Format.Style
import           Language.ATS.Format.Token
import           Language.ATS.Format.Tree

-- | Bulunulan yer: statik (niceleyici, sort) bağlamda iki nokta ve virgül
-- bitişik yazılır; bildirim başında parametreden önceki boşluk farklıdır.
data Ctx = Ctx { static :: Bool, header :: Bool }

value, binder :: Ctx
value = Ctx False False
binder = Ctx True False

layout :: Style -> [Item] -> Tok -> Doc
layout st items eof = itemsDoc st True items <> ending
    where
        ending = case tLeading eof of
            [] -> mempty
            cs -> foldMap (commentBefore st) cs

-- * token ve yorumlar

capped :: Style -> Int -> Int
capped st = min (blankUpper st)

commentBefore :: Style -> Comment -> Doc
commentBefore st c = leading (ensureLine <> blank (capped st (cBlank c)) <> body <> hardline)
    where
        body = case cKind c of
            LineComment  -> lineComment (cText c)
            BlockComment -> text (cText c)
            Directive    -> raw (cColumn c - 1) (cText c)

leadingDoc :: Style -> Tok -> Doc
leadingDoc st t = case tLeading t of
    [] -> mempty
    cs -> foldMap (commentBefore st) cs <> leading (blank (capped st (tBlank t)))

trailingDoc :: Tok -> Doc
trailingDoc = foldMap one . tTrailing
    where one c = text " " <> (if cKind c == LineComment then lineComment else text) (cText c)

bare :: Tok -> Doc
bare t = text (tText t) <> trailingDoc t

tok :: Style -> Tok -> Doc
tok st t = leadingDoc st t <> bare t

-- | Kapanış token'ı (@in@, @end@, @)@): önündeki yorumlar gövde girintisinde.
closer :: Style -> Int -> Doc -> Tok -> Doc
closer st ind brk t
    | null (tLeading t) = brk <> bare t
    -- yorum zaten satır sonu bıraktı; yalnız girinti dışarıya döner
    | otherwise = nest ind (leadingDoc st t) <> ensureLine <> bare t

-- | Bir bildirim ya da kolun önündeki boş satırlar.
blankBefore :: Style -> Tok -> Int -> Doc
blankBefore st t least = case tLeading t of
    []    -> blank (max least (capped st (tBlank t)))
    (c:_) -> blank (max least (capped st (cBlank c)))

-- * boşluk

keywords :: [String]
keywords = declarationKeywords ++
    [ "if", "sif", "then", "else", "case", "case+", "case-", "scase", "of", "in", "end", "let", "begin", "where", "lam"
    , "llam", "fix", "when", "try", "with", "ifcase", "andalso", "orelse", "for", "while", "$raise", "mod", "land"
    , "lor", "lxor", "as" ]

isKeyword :: Tok -> Bool
isKeyword t = tKind t == Word && tText t `elem` keywords

wordOperators :: [String]
wordOperators = ["andalso", "orelse", "mod", "land", "lor", "lxor"]

isOperator :: Tok -> Bool
isOperator t = tKind t == Symbol || tText t `elem` wordOperators

symbolic :: Tok -> Bool
symbolic t = tText t /= "," && case tText t of
    (c:_) -> tKind t == Symbol || isSymbolic c && tKind t == Open
    []    -> False

wordLike :: Tok -> Bool
wordLike t = tKind t `elem` [Word, Number]

arithmetic :: [String]
arithmetic = ["+", "-", "*", "/", "%"]

-- | Önek operatörü mü: kendisinden önce bir işlenen yoksa.
isPrefix :: Maybe Tok -> Tok -> Bool
isPrefix before t
    | tText t == "~" = True
    | tText t `elem` ["!", "&", "-", "$", "#", "+", "@"] = maybe True noOperand before
    | otherwise = False
    where
        noOperand p = tKind p `elem` [Open, Separator] || isOperator p || (isKeyword p && tText p /= "end")

-- | İki komşu token arasında boşluk var mı. @before@, @prev@'den önceki token.
spaced :: Style -> Ctx -> Maybe Tok -> Tok -> Tok -> Bool
spaced st ctx before prev next = safe rule
    where
        -- birleşince başka token olacak çiftler ayrık, bitişik semboller bitişik kalır
        safe wanted
            | symbolic prev && symbolic next = not (tGlued next)
            | wordLike prev && wordLike next = True
            | otherwise = wanted
        p = tText prev
        n = tText next
        rule
            | tKind next `elem` [Close, Separator] = False
            | tKind prev == Open = p == "{" && n == "|" -- @{ | ... }@
            | tKind prev == Separator = p /= "," || not (static ctx)
            | p == "." || n == "." = not (tGlued next) && n == "." && wordLike prev && not (tGlued next)
            | isOperator prev && isPrefix before prev = False
            | p == "," && tKind prev == Symbol = False -- ,(x)
            -- bitişik "<>" boş şablon argümanıdır (tabs_at<>)
            | n == "<>" && tGlued next && (wordLike prev || p == "}") = False
            | p == "<>" && tGlued prev && n == "(" = False
            | n `elem` ["?", "?!"] = False
            | n == ":" = not (static ctx) && colonSpacing st == ColonBoth
            | p == ":" = not (static ctx) && colonSpacing st /= ColonNone
            | n == "[" = not (tGlued next)
            -- ikili işleç ardından parantez: "2*(w+h)". "%(" makro eklemesi
            -- sözdizimi olduğundan "%" dışarıda.
            | n == "(", p `elem` arithmetic, p /= "%" = spaceArithmetic st
            -- varoluşsal "[...]" ve sonlanma ölçüsünden sonra boşluk
            | n == "(" && p `elem` ["]", ">."] = True
            | n == "(" = callSpace
            | n == "{" = braceSpace
            | p `elem` arithmetic = spaceArithmetic st
            | n `elem` arithmetic && not (isPrefix (Just prev) next && n /= "+" && n /= "-") = spaceArithmetic st
            | p == "->" || n == "->" = not (tGlued next)
            | otherwise = True
        callSpace
            | isKeyword prev || isOperator prev = True
            | header ctx = spaceBeforeParams st
            | otherwise = spaceBeforeArgs st
        braceSpace
            | p `elem` ["fun", "fn", "fnx", "implement", "implmnt", "prfun", "prfn", "praxi", "castfn", "primplement", "primplmnt"] = False
            | isKeyword prev || isOperator prev = True
            | wordLike prev || tKind prev == Close = False
            | otherwise = True

-- * ifadeler

gapDoc :: Bool -> Doc
gapDoc True  = text " "
gapDoc False = mempty

-- | Bir ifade. @before@, ifadeden önceki token.
expr :: Style -> Ctx -> Maybe Tok -> Expr -> Doc
expr st ctx before terms = case terms of
    [] -> mempty
    _ | (target@(_:_), Atom a : rhs@(_:_)) <- break (isAtomText ":=") terms ->
        group (expr st ctx before target <> text " " <> tok st a <> attach st DeclBody (Just a) rhs)
    _ | Just (first, pieces) <- splitOperators before terms ->
        group (expr st ctx before first <> nest (indentWidth st) (foldMap operand pieces))
    _ -> sequenceDoc st ctx before terms
    where
        operand (prevTok, op, rhs) =
            let opTok = firstTok op
                wide = spaced st ctx Nothing prevTok opTok
                after = case rhs of
                    (r:_) -> spaced st ctx (Just prevTok) opTok (firstTok r)
                    []    -> False
            in (if wide then line else softline)
                <> term st ctx (Just prevTok) op
                <> (if after then text " " else ifBreak (text " ") mempty)
                <> expr st ctx (Just opTok) rhs

-- | En düşük öncelikli üst düzey operatörlerden böler.
splitOperators :: Maybe Tok -> Expr -> Maybe (Expr, [(Tok, Term, Expr)])
splitOperators before terms = foldr try Nothing levels
    where
        levels = [[":="], ["orelse", "||"], ["andalso", "&&"], ["=", "<>", "!=", "<", ">", "<=", ">=", "=="], ["+", "-"], ["*", "/"]]
        try ops later = case split ops of
            Just r  -> Just r
            Nothing -> later
        split ops = case go ops before [] terms of
            (first:rest@(_:_)) ->
                let firstExpr = snd first
                    pieces = chain (lastOf firstExpr) rest
                in Just (firstExpr, pieces)
            _ -> Nothing
        -- parçalar: (önceki operatör, ifade)
        go _ _ acc [] = [(Nothing, reverse acc)]
        go ops prev acc (t@(Atom a):ts)
            -- bitişik "<>" boş şablondur (f<>), karşılaştırma değil
            | tText a `elem` ops, not (null acc), not (null ts), not (isPrefix prev a), not (tText a == "<>" && tGlued a) =
                case go ops (Just a) [] ts of
                    ((_, e):more) -> (Nothing, reverse acc) : (Just t, e) : more
                    []            -> [(Nothing, reverse acc)]
        go ops _ acc (t:ts) = go ops (Just (lastTok t)) (t : acc) ts
        chain _ [] = []
        chain prevTok ((Just op, e):more) = (prevTok, op, e) : chain (if null e then firstTok op else lastOf e) more
        chain prevTok ((Nothing, _):more) = chain prevTok more
        lastOf = lastTok . last

isBlockTerm :: Term -> Bool
isBlockTerm = \case
    Let{}   -> True
    Begin{} -> True
    Items{} -> True
    _       -> False

isAtomText :: String -> Term -> Bool
isAtomText s = \case
    Atom t -> tText t == s
    _      -> False

-- | Gövdenin tamamı alt alta açılabilen bir değer (kayıt, tuple, dizi, @(if@);
-- ardından en çok tip açıklaması gelir. rustfmt gibi açılış @=@ satırında kalır.
isOpenValue :: Expr -> Bool
isOpenValue (Group o parts _ : rest) = opens && annotation rest
    where
        opens = case tText o of
            "(" -> (length parts > 1 && not (any sequential parts)) || any conditional parts
            t -> t `elem` ["@{", "'{", "@(", "'(", "@[", "#["] && not (null parts)
        sequential (Part _ sep) = maybe False ((== ";") . tText) sep
        conditional (Part [If{}] Nothing) = True
        conditional _                     = False
        annotation []    = True
        annotation (t:_) = isAtomText ":" t
isOpenValue _ = False

-- | Parantez içinde tek başına @case@.
isParenCase :: Term -> Bool
isParenCase = \case
    Group o [Part [Case{}] Nothing] _ -> tText o == "("
    _ -> False

-- | Terimleri boşluk kurallarıyla yan yana koyar.
sequenceDoc :: Style -> Ctx -> Maybe Tok -> Expr -> Doc
sequenceDoc st ctx = go
    where
        go _ [] = mempty
        go before [t] = term st ctx before t
        go before (t:u:rest) =
            let lastT = lastTok t
                beforeLast = case termToks t of
                    [_] -> before
                    ts  -> Just (ts !! (length ts - 2))
                next = firstTok u
                here = term st ctx before t
                opener = tText lastT `elem` ["=", "=>", ":=", "=>>"] || isLambdaArrow lastT
                isArrowWord = tText lastT `elem` ["=", "=>", ":=", "=>>"]
            in case u of
                _ | opener, isArrowWord, isBlockTerm u || isIfOrCase u || isParenCase u ->
                    here <> attach st ArmBody (Just lastT) (u : rest)
                Template{} -> here <> gapDoc (isArrowEffect u) <> go (Just lastT) (u : rest)
                Where{} -> here <> go (Just lastT) (u : rest)
                _ ->
                    let sp = case t of
                            Template{}
                                | tText next == "(" -> if header ctx then spaceBeforeParams st else spaceBeforeArgs st
                                | tKind next /= Open -> tKind next `notElem` [Close, Separator] && tText next /= "."
                            _ -> spaced st ctx beforeLast lastT next
                    in here <> gapDoc sp <> go (Just lastT) (u : rest)
        isIfOrCase = \case
            If{}   -> True
            Case{} -> True
            _      -> False
        isLambdaArrow t = take 2 (tText t) == "=<"

term :: Style -> Ctx -> Maybe Tok -> Term -> Doc
term st ctx before = \case
    -- C bloğu kendi satırlarında durur; ATS "%{" açılışını yalnız satır başında tanır
    Atom t | tKind t == Extern ->
        leadingDoc st t <> raw 0 (unwords (tText t : map cText (tTrailing t))) <> hardline
    Atom t -> tok st t
    Group o parts close -> groupDoc st ctx before o parts close
    Items o items close -> bracedItems st o items close
    -- "< >" ayrı iki token'dır, "<>" yapılmaz
    Template o inside close ->
        tok st o <> templateDoc st inside <> gapDoc (null inside && not (tGlued close)) <> tok st close
    Let k items inTok body end -> letDoc st k items inTok body end
    Begin k items end -> beginDoc st k items end
    c@Case{} -> caseDoc st (caseArmIndent st) c
    i@If{} -> ifDoc st i
    Where k body -> whereDoc st k body

-- | Efekt okları (@-\<cloref1>@, @=\<lin>@) iki yandan boşlukludur; @:\<>@ bitişir.
isArrowEffect :: Term -> Bool
isArrowEffect (Template o _ _) = tText o `elem` ["-<", "=<"]
isArrowEffect _                = False

-- | @<...>@ içi bitişiktir; yalnız sözcükler ayrık durur.
templateDoc :: Style -> Expr -> Doc
templateDoc st = go Nothing . concatMap termToks
    where
        go _ [] = mempty
        go prev (t:ts) = gapDoc (maybe False (need t) prev) <> tok st t <> go (Just t) ts
        need t p
            | wordLike p && wordLike t = True
            | symbolic p && symbolic t = not (tGlued t)
            | tText p == "->" || tText t == "->" = True
            | otherwise = False

-- * gruplar

groupDoc :: Style -> Ctx -> Maybe Tok -> Tok -> [Part] -> Maybe Tok -> Doc
groupDoc st ctx _ = groupWith False st ctx

-- | @explode@: sığsa bile her öğe kendi satırında.
groupWith :: Bool -> Style -> Ctx -> Tok -> [Part] -> Maybe Tok -> Doc
groupWith explode st ctx o parts close
    | tText o == ".<" = tok st o <> compact <> closing mempty
    | null parts = tok st o <> closing mempty
    | explode = group (tok st o <> breakParent <> body <> closing softline)
    -- kısa sabit listesi (veri tablosu): satır dolduğu ya da yorum geldiği yerde kırılır
    | packed = group (tok st o <> nest ind (softline <> filled) <> closing softline)
    -- @(pf | )@
    | [Part e (Just s)] <- parts, tText s == "|" =
        group (tok st o <> expr st inner (Just o) e <> gapDoc (not (null e)) <> tok st s <> text " " <> closing mempty)
    | [Part [c@Case{}] Nothing] <- parts = case nestedCase st of
        Block -> tok st o <> nest ind (hardline <> term st inner (Just o) c) <> closing hardline
        Compact -> tok st o <> align (term st inner (Just o) c) <> closing mempty
    | [Part [i@If{}] Nothing] <- parts, nestedCase st == Block =
        group (tok st o <> ifBreak (nest ind hardline) mempty <> nest ind (term st inner (Just o) i) <> closing softline)
    -- tek parametreli imza da sığmazsa açılır
    | header ctx, [Part e Nothing] <- parts, tText o == "(", not (null e) =
        group (tok st o <> nest ind (softline <> expr st inner (Just o) e) <> closing softline)
    -- içinde kırılacak yeri olmayan uzun tek argüman (dizi gibi) kendi satırına
    -- alınır; "f(g(...))" ve "(a orelse b)" ise parantezle birlikte kalır
    | [Part e Nothing] <- parts, tText o == "(", unbreakable e =
        group (tok st o <> nest ind (softline <> expr st inner (Just o) e) <> closing softline)
    | [Part e Nothing] <- parts = group (tok st o <> item (Just o) e <> closing mempty)
    -- kırılan niceleyicinin kapanışı kendi satırına iner
    | static inner = group (tok st o <> staticParts (Just o) parts <> closing (if breakable then softline else mempty))
    | otherwise = group (tok st o <> body <> closing softline)
    where
        ind = indentWidth st
        -- kayıt alanı: uzun metin bile adının yanında kalır
        item prev e = case break (isAtomText "=") e of
            (name@(_:_), Atom eq : rhs@(_:_))
                | tText o `elem` ["@{", "'{"] ->
                    expr st inner prev name <> text " " <> tok st eq <> case rhs of
                        [Atom t] | tKind t == Literal -> text " " <> tok st t
                        _ -> attach st DeclBody (Just eq) rhs
            _ -> expr st inner prev e
        inner
            | tText o `elem` ["{", "[", "#["] = binder
            | tText o `elem` ["@{", "'{", "@(", "'(", "@["] = value
            | otherwise = ctx { header = False }
        closing brk = maybe mempty (closer st ind brk) close
        -- rustfmt'ın "mixed" liste düzeni: kısa sabitler yan yana dizilir
        packed =
            tText o `elem` ["(", "@(", "'(", "@[", "#["] && not (static ctx) && not (header ctx) && commaStyle st == Trailing
                && length parts > 1 && all shortLiteral parts
        shortLiteral (Part e sep) =
            maybe True ((== ",") . tText) sep && isLiteral e
                && sum [ length (tText t) | term' <- e, t <- termToks term' ] <= shortItemWidth st
        isLiteral = \case
            [Atom t] -> tKind t `elem` [Number, Literal] || tText t `elem` ["true", "false"]
            [Atom sign, Atom t] -> tText sign `elem` ["~", "-"] && tKind t == Number
            [Atom name, Group opening [] _] -> map isUpper (take 1 (tText name)) == [True] && tText opening == "("
            _ -> False
        filled = case parts of
            [] -> mempty
            (Part e s:more) -> expr st inner (Just o) e <> maybe mempty (tok st) s <> fillRest s more
        fillRest _ [] = mempty
        fillRest prev (Part e s:more)
            | null e && isNothing s = mempty
            | otherwise = group (line <> expr st inner prev e <> maybe mempty (tok st) s) <> fillRest s more
        compact = foldMap (\(Part e s) -> templateDoc st e <> maybe mempty (tok st) s) parts
        -- niceleyiciler: yalnız @|@ ve @;@ çevresi boşluklu, kırılabilir
        staticParts prev = \case
            [] -> mempty
            (Part e s:more) ->
                expr st inner prev e <> case s of
                    Nothing -> mempty
                    Just t
                        | tText t == "|" -> gapDoc (not (null e)) <> tok st t <> nest ind (if null more then mempty else line) <> staticParts (Just t) more
                        | tText t == ";" -> tok st t <> nest ind (if null more then mempty else line) <> staticParts (Just t) more
                        | otherwise -> tok st t <> staticParts (Just t) more
        unbreakable e =
            all isAtom e
                && isNothing (splitOperators (Just o) e)
                && maybe False (> maxWidth st `div` 4) (flatWidth (expr st inner (Just o) e))
        isAtom (Atom _) = True
        isAtom _        = False
        separators = [ s | Part _ (Just s) <- parts ]
        breakable = any ((`elem` ["|", ";"]) . tText) separators
        sequential = any ((== ";") . tText) separators
        commented = any (any ((== LineComment) . cKind) . tTrailing) separators
        style
            | sequential || commented = Trailing
            | otherwise = commaStyle st
        body = case style of
            Trailing -> nest ind (softline <> collect (trailingBody (Just o) parts))
            Leading  -> nest ind (softline <> collect (leadingBody (Just o) Nothing parts))
        -- "fill": öğeler önce tek girintili satırda denenir
        collect
            | listFill st && not explode = group
            | otherwise = id
        trailingBody prev = \case
            [] -> mempty
            (Part e s:more) ->
                let here = item prev e <> maybe mempty (separator e) s
                    rest = filter (\(Part e' s') -> not (null e' && isNothing s')) more
                    brk
                        | null rest = mempty
                        | proofSide s rest = group line
                        | otherwise = line
                in here <> brk <> trailingBody s rest
        -- "(pf1, pf2 | x, y)": kanıtlar ve ilk değer aynı satırda tutulur;
        -- ancak sığmazsa kırılır
        proofSide current following =
            proofBarSameLine st && (maybe False isBar current || any (\(Part _ s) -> maybe False isBar s) following)
        isBar t = tText t == "|"
        separator e t
            | tText t == "|" = gapDoc (not (null e)) <> tok st t
            | otherwise = tok st t
        -- virgüller açılışın girintisinde, öğeler bir düzey içeride
        leadingBody prev sep = \case
            [] -> maybe mempty (\t -> nest (negate comma) softline <> tok st t) sep
            (Part e s:more) ->
                let before brk
                        | proofSide sep (Part e s : more) = group (nest (negate comma) brk)
                        | otherwise = nest (negate comma) brk
                    here = case sep of
                        Nothing -> item prev e
                        Just t -> before (if tText t == "|" then line else softline)
                                    <> tok st t <> text " " <> item (Just t) e
                in here <> if null more then maybe mempty (\t -> nest (negate comma) softline <> tok st t) s else leadingBody s s more
        -- ", " genişliği kadar geri: öğeler girintide hizalanır
        comma = min 2 ind

-- | Bildirim içeren süslü parantez: @{ val () = x }@
bracedItems :: Style -> Tok -> [Item] -> Maybe Tok -> Doc
bracedItems st o items close =
    group (tok st o <> nest ind (line <> itemsDoc st False items) <> maybe mempty (closer st ind line) close)
    where ind = indentWidth st

-- * yapılar

letDoc :: Style -> Tok -> [Item] -> Maybe Tok -> [Item] -> Maybe Tok -> Doc
letDoc st k items inTok body end =
    tok st k <> nest inside (hardline <> itemsDoc st False items) <> rest
    where
        ind = indentWidth st
        inside
            | tText k == "local" && not (indentLocal st) = 0
            | otherwise = ind
        oneExpr = case body of
            [Item _ Nothing] -> True
            _                -> False
        rest = case inTok of
            Nothing -> ending hardline
            Just i
                | singleLineInEnd st, oneExpr, tText k == "let" ->
                    closer st ind hardline i <> group (nest ind (line <> itemsDoc st False body) <> ending line)
                | null body -> closer st ind hardline i <> ending hardline
                | otherwise -> closer st ind hardline i <> nest inside (hardline <> itemsDoc st False body) <> ending hardline
        ending brk = maybe mempty (closer st inside brk) end

beginDoc :: Style -> Tok -> [Item] -> Maybe Tok -> Doc
beginDoc st k items end =
    group (tok st k <> nest ind (line <> itemsDoc st False items) <> maybe mempty (closer st ind line) end)
    where ind = indentWidth st

caseDoc :: Style -> Int -> Term -> Doc
caseDoc st armIndent (Case k scrutinee joiner arms)
    | singleLineCase st = group (heading <> nest armIndent (arms' line))
    | otherwise = heading <> nest armIndent (arms' hardline)
    where
        heading = tok st k
            <> (if null scrutinee then mempty else text " " <> expr st value (Just k) scrutinee)
            <> maybe mempty (\j -> text " " <> tok st j) joiner
        -- ilk kolda "|" yoksa diğerleriyle hizalanır
        later = any (\(Arm b _ _ _) -> isJust b) (drop 1 arms)
        arms' brk = mconcat [ one brk n a | (n, a) <- zip [0 :: Int ..] arms ]
        one brk n (Arm bar pat arrow body) =
            let start = case (bar, pat) of
                    (Just b, _)  -> Just b
                    (_, (p:_))   -> Just (firstTok p)
                    _            -> arrow
                space = case start of
                    Just s | n > 0 -> blankBefore st s 0
                    _      -> mempty
                (lineBreak, barDoc) = case bar of
                    Just b -> (brk, tok st b <> text " ")
                    Nothing
                        | n == 0 && later -> (nest 2 brk, mempty)
                        | otherwise -> (brk, mempty)
                -- "|" olmayan tek kolda blok, kolun kendi sütununda kapanır
                place
                    | isNothing bar && not (n == 0 && later) = BareArm
                    | otherwise = ArmBody
            in lineBreak <> space <> barDoc
                <> expr st value (maybe (Just k) Just bar) pat
                <> maybe mempty (\a -> text " " <> tok st a <> attach st place (Just a) body) arrow
caseDoc _ _ _ = mempty

-- | @=@ ya da @=>@ sonrasında gelen gövdenin yeri.
data Place = DeclBody | FunctionDecl | ArmBody | BareArm

-- | Argümanları açılabilen bir çağrı: son terimi parantez, operatör yok.
isCall :: Expr -> Bool
isCall es = case reverse es of
    (Group o parts _ : _ : _) -> tText o == "(" && not (null parts) && isNothing (splitOperators Nothing es)
    _ -> False

attach :: Style -> Place -> Maybe Tok -> Expr -> Doc
attach st place opener body = case body of
    [] -> mempty
    (t:_)
        | isBlockTerm t -> case place of
            ArmBody -> text " " <> nest ind whole
            BareArm -> text " " <> whole
            _
                | letOnSameLine st -> text " " <> whole
                | otherwise -> nest ind (hardline <> whole)
    [c@Case{}]
        | notArm, not (caseOnNewLine st) -> text " " <> caseDoc st (caseArmAfterOpener st) c
        | otherwise -> nest ind (hardline <> whole)
    (t:_)
        -- "=> (" ve "= (" aynı satırda; kolda içerik örüntünün girintisinde
        | isParenCase t, nestedCase st == Block -> case place of
            ArmBody -> text " " <> nest ind whole
            _ -> text " " <> whole
        | isParenCase t -> nest ind (hardline <> whole)
    -- "val () = x := (" de açılışa kadar aynı satırdadır
    _ | not isFunctionBody, isOpenValue body || isOpenValue (assigned body) -> text " " <> if notArm then whole else nest ind whole
    _ -> hang ind hugging whole
    where
        ind = indentWidth st
        -- fonksiyon gövdesi sığıyorsa kendi satırına iner
        assigned = drop 1 . dropWhile (not . isAtomText ":=")
        isFunctionBody = case place of
            FunctionDecl -> True
            _ -> False
        notArm = case place of
            ArmBody -> False
            BareArm -> False
            _ -> True
        whole = expr st value opener body
        -- çağrının adı aynı satırda kalırsa; kolda argümanlar örüntüye göre içeridedir
        hugging
            | not (hangCalls st && isCall body) = Nothing
            | otherwise = case place of
                FunctionDecl -> Nothing
                ArmBody -> Just ind
                _ -> Just 0

ifDoc :: Style -> Term -> Doc
ifDoc st whole@(If k _ _ _ _) = group (tooLong <> layouted)
    where
        ind = indentWidth st
        (clauses, final) = chain whole
        chain (If i c th y el) =
            let here = (i, c, th, y)
            in case el of
                Just (e, [nested@If{}]) | elseIfFlat st ->
                    let (more, f) = chain nested
                    in (here : map (withElse e) (take 1 more) ++ drop 1 more, f)
                Just (e, no) -> ([here], Just (e, no))
                Nothing -> ([here], Nothing)
        chain _ = ([], Nothing)
        -- zincirdeki @else if@'in @else@'i @if@ ile birlikte taşınır
        withElse e (i, c, th, y) = (i { tText = tText e ++ " " ++ tText i, tLeading = tLeading e ++ tLeading i }, c, th, y)
        condition (i, c, _, _) = tok st i <> text " " <> expr st value (Just k) c
        -- koşul sığmazsa @then@ kendi satırına iner
        heading clause@(_, _, th, _) = case thenPosition st of
            Trailing -> group (condition clause <> maybe mempty (\t -> line <> tok st t) th)
            Leading -> condition clause
        body clause@(_, _, th, y) = case thenPosition st of
            Trailing -> maybe mempty (\t -> branch t y) th
            Leading -> maybe mempty (\t -> tok st t <> branch t y) th
            where _ = clause
        -- uzun "(a; b)" dizisi rustfmt bloğu gibi: "then (" ... ") else ("
        longSequence = \case
            Group o parts _ ->
                tText o == "(" && any (\(Part _ s) -> maybe False ((== ";") . tText) s) parts
                    && maybe True (> ifOneLineWidth st) (flatWidth (term st value Nothing (Group o parts Nothing)))
            _ -> False
        branch t y = case y of
            [b@(Group o parts close)]
                | longSequence b -> text " " <> groupWith True st value o parts close
            (b:_)
                | isBlockTerm b -> text " " <> expr st value (Just t) y
                -- "then (" yalnız parantez blok olarak açılıyorsa aynı satırda
                | isParenGroup b, forced (expr st value (Just t) y) -> text " " <> expr st value (Just t) y
            [c@Case{}] -> nest ind (hardline <> term st value (Just t) c)
            _
                | thenPosition st == Trailing -> nest ind (line <> expr st value (Just t) y)
                | otherwise -> group (nest ind (line <> expr st value (Just t) y))
        isParenGroup = \case
            Group{} -> True
            _       -> False
        -- @let ... end@ ardından @else@ aynı satırda: "end else"
        -- açılan parantez bloğu da: ") else"
        closesBlock y = case y of
            [b] | longSequence b -> True
            (b:_) -> (isBlockTerm b || isParenGroup b) && forced (term st value Nothing b)
            _ -> False
        brk = if singleLineIf st then line else hardline
        elseAfter previous doc = (if previous then text " " else brk) <> doc
        elseDoc previous = maybe mempty (\(e, no) -> elseAfter previous (tok st e <> branch e no)) final
        endsBlock (_, _, _, y) = closesBlock y
        lastEnds = case reverse clauses of
            (c:_) -> endsBlock c
            [] -> False
        chained = case clauses of
            [] -> mempty
            (c:cs) -> clauseDoc c <> mconcat [ elseAfter (endsBlock p) (clauseDoc n) | (p, n) <- zip (c : cs) cs ]
        clauseDoc c = case thenPosition st of
            Trailing -> heading c <> body c
            Leading -> heading c <> text " " <> body c
        layouted = case (thenPosition st, clauses) of
            (Leading, [c]) -> condition c <> nest ind (brk <> body c <> elseDoc False)
            _ -> chained <> elseDoc lastEnds
        -- rustfmt: kısa olmayan if/else tek satırda yazılmaz
        tooLong = case (final, flatWidth layouted) of
            (Just _, Just n) | n > ifOneLineWidth st -> ensureForced
            _ -> mempty
        ensureForced = breakParent
ifDoc _ _ = mempty

whereDoc :: Style -> Tok -> Term -> Doc
whereDoc st k body =
    text " " <> tok st k <> (if whereBraceOwnLine st then hardline else text " ") <> braces
    where
        inside = fromMaybe (indentWidth st) (whereIndent st)
        braces = case body of
            Items o items close ->
                tok st o <> nest inside (hardline <> itemsDoc st False items)
                    <> maybe mempty (closer st inside hardline) close
            other -> term st value (Just k) other

-- * bildirimler

itemsDoc :: Style -> Bool -> [Item] -> Doc
itemsDoc st top = go (0 :: Int) Nothing ""
    where
        go _ _ _ [] = mempty
        go n previous chain (i@(Item e sep):rest) =
            let first = case (e, sep) of
                    (t:_, _) -> Just (firstTok t)
                    (_, s)   -> s
                word = maybe "" tText first
                continuation = word == "and"
                -- "and" ve "overload" önceki bildirimin devamıdır; grubu değiştirmez
                follows = word `elem` ["and", "overload", "symload", "#symload"]
                kind = if follows then Nothing else declKind st e
                between
                    | Just a <- previous, Just b <- kind, a == Standalone || b == Standalone || a /= b = blankGroups st
                    | otherwise = 0
                least = max between (if top && not continuation then blankLower st else 0)
                -- "// end of [f]" önceki bildirime aittir; boşluk ondan sonra gelir
                (closing, i') = case first of
                    Just t | between > 0, (markers@(_:_), others) <- span isEndMarker (tLeading t) ->
                        let (gap, detached) = case others of
                                (c:more) -> (cBlank c, t { tLeading = c { cBlank = 0 } : more })
                                []       -> (tBlank t, t { tLeading = [] })
                        in ( Just (foldMap (commentBefore st) markers <> blank (max least (capped st gap)))
                           , onFirstTok (const detached) i )
                    _ -> (Nothing, i)
                before
                    | n == 0 = mempty
                    | null e = mempty -- yalnız @;@ önceki satırda kalır
                    | otherwise = hardline <> case closing of
                        Just d  -> d
                        Nothing -> maybe mempty (\t -> blankBefore st t least) first
                next
                    | follows || null e = previous
                    | otherwise = kind
                -- "and" zincirin başındaki bildirimin türündendir
                chain'
                    | continuation = chain
                    | otherwise = case [ tText t | Atom t <- take 2 e, tText t `notElem` ["extern", "static"] ] of
                        (k:_) -> k
                        [] -> ""
            in before <> itemDoc st chain' i' <> go (n + 1) next chain' rest

-- | Bir bildirimi kapatan yorum: @// end of [f]@, @(* end of [f] *)@.
isEndMarker :: Comment -> Bool
isEndMarker c = case words (map toLower (drop 2 (cText c))) of
    ("end":"of":_) -> True
    _              -> False

onFirstTok :: (Tok -> Tok) -> Item -> Item
onFirstTok f (Item (term':more) sep) = Item (mapFirst f term' : more) sep
onFirstTok _ i                       = i

-- | Bildirimin mantıksal grubu. 'Standalone' (gövdeli fonksiyon, @datatype@, @local@,
-- C bloğu) tek başına durur; diğerleri aynı gruptan komşularıyla bitişik kalabilir.
data DeclKind = Standalone | Signatures | Values | Types | Imports | Operators
    deriving (Eq)

declKind :: Style -> Expr -> Maybe DeclKind
declKind _ (Let k _ _ _ _ : _) | tText k == "local" = Just Standalone
declKind st (Atom k : rest)
    | tKind k == Extern = Just Standalone
    | tText k `elem` ["extern", "static"], (Atom k' : more) <- rest = byKeyword True (tText k') more
    | otherwise = byKeyword False (tText k) rest
    where
        byKeyword prefixed w after
            | w `elem` functionKeywords, w `notElem` ("and" : implementations), isSignature prefixed after = Just Signatures
            | w `elem` dataKeywords || (w `elem` functionKeywords && w /= "and") = Just Standalone
            | w `elem` ["val", "val+", "val-", "var", "prval", "prvar"] = Just Values
            | w `elem` sortKeywords, not (recordTypeOneLine st)
            , (_, Just (_, rhs)) <- splitEquals after, isJust (recordType rhs) = Just Standalone
            | w `elem` sortKeywords || w `elem` ["exception", "tkindef", "typekindef"] = Just Types
            | w `elem` ["staload", "dynload", "#include", "#staload", "#dynload"] = Just Imports
            | w `elem` ["symintr", "macdef", "infixl", "infixr", "infix", "prefix", "postfix", "nonfix"] = Just Operators
            | otherwise = Nothing
declKind _ _ = Nothing

implementations :: [String]
implementations = ["implement", "implmnt", "primplement", "primplmnt"]

-- | Gövdesiz fonksiyon bildirimi: @=@ yok ya da ardından yalnız dış ad var
-- (@= "mac#ad"@). @extern@/@static@ yoksa dış ad "#" içermelidir; yoksa dizi
-- döndüren bir gövdedir.
isSignature :: Bool -> Expr -> Bool
isSignature prefixed e = case splitEquals e of
    (_, Nothing)            -> True
    (_, Just (_, [Atom s])) -> take 1 (tText s) == "\"" && (prefixed || '#' `elem` tText s)
    _                       -> False

itemDoc :: Style -> String -> Item -> Doc
itemDoc st chain (Item terms sep) = body <> maybe mempty (tok st) sep
    where
        body = case terms of
            [] -> mempty
            (Atom k:_) | tKind k == Word, tText k `elem` declarationKeywords, tText k /= "local" -> declDoc st chain terms
            _ -> expr st value Nothing terms

dataKeywords, functionKeywords, sortKeywords :: [String]
dataKeywords = ["datatype", "datavtype", "dataviewtype", "dataprop", "dataview", "datasort"]
functionKeywords = ["fun", "fn", "fnx", "and", "implement", "implmnt", "primplement", "primplmnt", "praxi", "prfun", "prfn", "castfn"]
sortKeywords = ["typedef", "vtypedef", "viewtypedef", "absvtype", "absviewtype", "abstype", "absview", "absprop", "abst@ype", "abst0ype", "absvt@ype", "absviewt@ype", "stadef", "propdef", "viewdef", "sortdef", "assume", "absimpl", "stacst"] ++ dataKeywords

-- | Sağ taraf bir kayıt tipiyle bitiyorsa öncesi ve kayıt: @\@{...}@, @\'{...}@ ya da
-- @$extype_struct "ad" of {...}@.
recordType :: Expr -> Maybe (Expr, Term)
recordType rhs = case reverse rhs of
    (r@(Group o (_:_) _) : before)
        | tText o `elem` ["@{", "'{"] -> Just (reverse before, r)
        | tText o == "{", (Atom k : _) <- before, tText k == "of" -> Just (reverse before, r)
    _ -> Nothing

-- | Üst düzeydeki ilk @=@'den böler.
splitEquals :: Expr -> (Expr, Maybe (Tok, Expr))
splitEquals = go []
    where
        go acc [] = (reverse acc, Nothing)
        go acc (Atom t:ts) | tText t == "=" = (reverse acc, Just (t, ts))
        go acc (t:ts) = go (t : acc) ts

splitWhere :: Expr -> (Expr, Expr)
splitWhere es = break isWhere es
    where
        isWhere Where{} = True
        isWhere _       = False

declDoc :: Style -> String -> Expr -> Doc
declDoc st chain terms = case splitEquals main' of
    (headTerms, Nothing) -> headDoc mempty headTerms <> wheres
    (headTerms, Just (eq, rhs))
        | kind `elem` dataKeywords || second `elem` dataKeywords -> dataDoc (headDoc mempty headTerms) eq rhs
        | isFunction, [Atom name] <- rhs, tKind name == Literal ->
            headDoc (text " " <> tok st eq <> text " " <> tok st name) headTerms <> wheres
        | otherwise -> headDoc mempty headTerms <> text " " <> tok st eq <> bodyDoc eq rhs <> wheres
    where
        (main', whereTerms) = splitWhere terms
        wheres = foldMap (term st value Nothing) whereTerms
        words' = [ tText t | Atom t <- take 2 terms ]
        keyword = case words' of
            (a:_) -> a
            []    -> ""
        second = case words' of
            (_:b:_) -> b
            _       -> ""
        -- "datatype a = ... and b = ..." içindeki "and" fonksiyon değildir
        kind = if keyword == "and" && chain `elem` sortKeywords then chain else keyword
        isFunction = kind `elem` functionKeywords || (keyword == "extern" && second `elem` functionKeywords)
        isSort = kind `elem` sortKeywords || (keyword == "extern" && second `elem` sortKeywords)
        ctx = Ctx isSort isFunction
        ind = indentWidth st

        bodyDoc eq rhs
            -- rustfmt'ın "struct" tanımı gibi: kayıt tipinin alanları alt alta
            | isSort, not (recordTypeOneLine st), Just (before, Group o parts close) <- recordType rhs =
                let record = groupWith True st value o parts close
                    lead = if null before then mempty else text " " <> expr st ctx (Just eq) before
                in lead <> if null (tLeading o) then text " " <> record else nest ind (hardline <> record)
            | isFunction && not (singleLineFn st) && not (any isBlockTerm (take 1 rhs)) =
                nest ind (hardline <> expr st value (Just eq) rhs)
            | isSort = group (nest ind (line <> expr st value (Just eq) rhs))
            | isFunction = attach st FunctionDecl (Just eq) rhs
            | otherwise = attach st DeclBody (Just eq) rhs

        -- parametreler sığmazsa alt satıra geçer
        -- @suffix@ son parametre grubuna katılır
        headDoc suffix [] = suffix
        headDoc suffix (kw:rest)
            | keywordOwnLine st, keyword `elem` functionKeywords, not (null rest) =
                term st ctx Nothing kw <> hardline <> headRest suffix Nothing rest
            | otherwise = headRest suffix Nothing (kw : rest)

        -- rustfmt gibi: sığmazsa "(" adın yanında kalır, parametreler alt alta
        -- açılır, dönüş tipi ")" ile aynı satırdadır
        headRest suffix before parts = case breakParams parts of
            (name, params@(opening:_)) | isFunction, not (null name) ->
                let prevTok = lastTok (last name)
                    sp = spaced st ctx Nothing prevTok (firstTok opening)
                    (own, result) = splitResult params
                    returns = case result of
                        [] -> mempty
                        (r:_) ->
                            let lastOwn = lastTok (last own)
                                gapped = tText (firstTok r) /= ":<" && spaced st ctx Nothing lastOwn (firstTok r)
                            in gapDoc gapped <> unbroken (sequenceDoc st ctx { header = False } (Just lastOwn) result)
                in case quantifiers name of
                    (lead@(_:_), qs@(_:_)) ->
                        group (sequenceDoc st ctx before lead
                                 <> nest ind (quantified (lastTok (last lead)) qs)
                                 <> (if sp then line else softline))
                            <> group (sequenceDoc st ctx (Just prevTok) own <> returns <> suffix)
                    _ -> group (sequenceDoc st ctx before name <> gapDoc sp
                                  <> group (sequenceDoc st ctx (Just prevTok) own <> returns <> suffix))
            _ -> group (sequenceDoc st ctx before parts <> suffix)
        -- adın ardındaki "{...}" ve ".<...>." grupları
        quantifiers name =
            let (qs, lead) = span isQuantifier (reverse name)
            in (reverse lead, reverse qs)
        isQuantifier (Group o _ _) = tText o `elem` ["{", ".<"]
        isQuantifier _             = False
        quantified _ [] = mempty
        quantified prevTok (q:qs) =
            let brk = if spaced st ctx Nothing prevTok (firstTok q) then line else softline
            in brk <> term st ctx (Just prevTok) q <> quantified (lastTok q) qs
        -- ") : tip = let" tek satıra sığabiliyorsa dönüş tipi kendi içinde
        -- kırılmaz; önce parametreler açılır
        unbroken d = case flatWidth d of
            Just n | n <= maxWidth st - 10 -> flatten d
            _ -> d
        -- dönüş tipi: parametrelerden sonraki ":" ya da ":<efekt>"
        splitResult = break isResult
        isResult (Atom t)         = tText t == ":"
        isResult (Template o _ _) = tText o == ":<"
        isResult _                = False
        -- ilk değer parametresi grubundan böler
        breakParams = break isParams
        isParams (Group o _ _) = tText o == "("
        isParams _             = False

        dataDoc heading eq rhs =
            let arms = splitBars rhs
                lead = text " " <> tok st eq
                armDoc brk n (bar, body) =
                    let (lineBreak, barDoc) = case bar of
                            Just b -> (brk, tok st b <> text " ")
                            Nothing
                                | n == (0 :: Int) && length arms > 1 -> (nest 2 brk, mempty)
                                | otherwise -> (brk, mempty)
                        space = case bar of
                            Just b | n > 0 -> blankBefore st b 0
                            _ -> mempty
                        -- yapıcının açılan argümanları "| " sonrasındaki ada göre içeride
                        beneath
                            | isJust bar || (n == 0 && length arms > 1) = 2
                            | otherwise = 0
                    in lineBreak <> space <> barDoc <> nest beneath (expr st value (Just eq) body)
                rendered brk = mconcat [ armDoc brk n a | (n, a) <- zip [0 ..] arms ]
            in if datatypeOneLine st
                then group (heading <> lead <> nest ind (rendered line))
                else heading <> lead <> nest ind (rendered hardline)
        splitBars = \case
            (Atom b:rest) | tText b == "|" -> arm (Just b) rest
            rest -> arm Nothing rest
        arm bar rest =
            let (body, more) = break isBar rest
            in (bar, body) : if null more then [] else splitBars more
        isBar (Atom b) = tText b == "|"
        isBar _        = False
