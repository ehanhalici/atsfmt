-- | Kaynağı token'lara ayırır. Her token yorumlarını ve boş satır bilgisini
-- taşır; yerleşim motoru bunları token'la birlikte yazar.
module Language.ATS.Format.Token ( Kind (..)
                                 , Tok (..)
                                 , Comment (..)
                                 , CommentKind (..)
                                 , tokenize
                                 , codeTexts
                                 , commentTexts
                                 , isSymbolic
                                 ) where

import           Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)
import           Data.List (isPrefixOf, isSuffixOf)

data Kind = Word     -- ^ tanımlayıcı ya da anahtar sözcük
          | Number
          | Literal  -- ^ dizi ya da karakter
          | Symbol   -- ^ sembol dizisi
          | Open
          | Close
          | Separator -- ^ @,@ ve @;@
          | Extern    -- ^ @%{ ... %}@
          | End
          deriving (Eq, Show)

data CommentKind = BlockComment | LineComment | Directive
    deriving (Eq, Show)

data Comment = Comment
    { cKind   :: CommentKind
    , cText   :: String
    , cColumn :: Int
    , cBlank  :: Int  -- ^ yorumdan önceki boş satır sayısı
    , cInline :: Bool -- ^ aynı satırda ardından kod geliyor
    }

data Tok = Tok
    { tText     :: String
    , tKind     :: Kind
    , tGlued    :: Bool      -- ^ önceki kod token'ına boşluksuz bitişik
    , tLeading  :: [Comment] -- ^ önündeki, kendi satırında duran yorumlar
    , tTrailing :: [Comment] -- ^ ardından, aynı satırda gelen yorumlar
    , tBlank    :: Int       -- ^ token'dan hemen önceki boş satır sayısı
    , tIndex    :: Int
    }

data RawKind = RCode Kind | RComment CommentKind | RSpace
    deriving (Eq)

data Raw = Raw { rKind :: RawKind, rText :: String, rColumn :: Int }

isSymbolic :: Char -> Bool
isSymbolic = (`elem` "%&+-./:=@~`^|*!$#?<>\\'")

isIdentStart, isIdent :: Char -> Bool
isIdentStart c = isAlpha c || c == '_'
isIdent c = isAlphaNum c || c == '_' || c == '\''

-- | Sembol dizisine yapışabilen ama ayrı sayılan açılış ve kapanışlar.
compounds :: [String]
compounds = ["@[", "@(", "@{", "'(", "'{", "'[", "#[", ".<", ">."]

directives :: [String]
directives = ["if", "ifdef", "ifndef", "elif", "elifdef", "elifndef", "else", "endif", "then", "define", "undef", "error", "print", "prerr", "assert"]

-- | Parçaların metinleri yan yana konunca girdi aynen elde edilir.
scan :: String -> [Raw]
scan = go 1 True
    where
        go _ _ [] = []
        go column bol s =
            let (k, n) = classify bol s
                n' = max 1 n
                (t, rest) = splitAt n' s
                column' = advance column t
                bol' = case k of
                    RSpace -> bol || '\n' `elem` t
                    _      -> False
            in Raw k t column : go column' bol' rest
        advance = foldl (\c ch -> if ch == '\n' then 1 else c + 1)

classify :: Bool -> String -> (RawKind, Int)
classify bol s@(x:xs)
    | isSpace x = (RSpace, length (takeWhile isSpace s))
    | "////" `isPrefixOf` s = (RComment LineComment, length s) -- dosyanın geri kalanı
    | "//" `isPrefixOf` s = (RComment LineComment, length (takeWhile (/= '\n') s))
    | "(*" `isPrefixOf` s = (RComment BlockComment, 2 + mlBody (1 :: Int) (drop 2 s))
    | "/*" `isPrefixOf` s = (RComment BlockComment, 2 + through "*/" (drop 2 s))
    | "%{" `isPrefixOf` s = (RCode Extern, 2 + through "%}" (drop 2 s))
    | x == '#' && bol, takeWhile isAlpha xs `elem` directives = (RComment Directive, wholeDirective s)
    | x == '"' = (RCode Literal, 1 + stringBody xs)
    | x == '\'', Just n <- charLiteral xs = (RCode Literal, 1 + n)
    | (p:_) <- filter (`isPrefixOf` s) compounds = (RCode (if p == ".<" then Open else if p == ">." then Close else Open), length p)
    -- "ad$parça" tek addır
    | isIdentStart x, n <- wordLength s, '$' : c : _ <- drop n s, isIdentStart c =
        let (_, more) = classify False (drop (n + 1) s) in (RCode Word, n + 1 + more)
    | isIdentStart x = (RCode Word, wordLength s)
    | x `elem` "$#", (c:cs) <- xs, isIdentStart c = (RCode Word, 2 + length (takeWhile isIdent cs))
    | isDigit x = (RCode Number, number s)
    | x `elem` "([{" = (RCode Open, 1)
    | x `elem` ")]}" = (RCode Close, 1)
    | x `elem` ",;" = (RCode Separator, 1)
    | isSymbolic x = (RCode Symbol, symbolRun s)
    | otherwise = (RCode Symbol, 1)
classify _ [] = (RSpace, 0)

-- | @val+@, @viewt\@ype@, @fold\@@, @println!@ gibi sözcükler tek token'dır.
wordLength :: String -> Int
wordLength s
    | "t" `isSuffixOf` word, "@ype" `isPrefixOf` after = n + 4
    | word `elem` ["val", "case", "view", "vtype", "viewtype", "scase", "datasort"], take 1 after `elem` ["+", "-"] = n + 1
    | word `elem` ["fold", "free", "view", "addr", "lam", "llam", "fix"], take 1 after == "@" = n + 1
    | word `elem` ["for", "while"], take 1 after == "*" = n + 1
    -- ATS'de tanımlayıcıya bitişik "!" adın parçasıdır (println!)
    | take 1 after == "!", take 2 after /= "!=" = n + 1
    | otherwise = n
    where
        word = takeWhile isIdent s
        n = length word
        after = drop n s

mlBody :: Int -> String -> Int
mlBody 0 _               = 0
mlBody d ('(':'*':')':r) = 3 + mlBody d r
mlBody d ('(':'*':r)     = 2 + mlBody (d + 1) r
mlBody d ('*':')':r)     = 2 + mlBody (d - 1) r
mlBody d (_:r)           = 1 + mlBody d r
mlBody _ []              = 0

through :: String -> String -> Int
through end s
    | end `isPrefixOf` s = length end
    | (_:r) <- s = 1 + through end r
    | otherwise = 0

stringBody :: String -> Int
stringBody ('\\':_:r) = 2 + stringBody r
stringBody ('"':_)    = 1
stringBody (_:r)      = 1 + stringBody r
stringBody []         = 0

charLiteral :: String -> Maybe Int
charLiteral ('\\':c:r) =
    let (esc, r') = span isAlphaNum r
    in case (c, r') of
        (_, '\'':_) -> Just (3 + length esc)
        _           -> Nothing
charLiteral (c:'\'':_) | c /= '\\' = Just 2
charLiteral _ = Nothing

number :: String -> Int
number s =
    let (a, r) = span (\c -> isAlphaNum c || c == '_') s
    in case r of
        ('.':d:r') | isDigit d -> length a + 2 + length (takeWhile isAlphaNum r')
        _                      -> length a

-- | En uzun sembol dizisi. Efekt açılışları (@:<@, @-<@, @=<@) ayrı token'dır.
symbolRun :: String -> Int
symbolRun s
    | any (`isPrefixOf` s) [":<", "-<", "=<"], take 3 s `notElem` ["=<<", "-<<", ":<<"] = 2
    | ">:" `isPrefixOf` s = 1
    | otherwise = go (0 :: Int) s
    where
        go n str@(c:r)
            | n > 0 && (any (`isPrefixOf` str) compounds || "//" `isPrefixOf` str || "/*" `isPrefixOf` str) = n
            -- "+$ad": "$ad" ayrı bir sözcüktür
            | n > 0, c `elem` "$#", (d:_) <- r, isIdentStart d = n
            | isSymbolic c && c /= '\'' = go (n + 1) r
            | otherwise = max 1 n
        go n [] = max 1 n

wholeDirective :: String -> Int
wholeDirective s
    | disabled = deadBlock 0 s
    | bare = n + length gap + directiveLength (drop (n + length gap) s)
    | otherwise = n
    where
        n = directiveLength s
        disabled = take 2 (words (map unparen (takeWhile (/= '\n') s))) == ["#if", "0"]
        unparen c = if c == '(' || c == ')' then ' ' else c
        bare = words (take n s) `elem` [["#define"], ["#"]]
        -- "#define // not" sonrasında ad ve değer alt satırdadır
        gap =
            let spaces = takeWhile isSpace (drop n s)
                after = drop (n + length spaces) s
            in if "//" `isPrefixOf` after
                then let comment = takeWhile (/= '\n') after
                     in spaces ++ comment ++ takeWhile isSpace (drop (length comment) after)
                else spaces

-- | @#if 0@ ile eşleşen @#endif@ satırının sonuna kadar.
deadBlock :: Int -> String -> Int
deadBlock depth s =
    let (l, rest) = break (== '\n') s
        name = takeWhile isAlpha (drop 1 (dropWhile isSpace l))
        opens = "#if" `isPrefixOf` dropWhile isSpace l
        closes = "#" `isPrefixOf` dropWhile isSpace l && name == "endif"
        depth' = depth + fromEnum opens - fromEnum closes
    in case rest of
        (_:r) | not (closes && depth' == 0) -> length l + 1 + deadBlock depth' r
        _ -> length l

-- | Satır sonuna kadar; @\\@ ile biten satırlar devam eder.
directiveLength :: String -> Int
directiveLength s =
    let (a, r) = break (== '\n') s
    in case (reverse a, r) of
        ('\\':_, _:r') -> length a + 1 + directiveLength r'
        _              -> length (stripComment a)
    where
        stripComment a = reverse (dropWhile isSpace (reverse (cut a)))
        cut ('/':'/':_) = []
        cut ('(':'*':_) = []
        cut (c:r)       = c : cut r
        cut []          = []

newlines :: String -> Int
newlines = length . filter (== '\n')

isCode :: Raw -> Bool
isCode r = case rKind r of
    RCode _ -> True
    _       -> False

-- | Token'lar; sonuncusu dosya sonunu ('End') ve oradaki yorumları taşır.
tokenize :: String -> [Tok]
tokenize = unquotes Nothing . build 0 [] 0 True . scan
    where
        -- makrolarda ",(x)": önünde işlenen olmayan, "(" bitişik virgül operatördür
        unquotes prev (c : o : rest)
            | tText c == ",", tText o == "(", tGlued o, maybe True noOperand prev =
                let c' = c { tKind = Symbol } in c' : unquotes (Just c') (o : rest)
        unquotes _ (t : rest) = t : unquotes (Just t) rest
        unquotes _ [] = []
        noOperand p = tKind p `elem` [Symbol, Open, Separator]
            || (tKind p == Word && tText p `elem` beforeOperand)
        -- ardından ancak bir işlenen gelebilecek sözcükler
        beforeOperand =
            [ "if", "sif", "then", "else", "case", "case+", "case-", "scase", "of", "in", "let", "begin", "when"
            , "val", "val+", "val-", "var", "andalso", "orelse", "$showtype", "$raise", "$delay", "$ldelay" ]

        -- lead: sıradaki token'ın önünde biriken yorumlar (ters sırada)
        build i lead nl glued (r:rs)
            | rKind r == RSpace = build i lead (nl + newlines (rText r)) False rs
            | RComment k <- rKind r =
                let c = Comment k (strip k (rText r)) (rColumn r) (max 0 (nl - 1)) False
                in build i (c : lead) 0 False rs
            | RCode k <- rKind r =
                let (trailing, rest, nl', glued') = trail rs
                    tok = Tok (rText r) k glued (reverse lead) trailing (max 0 (nl - 1)) i
                in tok : build (i + 1) [] nl' glued' rest
        build i lead nl _ [] = [Tok "" End False (reverse lead) [] (max 0 (nl - 1)) i]
        build i lead nl glued (_:rs) = build i lead nl glued rs

        strip LineComment t = reverse (dropWhile isSpace (reverse t))
        strip _ t           = t

        -- token'la aynı satırda başlayan yorumlar
        trail rs = case rs of
            (s:c@(Raw (RComment k) _ _):more)
                | rKind s == RSpace, newlines (rText s) == 0, k /= Directive -> take1 k c more
            (c@(Raw (RComment k) _ _):more) | k /= Directive -> take1 k c more
            (s:more) | rKind s == RSpace -> ([], more, newlines (rText s), False)
            _ -> ([], rs, 0, True)

        take1 k c more =
            let (others, rest, nl, _) = trail more
                inline = lineHasCode rest && nl == 0
                this = Comment k (strip k (rText c)) (rColumn c) 0 inline
            in (this : others, rest, nl, False)

        lineHasCode (r:rs)
            | isCode r = True
            | rKind r == RSpace = newlines (rText r) == 0 && lineHasCode rs
            | rKind r == RComment BlockComment = lineHasCode rs
            | otherwise = False
        lineHasCode [] = False

codeTexts :: String -> [String]
codeTexts = map rText . filter isCode . scan

commentTexts :: String -> [String]
commentTexts = concatMap comment . scan
    where
        comment r = case rKind r of
            RComment _ -> [reverse (dropWhile isSpace (reverse (rText r)))]
            _          -> []
