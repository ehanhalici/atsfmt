-- | @--check@ çıktısı: rustfmt'ın "Diff in dosya:satır:" biçimi.
module Diff ( report
            ) where

import           Data.Array (listArray, (!))

data Line = Same String | Old String | New String

contextSize :: Int
contextSize = 3

-- | Satır sonu dahil karşılaştırmak için: sondaki boş parça korunur.
splitLines :: String -> [String]
splitLines s = case break (== '\n') s of
    (a, _:rest) -> a : splitLines rest
    (a, [])     -> [a]

-- | En uzun ortak alt diziye dayalı satır farkı; ortak baş ve son önceden ayrılır.
diff :: [String] -> [String] -> [Line]
diff xs ys = map Same prefix ++ middle ++ map Same suffix
    where
        common l r = length (takeWhile id (zipWith (==) l r))
        p = common xs ys
        (prefix, xs') = splitAt p xs
        ys' = drop p ys
        q = common (reverse xs') (reverse ys')
        suffix = drop (length xs' - q) xs'
        a = take (length xs' - q) xs'
        b = take (length ys' - q) ys'
        n = length a
        m = length b
        av = listArray (0, n - 1) a
        bv = listArray (0, m - 1) b
        table = listArray ((0, 0), (n, m)) [ lcs i j | i <- [0 .. n], j <- [0 .. m] ]
        lcs :: Int -> Int -> Int
        lcs i j
            | i == n || j == m = 0
            | av ! i == bv ! j = 1 + table ! (i + 1, j + 1)
            | otherwise = max (table ! (i + 1, j)) (table ! (i, j + 1))
        walk i j
            | i < n && j < m && av ! i == bv ! j = Same (av ! i) : walk (i + 1) (j + 1)
            | i < n && (j == m || table ! (i + 1, j) >= table ! (i, j + 1)) = Old (av ! i) : walk (i + 1) j
            | j < m = New (bv ! j) : walk i (j + 1)
            | otherwise = []
        middle = walk 0 0

-- | Farkları, çevresinde 'contextSize' satırla öbeklere ayırır. Her öbek
-- girdideki ilk satır numarasıyla döner.
hunks :: [Line] -> [(Int, [Line])]
hunks = go 1 (contextSize + 1) [] Nothing
    where
        go _ _ _ current [] = flush current
        go n since context current (l:ls) = case l of
            Same _
                | since < contextSize -> go (n + 1) (since + 1) context (add [l] current) ls
                | otherwise -> go (n + 1) (since + 1) (takeLast contextSize (context ++ [l])) current ls
            _ ->
                let fresh = since >= contextSize || null current
                    (done, open)
                        | fresh = (flush current, Just (n - length context, []))
                        | otherwise = ([], current)
                    n' = case l of
                        Old _ -> n + 1
                        _     -> n
                in done ++ go n' 0 [] (add (context ++ [l]) open) ls
        add new = fmap (\(start, body) -> (start, body ++ new))
        flush = maybe [] pure
        takeLast k s = drop (length s - k) s

paint :: Bool -> Line -> String
paint colour l = case l of
    Same s -> " " ++ s ++ "\n"
    Old s  -> wrap "31" ('-' : s) ++ "\n"
    New s  -> wrap "32" ('+' : s) ++ "\n"
    where wrap code s = if colour then "\ESC[" ++ code ++ "m" ++ s ++ "\ESC[m" else s

report :: Bool -> FilePath -> String -> String -> String
report colour name old new = concatMap hunk (hunks (diff (splitLines old) (splitLines new)))
    where hunk (start, body) = "Diff in " ++ name ++ ":" ++ show start ++ ":\n" ++ concatMap (paint colour) body
