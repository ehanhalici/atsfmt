#ifndef GUARD_HATS
#define GUARD_HATS
#include "share/atspre_staload.hats"
staload "mem.sats"
(* A comment before a datatype *)
datatype Mode = | Normal | SelfTest
datatype tree(a:t@ype) = Leaf of () | Node of (tree a, a, tree a)
dataprop FACT(int, int) = | FACTbas(0, 1) | {n:pos}{r:int} FACTind(n, n*r) of FACT(n-1, r)
typedef point = @{x= int, y= int}
macdef pair(a, b) = @(,(a), ,(b))
extern fun fact {n:nat} (n: int n): [r:int] (FACT(n, r) | int r)
implement fact {n} (n) = let
fun loop {i:nat | i <= n} {r:int} .<n-i>. (pf: FACT(i, r) | n: int n, i: int i, r: int r): [r:int] (FACT(n, r) | int r) =
if i < n then let val (pfmul | r1) = imul2 (i+1, r) in loop (FACTind(pf, pfmul) | n, i+1, r1) end else (pf | r)
in loop (FACTbas() | n, 0, 1) end
local
var cnt: int = 0
in
fun next (): int = (cnt := cnt + 1; cnt)
end
fun f (x: int): int = loop (x) where { fun loop (i: int): int = if i > 0 then loop (i-1) else i }
#endif
