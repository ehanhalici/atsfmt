staload UN = "prelude/SATS/unsafe.sats"
%{^
#include <stdio.h>
%} // başlık sonu

local
%{
int atsfmt_x = 0;
%}
in
  val a = 1
end

macdef orelse1 (x, y) = (if ,(x) then true else ,(y)): bool
macdef height(t) = (case+ ,(t) of | B(h) => h | E() => 0)
macdef shown(x) = $showtype ,(x)
fun f (a: int, b: int): int = g(a, (b))
