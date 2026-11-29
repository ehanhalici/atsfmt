#include "share/atspre_staload.hats"
staload "libats/libc/SATS/stdio.sats"
staload UN = "prelude/SATS/unsafe.sats"
typedef point = @{x = int, y = int}
typedef size2 = @{w = int, h = int}
datatype color = Red | Green
val width = 80
val height = 25
var counter: int = 0
fun area(w: int, h: int): int = w * h
// end of [area]
// ikinci fonksiyon
fun perimeter(w: int, h: int): int = 2 * (w + h)
overload peri with perimeter
fun even(n: int): bool = if n = 0 then true else odd(n - 1)
and odd(n: int): bool = if n = 0 then false else even(n - 1)
extern fun greet(): void
implement greet() = println!("merhaba")
val total = area(width, height)
implement main0() = let
  val a = 1
  val b = 2
  fun loop(i: int): void = if i < 3 then loop(i + 1)
  val () = loop(0)
  prval () = ()
in
  println!(a + b)
end
extern fun seg_reset(s: seg): void = "mac#c_seg_reset"
extern fun seg_magic(s: seg): int = "mac#c_seg_magic"
extern fun seg_size(s: seg): int
overload size with seg_size
extern praxi lemma_seg{n:nat}(int n): void
extern fun seg_name(s: seg): string = "c_seg_name"
fun greeting(): string = "merhaba"
extern fun after(s: seg): int
val last = 1
