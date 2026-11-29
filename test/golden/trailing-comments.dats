val x = y // c1
typedef t = int // c2
datatype color = Red | Green // c3
val g = if x > 0 then 1 else 2 // c4
fun f(): int = 1 // c5
val z = f(a) // c6
val h = (a, b) // c7
fun k(n: int): int = case+ n of
  | 0 => 1 // c8
  | _ => g(n) // c9
implement main0() = begin print(1); print(2) end // c10
val u = let val a = 1 in a end // c11
val s = a + b (* blok *)
val long = if some_condition_name > 100 then compute_first(1) else compute_other(2) // c12
val p = (a + b // c13
  )
