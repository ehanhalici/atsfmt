datatype SliderId = | SliderSize | SliderOpaque | SliderSharp | SliderGrain
datatype color = Red | Green // renk
datatype box = Box of int
datavtype res(a:vt@ype) = | none_vt(a) of () | some_vt(a) of (a)
datasort mode = DrawMode | EraseMode
datatype tree = Leaf of () | Node of (tree, int, tree) and forest = Nil of () | Cons of (tree, forest)
typedef a = @{x = int} and b = @{y = int}
fun even(n: int): bool = if n = 0 then true else odd(n - 1)
and odd(n: int): bool = if n = 0 then false else even(n - 1)
