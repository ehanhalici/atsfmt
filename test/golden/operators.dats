fun space(c: int): bool = ieq(c, 32) orelse ieq(c, 9) orelse ieq(c, 10)
fun both(a: bool, b: bool): bool = a andalso b
fun mask(a: int, b: int): int = (a land b) lor 1
fun differs(a: int, b: int): bool = a <> b andalso a < b

val paren1 = 2 * (w + h)
val paren2 = x - (y + 1)
val paren3 = a+(b)/(c) - (d) * (e)
val paren4 = - (x) + (~ (y))
val paren5 = a % (b)
