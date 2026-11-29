fun classify(c: int): int = if c < 0 then ~1 else if c = 0 then 0 else 1
fun skip(b: !Buf, p: int, m: int, e: int): int = if p < 0 then let val () = report_negative_start_position(p) in m end else if e < 0 then p else if e <= m then (if p <= e then scan(b, e, p) else p) else m
fun digit(c: int): bool = c >= 48 andalso c <= 57
fun long(a: bool, b: bool): int = if a andalso b andalso very_long_condition_name_here(a) orelse another_condition(a, b) then 1 else 2
