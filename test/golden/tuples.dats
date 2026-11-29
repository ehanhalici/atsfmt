typedef Queried = @(bool, int)
fun split(x: int): @(int, int) = @(x, x)
fun pick(r: Read): int = case+ r of
  | @{found=true, at=p} => p
  | @{found=false, at=_} => ~1
fun open_pair(): int = let val @(ok, count) = split(1) in count end
val r = @{view= ~1, entry=0}
val v = r.view
