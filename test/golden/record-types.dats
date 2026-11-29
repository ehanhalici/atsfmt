typedef XI2DevInfo = @{
  deviceid= int,
  is_stylus= int,
  last_pressure= double
}
typedef point = @{x = int, y = int}
typedef box = '{value= int}
vtypedef buf = [l:agz] @{p = ptr l, n = int} // arabellek
typedef nested = @{origin = @{x = int, y = int}, size = int}
typedef timespec = $extype_struct"struct timespec" of {tv_sec= lint, tv_nsec= lint}
typedef plain = int
typedef pair = @(int, int)
typedef boxed = ref(@{a = int})
fun area(r: @{w = int, h = int}): int = r.w * r.h
val origin = @{x = 0, y = 0}
typedef commented = @{
  a = int, // birinci
  b = int  // ikinci
}
