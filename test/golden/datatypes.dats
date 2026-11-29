datatype Pane = PaneLeft | PaneRight
datatype Lock = Busy of (int) | Held() | Free
datatype Mode =
  | Normal
  | SelfTest
dataprop EQINT(int, int) = {x:int} EQINT(x, x)
fun code(p: Pane): int = case+ p of PaneLeft() => 0 | PaneRight() => 1
