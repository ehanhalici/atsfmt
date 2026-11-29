%{^
#include "x.h"
%}
fun f(pf: !Ingress (* the proof *), x: int): int =
  case+ x of
  (* zero first *)
  | 0 => 1 (* one *)

  | _ => let
    val () = println! ("a very long message that does not fit", " on one line of eighty columns", 42, x) // why
    (* before in *)
  in 2 end // other
////
everything after this is ignored (
