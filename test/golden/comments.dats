#ifndef GUARD_HATS
#define GUARD_HATS

(* A module comment, with a (* nested (* comment (* four deep *) *) *) *)
#include "share/atspre_define.hats" // trailing

fun f(pf: !Ingress (* the proof *), x: int): int =
  case+ x of
  (* zero first *)
  | 0 => 1 (* one *)
  | _ => 2 // other

#if 0
this is disabled and need not parse (
#endif

#endif
