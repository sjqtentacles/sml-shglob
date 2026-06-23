(* shglob.sig — shell glob matching and brace expansion. *)

signature SHGLOB =
sig
  val matchGlob : string -> string -> bool
  val expandBraces : string -> string list
end
