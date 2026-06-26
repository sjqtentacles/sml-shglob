(* shglob.sig — shell glob matching and brace expansion. *)

signature SHGLOB =
sig
  (* '*' matches any run of characters, '?' one character, [..] a class
     (ranges a-z, leading ! or ^ negates), '\' escapes the next metachar. *)
  val matchGlob   : string -> string -> bool
  (* Case-insensitive variant of matchGlob. *)
  val matchGlobCI : string -> string -> bool
  (* Path-aware: '*'/'?'/'[..]' never cross '/', a '**' segment does. *)
  val matchPath   : string -> string -> bool
  (* Recursive brace expansion, including numeric ranges {m..n} and
     zero-padded ranges {01..10}. Backslash escapes a metachar. *)
  val expandBraces : string -> string list
end
