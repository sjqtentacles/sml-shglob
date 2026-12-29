(* shglob.sig — shell glob matching and brace expansion. *)

signature SHGLOB =
sig
  (* '*' matches any run of characters, '?' one character, [..] a class
     (ranges a-z, leading ! or ^ negates), '\' escapes the next metachar,
     inside a class too. *)
  val matchGlob   : string -> string -> bool
  (* Case-insensitive variant of matchGlob. *)
  val matchGlobCI : string -> string -> bool
  (* Path-aware: '*'/'?'/'[..]' never cross '/', a '**' segment does. *)
  val matchPath   : string -> string -> bool
  (* Recursive brace expansion, including numeric ranges {m..n} and
     zero-padded ranges {01..10}. Braces around neither a comma list nor a
     range, such as {} or {a}, are kept as they are, and so is a brace without
     a partner. Backslash escapes '{', '}' and ','; those
     backslashes are removed and every other escape is kept, so the results
     can be passed on to the matchers above. The result is built in full: for
     untrusted input use countBraces or expandBracesBounded. *)
  val expandBraces : string -> string list
  (* Number of strings expandBraces returns, computed without building them. *)
  val countBraces : string -> IntInf.int
  (* expandBraces, or NONE if it would return more than `limit` strings. *)
  val expandBracesBounded : int -> string -> string list option
end
