(* shglob.sml — shell glob matching and brace expansion. *)

structure ShGlob :> SHGLOB =
struct
  (* Parse a bracket class starting just after the leading '['. Returns
     (membershipPredicate, remainingPatternChars). A leading '!' or '^' negates;
     a ']' immediately after the (optional) negator is a literal. Ranges a-z are
     supported. If no closing ']' is found, treat '[' as a literal (handled by
     caller via NONE). *)
  fun parseClass (norm, ps) =
    let
      val (neg, ps1) =
        case ps of
            (#"!" :: rest) => (true, rest)
          | (#"^" :: rest) => (true, rest)
          | _ => (false, ps)
      (* collect class items until unescaped ']' (but a ']' as first item is literal) *)
      fun collect (acc, first, cs) =
        case cs of
            [] => NONE  (* unterminated *)
          | (#"]" :: rest) =>
              if first then collect (#"]" :: acc, false, rest)
              else SOME (List.rev acc, rest)
          | (c :: rest) => collect (c :: acc, false, rest)
      val items = collect ([], true, ps1)
    in
      case items of
          NONE => NONE
        | SOME (chs, rest) =>
            let
              (* build a membership test over the raw item chars, handling ranges.
                 `norm` is applied so case-insensitive matching folds class chars. *)
              fun member c its =
                case its of
                    [] => false
                  | (a :: #"-" :: b :: more) =>
                      (Char.ord (norm a) <= Char.ord c andalso Char.ord c <= Char.ord (norm b))
                      orelse member c more
                  | (a :: more) => norm a = c orelse member c more
              fun pred c = let val m = member (norm c) chs in if neg then not m else m end
            in SOME (pred, rest) end
    end

  (* Core matcher over char lists. `eq` compares a literal pattern char to a
     subject char (for case-insensitive matching). `norm` is the matching
     char-normalizer used for class membership (identity or Char.toLower). *)
  fun matchWith (eq, norm) =
    let
      fun m (ps, ss) =
        case (ps, ss) of
            ([], []) => true
          | (#"\\" :: p :: ps', c :: ss') => eq (p, c) andalso m (ps', ss')
          | (#"\\" :: [], _) => false
          | (#"*" :: ps', _) =>
              m (ps', ss) orelse (case ss of [] => false | _ :: ts => m (#"*" :: ps', ts))
          | (#"?" :: ps', _ :: ss') => m (ps', ss')
          | (#"[" :: ps', c :: ss') =>
              (case parseClass (norm, ps') of
                   SOME (pred, rest) => pred c andalso m (rest, ss')
                 | NONE => (case ss of (* literal '[' *)
                              c2 :: ss2 => eq (#"[", c2) andalso m (ps', ss2)
                            | [] => false))
          | (p :: ps', c :: ss') => eq (p, c) andalso m (ps', ss')
          | _ => false
    in m end

  fun matchGlob pat s =
    (matchWith (fn (p, c) => p = c, fn c => c)) (String.explode pat, String.explode s)

  fun matchGlobCI pat s =
    (matchWith (fn (p, c) => Char.toLower p = Char.toLower c, Char.toLower))
      (String.explode pat, String.explode s)

  (* Path matching: split both into '/'-separated segments. A "**" pattern
     segment matches zero or more subject segments; other segments match exactly
     one subject segment via matchGlob (so '*' does not cross '/'). *)
  fun splitSlash s = String.fields (fn c => c = #"/") s

  fun matchPath pat s =
    let
      val pSegs = splitSlash pat
      val sSegs = splitSlash s
      fun go (ps, ss) =
        case (ps, ss) of
            ([], []) => true
          | ("**" :: ps', _) =>
              go (ps', ss)  (* ** matches zero segments *)
              orelse (case ss of [] => false | _ :: ss' => go ("**" :: ps', ss'))
          | (p :: ps', s0 :: ss') => matchGlob p s0 andalso go (ps', ss')
          | _ => false
    in go (pSegs, sSegs) end

  (* ---- Brace expansion ---- *)

  (* find the matching close brace for the '{' at index `open_`, honoring nesting *)
  fun findClose (s, open_) =
    let
      val n = String.size s
      fun go (i, depth) =
        if i >= n then NONE
        else
          case String.sub (s, i) of
              #"\\" => go (i + 2, depth)
            | #"{" => go (i + 1, depth + 1)
            | #"}" => if depth = 1 then SOME i else go (i + 1, depth - 1)
            | _ => go (i + 1, depth)
    in go (open_, 0) end

  (* split top-level commas in the brace body, honoring nesting and escapes *)
  fun splitCommas s =
    let
      val n = String.size s
      fun scan (i, depth, start, acc) =
        if i >= n then List.rev (String.substring (s, start, n - start) :: acc)
        else
          case String.sub (s, i) of
              #"\\" => scan (i + 2, depth, start, acc)
            | #"," => if depth = 0
                      then scan (i + 1, 0, i + 1, String.substring (s, start, i - start) :: acc)
                      else scan (i + 1, depth, start, acc)
            | #"{" => scan (i + 1, depth + 1, start, acc)
            | #"}" => scan (i + 1, depth - 1, start, acc)
            | _ => scan (i + 1, depth, start, acc)
    in scan (0, 0, 0, []) end

  (* find the first unescaped '{' *)
  fun findOpen s =
    let
      val n = String.size s
      fun go i =
        if i >= n then NONE
        else case String.sub (s, i) of
                 #"\\" => go (i + 2)
               | #"{" => SOME i
               | _ => go (i + 1)
    in go 0 end

  (* numeric range {m..n} -> SOME list of zero-padded numerals, else NONE *)
  fun numericRange body =
    case String.fields (fn c => c = #".") body of
        [a, "", b] => expandRange (a, b)  (* "1..3" splits on '.' to ["1","","3"] *)
      | _ => NONE
  (* Bounded int parse: accept only values representable in a 32-bit int so
     that behavior is identical whether Int is 32-bit (MLton) or 63-bit
     (Poly/ML).  Int.fromString RAISES Overflow past the fixed Int width, so
     on an untrusted brace body we parse via IntInf and range-check instead. *)
  and boundedInt s =
    case IntInf.fromString s of
        SOME n => if n >= ~2147483648 andalso n <= 2147483647
                  then SOME (IntInf.toInt n) else NONE
      | NONE => NONE
  and expandRange (a, b) =
    case (boundedInt a, boundedInt b) of
        (SOME lo, SOME hi) =>
          let
            val width = Int.max (String.size a, String.size b)
            fun pad i =
              let
                val raw = Int.toString (Int.abs i)
                val sign = if i < 0 then "-" else ""
                val padded = StringCvt.padLeft #"0" (width - String.size sign) raw
              in sign ^ padded end
            (* only pad when a leading zero was present in either bound *)
            val doPad = (String.size a > 1 andalso String.sub (a, 0) = #"0")
                        orelse (String.size b > 1 andalso String.sub (b, 0) = #"0")
            fun fmt i = if doPad then pad i else Int.toString i
            fun up i = if i > hi then [] else fmt i :: up (i + 1)
            fun down i = if i < hi then [] else fmt i :: down (i - 1)
          in SOME (if lo <= hi then up lo else down lo) end
      | _ => NONE

  (* remove escaping backslashes from a fully-expanded leaf string *)
  fun unescape s =
    let
      val n = String.size s
      fun go (i, acc) =
        if i >= n then String.implode (List.rev acc)
        else case String.sub (s, i) of
                 #"\\" => if i + 1 < n then go (i + 2, String.sub (s, i + 1) :: acc)
                          else go (i + 1, acc)
               | c => go (i + 1, c :: acc)
    in go (0, []) end

  fun expandRaw s =
    case findOpen s of
        NONE => [s]
      | SOME b =>
          (case findClose (s, b) of
               NONE => [s]  (* unbalanced -> literal *)
             | SOME e =>
                 let
                   val pre = String.substring (s, 0, b)
                   val body = String.substring (s, b + 1, e - b - 1)
                   val post = String.substring (s, e + 1, String.size s - e - 1)
                   val alts =
                     case numericRange body of
                         SOME ns => ns
                       | NONE => splitCommas body
                   val restExpanded = expandRaw post
                 in
                   List.concat
                     (List.map
                        (fn alt =>
                           List.concat
                             (List.map (fn r => expandRaw (pre ^ alt ^ r)) restExpanded))
                        alts)
                 end)

  fun expandBraces s = List.map unescape (expandRaw s)
end
