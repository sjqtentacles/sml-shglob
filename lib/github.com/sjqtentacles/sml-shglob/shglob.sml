(* shglob.sml — shell glob matching and brace expansion. *)

structure ShGlob :> SHGLOB =
struct
  (* Parse a bracket class starting just after the leading '['. Returns
     (membershipPredicate, remainingPatternChars). A leading '!' or '^' negates;
     a ']' immediately after the (optional) negator is a literal, and "\x" is the
     literal x anywhere in the class. Ranges a-z are supported. If no closing ']' is found, treat '[' as a literal (handled by
     caller via NONE). *)
  fun parseClass (norm, ps) =
    let
      val (neg, ps1) =
        case ps of
            (#"!" :: rest) => (true, rest)
          | (#"^" :: rest) => (true, rest)
          | _ => (false, ps)
      (* collect class items until unescaped ']' (but a ']' as first item is
         literal); each item records whether it was escaped, so that an escaped
         '-' does not form a range *)
      fun collect (acc, first, cs) =
        case cs of
            [] => NONE  (* unterminated *)
          | (#"]" :: rest) =>
              if first then collect ((#"]", false) :: acc, false, rest)
              else SOME (List.rev acc, rest)
          | (#"\\" :: c :: rest) => collect ((c, true) :: acc, false, rest)
          | (c :: rest) => collect ((c, false) :: acc, false, rest)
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
                  | ((a, _) :: (#"-", false) :: (b, _) :: more) =>
                      (Char.ord (norm a) <= Char.ord c andalso Char.ord c <= Char.ord (norm b))
                      orelse member c more
                  | ((a, _) :: more) => norm a = c orelse member c more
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

  (* numeric range {m..n} -> SOME (its two bounds), as text and value *)
  fun numericRange body =
    case String.fields (fn c => c = #".") body of
        [a, "", b] =>  (* "1..3" splits on '.' to ["1","","3"] *)
          (case (boundedInt a, boundedInt b) of
               (SOME lo, SOME hi) => SOME ((a, lo), (b, hi))
             | _ => NONE)
      | _ => NONE
  (* Bounded int parse: accept only values representable in a 32-bit int so
     that behavior is identical whether Int is 32-bit (MLton) or 63-bit
     (Poly/ML).  Int.fromString RAISES Overflow past the fixed Int width, so
     on an untrusted brace body we parse via IntInf and range-check instead.
     fromString also skips leading space, reads '~' as a sign and ignores
     trailing text, so check first that s is exactly [+-]?[0-9]+. *)
  and boundedInt s =
    if not (isInteger (String.explode s)) then NONE
    else
      case IntInf.fromString s of
          SOME n => if n >= ~2147483648 andalso n <= 2147483647
                    then SOME (IntInf.toInt n) else NONE
        | NONE => NONE
  and isInteger cs =
    let val ds = case cs of
                     #"+" :: rest => rest
                   | #"-" :: rest => rest
                   | _ => cs
    in not (List.null ds) andalso List.all Char.isDigit ds end

  (* the numerals from lo to hi (either order), zero-padded if a bound is *)
  fun expandRange ((a, lo), (b, hi)) =
    let
      val width = Int.max (String.size a, String.size b)
      fun pad i =
        let
          val raw = Int.toString (Int.abs i)
          val sign = if i < 0 then "-" else ""
          val padded = StringCvt.padLeft #"0" (width - String.size sign) raw
        in sign ^ padded end
      fun plain i = String.map (fn #"~" => #"-" | c => c) (Int.toString i)
      (* only pad when a leading zero was present in either bound *)
      val doPad = (String.size a > 1 andalso String.sub (a, 0) = #"0")
                  orelse (String.size b > 1 andalso String.sub (b, 0) = #"0")
      val fmt = if doPad then pad else plain
      (* build from the last item back to lo, never stepping past a bound *)
      val step = if lo <= hi then ~1 else 1
      fun go (i, acc) =
        if i = lo then fmt i :: acc else go (i + step, fmt i :: acc)
    in go (hi, []) end

  (* remove the backslash from "\{", "\}" and "\," in a fully-expanded leaf
     string; other escapes are left for the glob matcher *)
  fun unescape s =
    let
      val n = String.size s
      fun go (i, acc) =
        if i >= n then String.implode (List.rev acc)
        else case String.sub (s, i) of
                 #"\\" =>
                   if i + 1 < n then
                     let val c = String.sub (s, i + 1)
                     in
                       if c = #"{" orelse c = #"}" orelse c = #","
                       then go (i + 2, c :: acc)
                       else go (i + 2, c :: #"\\" :: acc)
                     end
                   else go (i + 1, #"\\" :: acc)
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
                         SOME range => expandRange range
                       | NONE =>
                           (case splitCommas body of
                                [_] => (* neither a list nor a range: the
                                          braces are ordinary characters *)
                                  List.map (fn b => "{" ^ b ^ "}") (expandRaw body)
                              | items => List.concat (List.map expandRaw items))
                   (* pre holds no brace, and alts are fully expanded *)
                   val restExpanded = expandRaw post
                 in
                   List.concat
                     (List.map
                        (fn alt => List.map (fn r => pre ^ alt ^ r) restExpanded)
                        alts)
                 end)

  fun expandBraces s = List.map unescape (expandRaw s)

  (* Mirrors expandRaw: alternatives times the expansions of what follows. *)
  fun countBraces s : IntInf.int =
    case findOpen s of
        NONE => 1
      | SOME b =>
          (case findClose (s, b) of
               NONE => 1
             | SOME e =>
                 let
                   val body = String.substring (s, b + 1, e - b - 1)
                   val post = String.extract (s, e + 1, NONE)
                   val alts =
                     case numericRange body of
                         SOME ((_, lo), (_, hi)) =>
                           IntInf.abs (IntInf.fromInt hi - IntInf.fromInt lo) + 1
                       | NONE =>
                           List.foldl (fn (alt, n) => countBraces alt + n) 0
                             (splitCommas body)
                 in alts * countBraces post end)

  fun expandBracesBounded limit s =
    if countBraces s > IntInf.fromInt limit then NONE else SOME (expandBraces s)
end
