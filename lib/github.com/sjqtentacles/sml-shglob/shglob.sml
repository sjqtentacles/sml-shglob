structure ShGlob :> SHGLOB =
struct
  fun matchGlob pat s = match (String.explode pat, String.explode s)
  and match ([], []) = true
    | match (#"*" :: ps, ss) = match (ps, ss) orelse (case ss of [] => false | _ :: ts => match (#"*" :: ps, ts))
    | match (#"?" :: ps, c :: ss) = match (ps, ss)
    | match (p :: ps, c :: ss) = p = c andalso match (ps, ss)
    | match _ = false

  fun splitCommas s =
    let
      val n = String.size s
      fun scan (i, depth, start, acc) =
        if i >= n then rev (String.substring (s, start, n - start) :: acc)
        else
          let val c = String.sub (s, i)
          in if c = #"," andalso depth = 0 then scan (i + 1, 0, i + 1, String.substring (s, start, i - start) :: acc)
             else scan (i + 1, if c = #"{" then depth + 1 else if c = #"}" then depth - 1 else depth, start, acc) end
    in scan (0, 0, 0, []) end

  fun expandBraces s =
    let
      val n = String.size s
      fun findBrace i =
        if i >= n then NONE
        else if String.sub (s, i) = #"{" then SOME i else findBrace (i + 1)
    in
      case findBrace 0 of
          NONE => [s]
        | SOME b =>
            let
              fun findClose j = if j >= n then n else if String.sub (s, j) = #"}" then j else findClose (j + 1)
              val e = findClose (b + 1)
              val pre = String.substring (s, 0, b)
              val post = if e + 1 >= n then "" else String.substring (s, e + 1, n - e - 1)
              val alts = splitCommas (String.substring (s, b + 1, e - b - 1))
              val rest = expandBraces post
            in List.concat (List.map (fn alt => List.map (fn r => pre ^ alt ^ r) rest) alts) end
    end
end
