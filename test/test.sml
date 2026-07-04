structure Tests =
struct
  open Harness
  structure G = ShGlob
  fun run () =
  let
    val () = section "glob match basics"
    val () = check "star matches all" (G.matchGlob "*" "anything.txt")
    val () = check "literal" (G.matchGlob "foo" "foo")
    val () = check "question mark" (G.matchGlob "f?o" "fao")
    val () = check "no match" (not (G.matchGlob "foo" "bar"))
    val () = check "suffix" (G.matchGlob "*.sml" "foo.sml")
    val () = check "suffix neg" (not (G.matchGlob "*.sml" "foo.mlb"))

    val () = section "character classes"
    val () = check "[a-z]* matches hello" (G.matchGlob "[a-z]*" "hello")
    val () = check "[a-z]* rejects 9ello" (not (G.matchGlob "[a-z]*" "9ello"))
    val () = check "[!0-9]* matches abc" (G.matchGlob "[!0-9]*" "abc")
    val () = check "[!0-9]* rejects 1bc" (not (G.matchGlob "[!0-9]*" "1bc"))
    val () = check "[^0-9]* matches abc" (G.matchGlob "[^0-9]*" "abc")
    val () = check "f[aeiou]o matches foo" (G.matchGlob "f[aeiou]o" "foo")
    val () = check "f[aeiou]o rejects fxo" (not (G.matchGlob "f[aeiou]o" "fxo"))
    val () = check "literal ] in class" (G.matchGlob "[]a]" "]")
    val () = check "unterminated [ is literal" (G.matchGlob "[abc" "[abc")

    val () = section "escaping"
    val () = check "escaped star literal" (G.matchGlob "a\\*b" "a*b")
    val () = check "escaped star rejects" (not (G.matchGlob "a\\*b" "axb"))
    val () = check "escaped question" (G.matchGlob "a\\?b" "a?b")

    val () = section "case-insensitive"
    val () = check "CI suffix" (G.matchGlobCI "*.SML" "foo.sml")
    val () = check "CI literal" (G.matchGlobCI "FOO" "foo")
    val () = check "CI class" (G.matchGlobCI "[A-Z]*" "hello")

    val () = section "matchPath"
    val () = check "* does not cross slash" (not (G.matchPath "*.sml" "a/b.sml"))
    val () = check "segment match" (G.matchPath "a/*.sml" "a/b.sml")
    val () = check "** crosses slash" (G.matchPath "**/*.sml" "a/b/c.sml")
    val () = check "** matches zero segs" (G.matchPath "**/c.sml" "c.sml")
    val () = check "** in middle" (G.matchPath "a/**/d.sml" "a/b/c/d.sml")
    val () = check "no match path" (not (G.matchPath "a/*.sml" "a/b/c.sml"))

    val () = section "brace expansion"
    val () = checkStringList "a{b,c}d" (["abd","acd"], G.expandBraces "a{b,c}d")
    val () = checkStringList "no braces" (["plain"], G.expandBraces "plain")
    val () = checkStringList "x{1,2}y{3,4}" (["x1y3","x1y4","x2y3","x2y4"], G.expandBraces "x{1,2}y{3,4}")
    val () = checkStringList "nested {a,{b,c}}" (["a","b","c"], G.expandBraces "{a,{b,c}}")
    val () = checkStringList "numeric range {1..3}" (["1","2","3"], G.expandBraces "{1..3}")
    val () = checkStringList "descending {3..1}" (["3","2","1"], G.expandBraces "{3..1}")
    val () = checkStringList "padded {01..03}" (["01","02","03"], G.expandBraces "{01..03}")
    val () = checkStringList "prefixed range pre{1..2}" (["pre1","pre2"], G.expandBraces "pre{1..2}")
    val () = checkStringList "escaped brace" (["a{b}"], G.expandBraces "a\\{b}")
    (* oversized range bounds must not raise Overflow on 32-bit int (MLton);
       an out-of-range bound is not a valid numeric range, so the body passes
       through literally (braces stripped) -- byte-identical across compilers *)
    val () = checkStringList "oversized range {1..99999999999}"
               (["1..99999999999"], G.expandBraces "{1..99999999999}")
    val () = checkStringList "range bound 2147483648 (2^31)"
               (["1..2147483648"], G.expandBraces "{1..2147483648}")
    val () = checkStringList "oversized low bound {99999999999..3}"
               (["99999999999..3"], G.expandBraces "{99999999999..3}")
  in Harness.run () end
end
