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
       through literally, braces included -- byte-identical across compilers *)
    val () = checkStringList "oversized range {1..99999999999}"
               (["{1..99999999999}"], G.expandBraces "{1..99999999999}")
    val () = checkStringList "range bound 2147483648 (2^31)"
               (["{1..2147483648}"], G.expandBraces "{1..2147483648}")
    val () = checkStringList "oversized low bound {99999999999..3}"
               (["{99999999999..3}"], G.expandBraces "{99999999999..3}")

    (* Report an unexpected exception as a failed check, not an aborted run. *)
    fun expand s = G.expandBraces s handle e => ["raised " ^ exnName e]

    val () = section "brace range signs and bounds"
    val () = checkStringList "negative {-2..2}" (["-2","-1","0","1","2"], expand "{-2..2}")
    val () = checkStringList "descending {1..-1}" (["1","0","-1"], expand "{1..-1}")
    val () = checkStringList "padded negative {-1..01}" (["-1","00","01"], expand "{-1..01}")
    val () = checkStringList "plus sign {+1..3}" (["1","2","3"], expand "{+1..3}")
    val () = checkStringList "single {5..5}" (["5"], expand "{5..5}")
    val () = checkStringList "up to 2^31-1"
               (["2147483646","2147483647"], expand "{2147483646..2147483647}")
    val () = checkStringList "down to -2^31"
               (["-2147483647","-2147483648"], expand "{-2147483647..-2147483648}")
    val () = checkStringList "up from -2^31"
               (["-2147483648","-2147483647"], expand "{-2147483648..-2147483647}")
    val () = checkStringList "comma after range" (["1..3","5"], expand "{1..3,5}")
    val () = checkStringList "comma before range" (["5","1..3"], expand "{5,1..3}")
    (* not ranges, so no numerals are generated and the braces stay *)
    fun notRange body =
      check ("not a range {" ^ body ^ "}") (expand ("{" ^ body ^ "}") = ["{" ^ body ^ "}"])
    val () = List.app notRange ["1..3x", "0x10..2", " 1..3", "1..3 ", "~1..2", "-..2", "+-1..2", "..2"]

    val () = section "braces that are neither a list nor a range stay"
    val () = checkStringList "{}" (["{}"], expand "{}")
    val () = checkStringList "{a}" (["{a}"], expand "{a}")
    val () = checkStringList "x{}y{a}z" (["x{}y{a}z"], expand "x{}y{a}z")
    val () = checkStringList "after a list" (["a{c}","b{c}"], expand "{a,b}{c}")
    val () = checkStringList "before a list" (["{c}a","{c}b"], expand "{c}{a,b}")
    val () = checkStringList "around a list" (["{a}","{b}"], expand "{{a,b}}")
    val () = checkStringList "around a range" (["{x1}","{x2}"], expand "{x{1..2}}")
    val () = checkStringList "inside a list" (["{a}","b"], expand "{{a},b}")
    val () = checkStringList "doubled" (["{{a}}"], expand "{{a}}")
    val () = checkStringList "escaped comma only" (["{a,b}"], expand "{a\\,b}")
    val () = checkStringList "find -exec style" (["rm {} a","rm {} b"], expand "rm {} {a,b}")

    val () = section "a brace without a partner is an ordinary character"
    val () = checkStringList "open before a list" (["{xa","{xb"], expand "{x{a,b}")
    val () = checkStringList "open directly before a list" (["{a","{b"], expand "{{a,b}")
    val () = checkStringList "open with a comma" (["{a,b","{a,c"], expand "{a,{b,c}")
    val () = checkStringList "two opens" (["{{a,c","{{b,c"], expand "{{{a,b},c")
    val () = checkStringList "two lists after it"
               (["{x1yc","{x1yd","{x2yc","{x2yd"], expand "{x{1..2}y{c,d}")
    val () = checkStringList "nested list after it" (["{ac","{bc","{d"], expand "{{{a,b}c,d}")
    val () = checkStringList "open after a list" (["a{x","b{x"], expand "{a,b}{x")
    val () = checkStringList "open between lists" (["a{c","a{d","b{c","b{d"], expand "{a,b}{{c,d}")
    val () = checkStringList "close before a list" (["}a","}b"], expand "}{a,b}")
    val () = checkStringList "escaped close does not match" (["{a}b","{a}c"], expand "{a\\}{b,c}")
    val () = checkStringList "only opens" (["{{{"], expand "{{{")

    val () = section "escapes kept for the matcher"
    val () = checkStringList "star escape kept" (["\\*.c","\\*.h"], expand "\\*.{c,h}")
    val () = check "expanded escape matches only the literal"
               (List.map (fn p => (G.matchGlob p "*.c", G.matchGlob p "x.c")) (expand "\\*.{c,h}")
                = [(true, false), (false, false)])
    val () = checkStringList "escaped backslash kept" (["\\\\a","\\\\b"], expand "\\\\{a,b}")
    val () = checkStringList "escaped comma" (["a,b","c"], expand "{a\\,b,c}")
    val () = checkStringList "escaped close brace" (["a}","b"], expand "{a\\},b}")
    val () = checkStringList "no braces, escape kept" (["a\\?b"], expand "a\\?b")
    val () = checkStringList "trailing backslash kept" (["a\\"], expand "a\\")

    val () = section "escapes in character classes"
    val () = check "escaped ] matches ]" (G.matchGlob "[\\]]" "]")
    val () = check "escaped ] does not close the class" (not (G.matchGlob "[\\]]" "\\]"))
    val () = check "escaped ] after another item" (G.matchGlob "[a\\]b]c" "]c")
    val () = check "escaped - is not a range" (not (G.matchGlob "[a\\-z]" "m"))
    val () = check "escaped - matches -" (G.matchGlob "[a\\-z]" "-")
    val () = check "escaped range endpoint" (G.matchGlob "[\\a-\\c]" "b")
    val () = check "escaped ! does not negate" (G.matchGlob "[\\!a]" "!")
    val () = check "escaped backslash" (G.matchGlob "[\\\\]" "\\")
    val () = check "negated class with escaped ]" (not (G.matchGlob "[!\\]]" "]"))
    val () = check "CI class with escape" (G.matchGlobCI "[\\A]" "a")

    val () = section "bounded expansion"
    fun checkCount s =
      check ("countBraces " ^ s)
        (G.countBraces s = IntInf.fromInt (List.length (G.expandBraces s)))
    val () = List.app checkCount
               ["", "plain", "a{b,c}d", "x{1,2}y{3,4}", "{a,{b,c}}", "{3..1}{x,y}",
                "{}", "{a}", "{,}", "{{a,b}}", "{x{1..3}}{c}", "{{a},b}{}", "{a,{1..3}{p,q}}z{-1..1}", "{x{a,b}", "a\\{b,c}", "{a,b}}",
                "{{{a,b}c,d}", "{{{", "{a,b}{x{1..3}", "}{a,b}"]
    val () = checkString "count without expanding"
               ("8000000000000000000000000000",
                IntInf.toString (G.countBraces "{1..2000000000}{1..2000000000}{1..2000000000}"))
    val () = checkString "full 32-bit range"
               ("4294967296", IntInf.toString (G.countBraces "{-2147483648..2147483647}"))
    val () = check "over the limit" (G.expandBracesBounded 5 "{1..2}{a,b,c}" = NONE)
    val () = check "at the limit"
               (G.expandBracesBounded 6 "{1..2}{a,b,c}" = SOME ["1a","1b","1c","2a","2b","2c"])
    val () = check "huge range refused" (G.expandBracesBounded 1000 "{1..2000000000}" = NONE)
  in Harness.run () end
end
