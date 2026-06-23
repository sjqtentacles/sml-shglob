structure Tests =
struct
  open Harness
  structure G = ShGlob
  fun run () =
  let
    val () = section "glob match"
    val () = check "star matches all" (G.matchGlob "*" "anything.txt")
    val () = check "literal" (G.matchGlob "foo" "foo")
    val () = check "question mark" (G.matchGlob "f?o" "fao")
    val () = check "no match" (not (G.matchGlob "foo" "bar"))
    val () = section "brace expansion"
    val () = checkStringList "a{b,c}d" (["abd","acd"], G.expandBraces "a{b,c}d")
    val () = checkStringList "no braces" (["plain"], G.expandBraces "plain")
    val () = checkStringList "x{1,2}y{3,4}" (["x1y3","x1y4","x2y3","x2y4"], G.expandBraces "x{1,2}y{3,4}")
  in Harness.run () end
end
