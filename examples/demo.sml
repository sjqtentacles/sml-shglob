(* demo.sml - shell-glob matching, case-insensitive matching, path-aware
   matching, and brace expansion with ShGlob. Deterministic: fixed sample
   strings only, no filesystem access. *)

structure G = ShGlob

fun showMatch f (pat, cand) =
  print ("  matchGlob \"" ^ pat ^ "\" \"" ^ cand ^ "\" = "
         ^ Bool.toString (f pat cand) ^ "\n")

val () = print "matchGlob:\n"
val () = app (showMatch G.matchGlob)
  [ ("*.txt", "notes.txt")
  , ("*.txt", "notes.md")
  , ("data[0-9].csv", "data5.csv")
  , ("data[!0-9].csv", "dataX.csv")
  ]

val () = print "\nmatchGlobCI (case-insensitive):\n"
val () = print ("  matchGlob   \"*.TXT\" \"notes.txt\" = "
                ^ Bool.toString (G.matchGlob "*.TXT" "notes.txt") ^ "\n")
val () = print ("  matchGlobCI \"*.TXT\" \"notes.txt\" = "
                ^ Bool.toString (G.matchGlobCI "*.TXT" "notes.txt") ^ "\n")

val () = print "\nmatchPath ('*' stays in a segment, '**' crosses '/'):\n"
val () = print ("  matchPath \"src/**/*.sml\" \"src/lib/util/glob.sml\" = "
                ^ Bool.toString (G.matchPath "src/**/*.sml" "src/lib/util/glob.sml") ^ "\n")
val () = print ("  matchPath \"src/*/*.sml\"  \"src/lib/util/glob.sml\" = "
                ^ Bool.toString (G.matchPath "src/*/*.sml" "src/lib/util/glob.sml") ^ "\n")

fun showBraces s =
  print ("  expandBraces \"" ^ s ^ "\" = ["
         ^ String.concatWith ", " (G.expandBraces s) ^ "]\n")

val () = print "\nexpandBraces:\n"
val () = app showBraces
  [ "file{1..3}.txt"
  , "app.{js,ts,css}"
  , "img{01..03}.png"
  ]
