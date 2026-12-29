# sml-shglob

[![CI](https://github.com/sjqtentacles/sml-shglob/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-shglob/actions/workflows/ci.yml)

Shell glob matching and brace expansion for Standard ML. Useful for
implementing CLIs, build tools, and file-selection dialogs without depending
on the OS shell.

## API sketch

```sml
(* Test whether a filename matches a shell glob pattern *)
ShGlob.matchGlob "*.sml"    "foo.sml"    (* true  *)
ShGlob.matchGlob "*.sml"    "foo.mlb"    (* false *)
ShGlob.matchGlob "test_*"   "test_foo"   (* true  *)
ShGlob.matchGlob "?"        "a"          (* true  — single char wildcard *)
ShGlob.matchGlob "[a-z]*"   "hello"      (* true  *)
ShGlob.matchGlob "[!0-9]*"  "abc"        (* true  — negated class *)
ShGlob.matchGlob "a\\*b"    "a*b"        (* true  — escaped metachar *)

(* Case-insensitive matching *)
ShGlob.matchGlobCI "*.SML"  "foo.sml"    (* true *)

(* Path-aware matching: '*' stops at '/', '**' crosses it *)
ShGlob.matchPath "*.sml"     "a/b.sml"   (* false *)
ShGlob.matchPath "**/*.sml"  "a/b/c.sml" (* true  *)

(* Expand brace expressions into all alternatives (recursive + ranges) *)
ShGlob.expandBraces "file.{c,h}"          (* ["file.c", "file.h"] *)
ShGlob.expandBraces "{a,b}{1,2}"          (* ["a1", "a2", "b1", "b2"] *)
ShGlob.expandBraces "{a,{b,c}}"           (* ["a", "b", "c"] — nested *)
ShGlob.expandBraces "{1..3}"              (* ["1", "2", "3"] — numeric range *)
ShGlob.expandBraces "{01..10}"            (* zero-padded range *)
ShGlob.expandBraces "no_braces"           (* ["no_braces"] *)
ShGlob.expandBraces "\\*.{c,h}"           (* ["\\*.c", "\\*.h"] — glob escapes kept *)

(* Bound the output size for untrusted input *)
ShGlob.countBraces "{1..1000}{1..1000}"          (* 1000000, without building them *)
ShGlob.expandBracesBounded 100 "{1..1000}"       (* NONE *)
```

## Supported glob syntax

| Pattern | Meaning |
|---|---|
| `*` | Match any sequence of characters (not `/`) |
| `?` | Match any single character |
| `[abc]` | Character class |
| `[a-z]` | Character range |
| `[!...]` / `[^...]` | Negated class |
| `\x` | Escape — match metacharacter `x` literally (also inside `[...]`) |
| `**` | (in `matchPath`) match across path separators |
| `{a,b,c}` | Brace expansion (produces multiple strings) |
| `{a,{b,c}}` | Nested brace expansion |
| `{m..n}` | Numeric range (ascending/descending, zero-padding) |

## Known limitations

- Braces follow bash except in a few odd forms: `{a..c}` and `{1..9..2}` are not
  expanded; a list inside a range, as in `{1..{2,3}}`, keeps the outer braces;
  `{a},b}` keeps its text; and an unclosed `{` makes the rest literal, even with
  a list inside.

- `matchGlob`/`matchGlobCI` operate on a single path component; use `matchPath`
  (with `**`) for multi-segment matching, or drive a directory walk in the caller.
- No tilde expansion (`~user`).
- Matching is on byte strings, not Unicode codepoints.
- `expandBraces` removes the backslash only from `\{`, `\}` and `\,`; other
  escapes stay in the result for `matchGlob`.
- Numeric range bounds (`{m..n}`) are decimal integers with an optional `+` or
  `-` sign, accepted only within the signed 32-bit
  range (`-2147483648` .. `2147483647`); an out-of-range bound is not treated
  as a range and the text passes through unchanged, braces included, as do `{}`
  and `{a}`. This keeps output
  identical whether the ML implementation's default `int` is 32-bit (MLton) or
  63-bit (Poly/ML) — both use fixed-width `int`, so parsing an oversized bound
  would otherwise raise `Overflow` on MLton while succeeding on Poly/ML.

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-shglob
smlpkg sync
```

Reference from your `.mlb`:

```
lib/github.com/sjqtentacles/sml-shglob/shglob.mlb
```

## Building and testing

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make clean
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
exercises `matchGlob`, `matchGlobCI`, `matchPath`, and `expandBraces` on a
handful of sample patterns (output is byte-identical under MLton and Poly/ML):

```
matchGlob:
  matchGlob "*.txt" "notes.txt" = true
  matchGlob "*.txt" "notes.md" = false
  matchGlob "data[0-9].csv" "data5.csv" = true
  matchGlob "data[!0-9].csv" "dataX.csv" = true

matchGlobCI (case-insensitive):
  matchGlob   "*.TXT" "notes.txt" = false
  matchGlobCI "*.TXT" "notes.txt" = true

matchPath ('*' stays in a segment, '**' crosses '/'):
  matchPath "src/**/*.sml" "src/lib/util/glob.sml" = true
  matchPath "src/*/*.sml"  "src/lib/util/glob.sml" = false

expandBraces:
  expandBraces "file{1..3}.txt" = [file1.txt, file2.txt, file3.txt]
  expandBraces "app.{js,ts,css}" = [app.js, app.ts, app.css]
  expandBraces "img{01..03}.png" = [img01.png, img02.png, img03.png]
```

## Project layout

```
sml.pkg
Makefile
lib/github.com/sjqtentacles/sml-shglob/
  shglob.sig     SHGLOB signature
  shglob.sml     matchGlob/matchGlobCI/matchPath + expandBraces
  shglob.mlb
test/
  test.sml       pattern match and brace expansion tests
```

## License

MIT. See [LICENSE](LICENSE).
