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

(* Expand brace expressions into all alternatives *)
ShGlob.expandBraces "file.{c,h}"          (* ["file.c", "file.h"] *)
ShGlob.expandBraces "{a,b}{1,2}"          (* ["a1", "a2", "b1", "b2"] *)
ShGlob.expandBraces "no_braces"           (* ["no_braces"] *)
```

## Supported glob syntax

| Pattern | Meaning |
|---|---|
| `*` | Match any sequence of characters (not `/`) |
| `?` | Match any single character |
| `[abc]` | Character class |
| `[a-z]` | Character range |
| `[!...]` | Negated class |
| `{a,b,c}` | Brace expansion (produces multiple strings) |

## Known limitations

- `matchGlob` does not match path separators with `*` (POSIX shell behaviour);
  use `**` patterns with a recursive directory walk in the caller.
- `**` (recursive glob) is not implemented.
- Brace expansion is non-recursive: `{a,{b,c}}` is not expanded to
  `["a", "b", "c"]` — nested braces are treated literally.
- No tilde expansion (`~user`).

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

## Project layout

```
sml.pkg
Makefile
lib/github.com/sjqtentacles/sml-shglob/
  shglob.sig     SHGLOB signature
  shglob.sml     matchGlob + expandBraces
  shglob.mlb
test/
  test.sml       pattern match and brace expansion tests
```

## License

MIT. See [LICENSE](LICENSE).
