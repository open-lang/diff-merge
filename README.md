# diff-merge

Diff and merge for [olang](https://github.com/open-lang/olang). It compares
text by line, olang code by declaration, and values by key and field. It
also makes and applies patches, and merges three ways with the conflicts
as values.

```olang
use diff_merge { make_patch, format_patch, apply_patch, merge_texts, diff_olang, diff_values }

let old = "one\ntwo\nthree\n"
let new = "one\n2\nthree\n"

let patch = make_patch(old, new, { old: "numbers.txt" })
println(format_patch(patch))                      // a unified diff that git apply takes
assert_eq(apply_patch(old, patch).text, new)

let merged = merge_texts(old, new, "one\ntwo\nthree\nfour\n")
assert_eq(merged.text, "one\n2\nthree\nfour\n")   // merged.conflicts is empty

println(diff_olang("fn f() = 1\n", "fn f() = 2\n").summary)
println(diff_values({ name: "a", size: 1 }, { name: "a", size: 2 }))
```

## Install

```bash
otc add open-lang/diff-merge
```

The package is `diff_merge`, with an underscore, and needs olang 1.2.0 or
newer.

## What it has

| module | does |
|---|---|
| `lib/text.ol` | line diffs (histogram, patience, Myers), hunks, side-by-side rows |
| `lib/intraline.ol` | the words or characters that changed within a line |
| `lib/patch.ol` | unified diffs: parse, format, apply with offset and fuzz, invert |
| `lib/merge3.ol` | three-way text merges |
| `lib/structural.ol` | olang compared and merged by declaration |
| `lib/values.ol` | value diffs, JSON Patch, and merges with decisions you can flip |
| `lib/moves.ol` | blocks that moved |
| `lib/compare.ol` | records compared by key, and two profiles compared by function |

The [guide](docs/guide.md) covers each of them. `examples/` has a `diff`
command, a merge tool and a JSON sync.

## Status

Version 0.2. The API can change before 1.0. Patches and text merges are
tested against Git's own output on real files.

## Development

```bash
olang check .
olang test tests/*_test.ol lib/*.ol
olang tools/bench.ol
```

## License

MIT. See [LICENSE](LICENSE).
