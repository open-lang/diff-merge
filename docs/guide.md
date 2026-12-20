# diff-merge: a guide

diff-merge compares two versions of something and merges three. It
works on three kinds of input: text by line, olang by declaration, and
olang values by key and field. Every answer is a value. Nothing is drawn,
and nothing is written to disk.

## Text

```olang
use diff_merge { diff_lines, diff_hunks, side_by_side_rows, intraline_changes, moved_blocks, mark_moves }

let d = diff_lines(old, new)                       // histogram, as Git's default
d.ops                                              // [#{ tag, a0, a1, b0, b1 }]
diff_hunks(d, 3)                                   // unified hunks with 3 lines of context
side_by_side_rows(d, 3)                            // side by side, long same runs folded
intraline_changes("let x = 1", "let y = 1")        // the words that changed: spans and parts
mark_moves(side_by_side_rows(d), moved_blocks(d))  // blocks moved, with their edits inside
```

- **Algorithms:**
  - `"histogram"` (the default) reads like Git's own output.
  - `"myers"` finds the shortest edit.
  - `"patience"` anchors on lines that occur once in each file, which suits code.
- **Options:**
  - `ignore`: `"all"`, `"change"` or `"eol"` whitespace;
  - `case`: true ignores case;
  - `crlf`: true ignores Windows line endings.
- **The time budget:** `budget_ms` (200 by default) bounds the search,
  including the linear work around it. Past the budget, what's left is
  shown as replaced whole, so the answer is still a correct edit, only a
  longer one. `d.timed_out` says when that happened.

## Patches

```olang
use diff_merge { make_patch, format_patch, parse_patch, apply_patch, invert_patch, text_similarity }

let fp = make_patch(old, new, #{ "old": "a.ol" })
let text = format_patch(fp)              // what `git apply` takes
let r = apply_patch(drifted, parse_patch(text)[0])
r.hunks                                  // each "applied", "offset", "fuzz" or "rejected"
apply_patch(new, invert_patch(fp)).text  // the old text again
```

`parse_patch` reads `git diff` output: renames, copies, modes, new and
deleted files, binary markers, quoted names and `\ No newline at end of
file`.

## olang by declaration

```olang
use diff_merge { diff_olang, merge_olang }

diff_olang(old, new).summary
// ["`fn total`: body changed (2 statements: 1 changed, 1 added)",
//  "`fn helper`: moved after `fn main`", "`fn sum2`: renamed from `sum`"]

let m = merge_olang(base, ours, theirs)
```

Changes to different declarations merge cleanly even when their lines
interleave, for example when both sides add a function at the end of a
file. A declaration both sides changed is merged as text, and a conflict
stays inside it. Where a side doesn't parse, both functions fall back to
the text diff and merge, and the answer says so (`structural: false`).

## Values

```olang
use diff_merge { diff_values, apply_values, invert_values, ops_to_json_patch, merge_values, flip_decision, compare_records_by_key }

let ops = diff_values(a, b, #{ "key": "id" })  // lists of rows matched by id
ops_to_json_patch(ops)                         // RFC 6902
let m = merge_values(base, ours, theirs, #{ "key": "id", "policy": "newer", "at": #{ "ours": t1, "theirs": t2 } })
m.decisions                                    // every decision: path, kind, from, taken, kept, why
flip_decision(m, 0)                            // a decision turned the other way
```

A change made on one side is taken. Changes made on both sides go to the
policy: `"newer"`, `"ours"`, `"theirs"`, or a function of
`#{ path, base, ours, theirs }`. Every decision is recorded, so a person
can see it and flip it.

## Three-way text

```olang
use diff_merge { merge_texts, resolve_conflicts }

let m = merge_texts(base, ours, theirs)
m.clean; m.conflicts              // [#{ base, ours, theirs, at }]
m.from                            // per line: "base", "ours", "theirs", "both", "conflict"
resolve_conflicts(m, ["theirs"])  // the conflicts settled
```

## Profiles and runs

```olang
use diff_merge { profile_diff, compare_records_by_key }

let d = profile_diff(before, after, #{ "cv_pct": bench.cv_pct })
d.regressions; d.wins; d.new_hot; d.tier_changes
compare_records_by_key(run_a.cells, run_b.cells, "name")  // [#{ key, a, b, change, ops }]
```

A profile changes by noise as well as by code. A row is a regression or
a win only when its change passes both the run-to-run noise (`cv_pct`)
and the sampling noise.

## Examples

```bash
olang examples/diff.ol OLD NEW [--olang] [--words] [--algo myers] [-U 5]
olang examples/merge.ol OURS BASE THEIRS [--olang] [--diff3] [-p]
olang examples/jsonsync.ol BASE OURS THEIRS [--key id] [--at 10 20]
```
