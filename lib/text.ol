//! text: two texts compared line by line: the diff as opcodes, its edit
//! line by line, hunks with context, and the rows of a side-by-side view.
//!
//!     let d = diff_lines(old, new, #{ "algo": "histogram", "ignore": "change" })
//!     diff_hunks(d, 3)        // [#{ a0, a1, b0, b1, os, oc, ns, nc, lines }]
//!     side_by_side_rows(d)    // [#{ kind, a, b }]
//!
//! Options: `algo` (`"histogram"`, `"myers"`, `"patience"`),
//! `budget_ms` (200; ≤ 0 none), `ignore` whitespace (`"none"`, `"all"`,
//! `"change"` in amount, `"eol"` at the end), `case` (true ignores case),
//! `crlf` (true: a line's closing `\r` is not compared).

use lib.seq { diff_interned_sequences, change_marks_to_opcodes, intern_sequences, DEFAULT_ALGORITHM, DEFAULT_BUDGET_MS, OPCODE_EQUAL }

/// The kinds of a line edit and of a side-by-side row.
share let KIND_SAME = "same"
share let KIND_REMOVED = "del"
share let KIND_ADDED = "add"
share let KIND_CHANGED = "change"
share let KIND_FOLDED = "fold"

/// What a hunk's line starts with: kept on both sides, removed, added.
share let LINE_CONTEXT = " "
share let LINE_REMOVED = "-"
share let LINE_ADDED = "+"

/// The lines of context around a change when none is asked for.
share let DEFAULT_CONTEXT_LINES = 3

// The values of the `ignore` option.
let IGNORE_NONE = "none"
let IGNORE_ALL = "all"
let IGNORE_CHANGE = "change"
let IGNORE_EOL = "eol"

// The characters `ignore: "change"` counts as whitespace.
let WHITESPACE_CHARACTERS = [" ", "\t", "\r", "\u{b}", "\u{c}"]

// Added to the key of a last line that has no line end, so it differs
// from the same line with one.
let NO_LINE_END_MARK = "\u{0}noeol"

// The linear work after the search (marks, opcodes) takes about 3 ms per
// 20,000 lines; it is kept out of the search's share of the budget, up
// to a quarter of the budget.
let AFTER_SEARCH_MS = 3
let AFTER_SEARCH_LINES = 20000
let AFTER_SEARCH_BUDGET_DIVISOR = 4

/// A text as lines without their ends, and whether it ends with a line
/// end: `(lines, ends_with_line_end)`. `""` is no lines.
share fn split_lines(text: String) -> ([String], Bool) = {
    if text == "" => return ([], true)
    let parts = str.split(text, "\n")
    if last(parts) == "" => (take(parts, len(parts) - 1), true) else => (parts, false)
}

/// Lines put back together: `split_lines`' inverse.
share fn join_lines(lines, ends_with_line_end = true) = if len(lines) == 0 => "" else => join(lines, "\n") + (if ends_with_line_end => "\n" else => "")

// Whitespace collapsed to one space, none at the end.
fn collapse_whitespace(line: String) -> String = {
    let mut collapsed = ""
    let mut in_gap = false
    for character in str.chars(line) {
        if contains(WHITESPACE_CHARACTERS, character) => { in_gap = true }
        else => {
            if in_gap => { collapsed = collapsed + " " }
            in_gap = false
            collapsed = collapsed + character
        }
    }
    collapsed
}

/// The comparison key of a line under `options` (see the module's options).
share fn line_key(line: String, options = #{}) -> String = {
    let mut key = line
    if options.crlf ?? false => { if str.ends_with(key, "\r") => { key = str.substring(key, 0, str.length(key) - 1) } }
    let ignore = options.ignore ?? IGNORE_NONE
    if ignore == IGNORE_ALL => { key = join(str.words(key), "") }
    else if ignore == IGNORE_CHANGE => { key = collapse_whitespace(key) }
    else if ignore == IGNORE_EOL => { key = str.trim_end(key) }
    if options.case ?? false => { key = str.to_lower(key) }
    key
}

// Whether the options leave every key as its line is written (lines then
// compare as they are).
fn is_plain_comparison(options) = !(options.crlf ?? false) && (options.ignore ?? IGNORE_NONE) == IGNORE_NONE && !(options.case ?? false)

// The keys with the last one marked when its text has no line end: a
// last line without its end is another line (two such are alike).
fn keys_with_missing_line_end_marked(keys, ends_with_line_end) =
    if !ends_with_line_end && len(keys) > 0 => col.set(keys, len(keys) - 1, last(keys) + NO_LINE_END_MARK) else => keys

/// Two texts (or two lists of lines) compared: `#{ a, b, a_eol, b_eol,
/// ops, algo, timed_out }`; `a`, `b` the lines, `ops` opcodes
/// `#{ tag, a0, a1, b0, b1 }` (`equal`, `delete`, `insert`, `replace`).
/// A last line without a line end differs from the same line with one,
/// as Git compares them.
share fn diff_lines(old, new, options = #{}) = {
    // the budget counts from here: splitting and interning are in it
    let budget_ms = options.budget_ms ?? DEFAULT_BUDGET_MS
    let started_at = time.monotonic_ms()
    let (old_lines, old_ends_with_line_end) = if typeof(old) == "List" => (old, true) else => split_lines(old)
    let (new_lines, new_ends_with_line_end) = if typeof(new) == "List" => (new, true) else => split_lines(new)
    let plain = is_plain_comparison(options)
    let old_keys = if plain => old_lines else => map(old_lines, (line) => line_key(line, options))
    let new_keys = if plain => new_lines else => map(new_lines, (line) => line_key(line, options))
    let algorithm = options.algo ?? DEFAULT_ALGORITHM
    let (old_ids, new_ids, _distinct) = intern_sequences(
        keys_with_missing_line_end_marked(old_keys, old_ends_with_line_end),
        keys_with_missing_line_end_marked(new_keys, new_ends_with_line_end))
    let after_search_ms = min(budget_ms / AFTER_SEARCH_BUDGET_DIVISOR, (len(old_lines) + len(new_lines)) * AFTER_SEARCH_MS / AFTER_SEARCH_LINES)
    let deadline = if budget_ms > 0 => started_at + budget_ms - after_search_ms else => 0
    let marks = diff_interned_sequences(old_ids, new_ids, algorithm, budget_ms, deadline)
    { a: old_lines, b: new_lines, a_eol: old_ends_with_line_end, b_eol: new_ends_with_line_end,
       ops: change_marks_to_opcodes(marks.ca, marks.cb), algo: algorithm, timed_out: marks.timed_out }
}

/// Two lists of any values compared (each by `key`, or as `show` writes
/// it): `#{ a, b, ops, timed_out }`, as `diff_lines`.
share fn diff_sequences(old_values, new_values, options = #{}) = {
    let key_of = options.key ?? ((value) => if typeof(value) == "String" => value else => show(value))
    let (old_ids, new_ids, _distinct) = intern_sequences(old_values, new_values, key_of)
    let algorithm = options.algo ?? DEFAULT_ALGORITHM
    let marks = diff_interned_sequences(old_ids, new_ids, algorithm, options.budget_ms ?? DEFAULT_BUDGET_MS)
    { a: old_values, b: new_values, a_eol: true, b_eol: true, ops: change_marks_to_opcodes(marks.ca, marks.cb), algo: algorithm, timed_out: marks.timed_out }
}

/// Whether the diff found no change.
share fn has_no_changes(diff) = all(diff.ops, (opcode) => opcode.tag == OPCODE_EQUAL)

/// Lines added and removed: `(added, removed)`.
share fn count_added_and_removed_lines(diff) = fold(diff.ops, (0, 0), (counts, opcode) =>
    if opcode.tag == OPCODE_EQUAL => counts
    else => (counts[0] + opcode.b1 - opcode.b0, counts[1] + opcode.a1 - opcode.a0))

/// The diff line by line: `[#{ kind, text, a, b }]`, `kind` `"same"`,
/// `"del"` (`a` its place in the old) or `"add"` (`b` its place in the
/// new), 0-based; `()` where a line has no place. A replaced run is its
/// removals, then its additions.
share fn line_edits(diff) = {
    let mut edits = []
    for opcode in diff.ops {
        if opcode.tag == OPCODE_EQUAL => {
            for offset in 0..(opcode.a1 - opcode.a0) {
                edits = edits + [{ kind: KIND_SAME, text: diff.b[opcode.b0 + offset], a: opcode.a0 + offset, b: opcode.b0 + offset }]
            }
        } else => {
            for i in opcode.a0..opcode.a1 { edits = edits + [{ kind: KIND_REMOVED, text: diff.a[i], a: i, b: () }] }
            for j in opcode.b0..opcode.b1 { edits = edits + [{ kind: KIND_ADDED, text: diff.b[j], a: (), b: j }] }
        }
    }
    edits
}

/// The changes grouped with `context` lines around them (difflib's and
/// Git's grouping: changes closer than twice the context share a hunk):
/// `[#{ a0, a1, b0, b1, os, oc, ns, nc, lines }]`; 0-based half-open
/// ranges, the unified header's 1-based numbers, and the lines
/// `#{ k, text, a, b }` (`k` `" "`, `"-"` or `"+"`); `a_noeol`/`b_noeol`
/// when the hunk holds a side's last line and that side has no end.
share fn diff_hunks(diff, context = DEFAULT_CONTEXT_LINES) = {
    let opcodes = diff.ops
    let kept = max(context, 0)
    let mut groups = []
    let mut group = []
    for (index, opcode) in enumerate(opcodes) {
        if opcode.tag == OPCODE_EQUAL => {
            let size = opcode.a1 - opcode.a0
            let is_first = index == 0
            let is_last = index == len(opcodes) - 1
            if is_first && is_last => ()
            else if is_first => { group = [#{ ...opcode, "a0": max(opcode.a0, opcode.a1 - kept), "b0": max(opcode.b0, opcode.b1 - kept) }] }
            else if is_last => {
                if len(group) > 0 => { group = group + [#{ ...opcode, "a1": min(opcode.a1, opcode.a0 + kept), "b1": min(opcode.b1, opcode.b0 + kept) }] }
            } else if size > 2 * kept => {
                if len(group) > 0 => { groups = groups + [group + [#{ ...opcode, "a1": opcode.a0 + kept, "b1": opcode.b0 + kept }]] }
                group = [#{ ...opcode, "a0": opcode.a1 - kept, "b0": opcode.b1 - kept }]
            } else => { group = group + [opcode] }
        } else => { group = group + [opcode] }
    }
    if any(group, (opcode) => opcode.tag != OPCODE_EQUAL) => { groups = groups + [group] }
    map(groups, (opcode_group) => hunk_from_opcodes(diff, opcode_group))
}

fn hunk_from_opcodes(diff, opcode_group) = {
    let opcodes = filter(opcode_group, (opcode) => opcode.a1 > opcode.a0 || opcode.b1 > opcode.b0)
    let old_start = first(opcodes).a0
    let new_start = first(opcodes).b0
    let old_end = last(opcodes).a1
    let new_end = last(opcodes).b1
    let mut lines = []
    for opcode in opcodes {
        if opcode.tag == OPCODE_EQUAL => {
            for offset in 0..(opcode.a1 - opcode.a0) {
                lines = lines + [{ k: LINE_CONTEXT, text: diff.a[opcode.a0 + offset], a: opcode.a0 + offset, b: opcode.b0 + offset }]
            }
        } else => {
            for i in opcode.a0..opcode.a1 { lines = lines + [{ k: LINE_REMOVED, text: diff.a[i], a: i, b: () }] }
            for j in opcode.b0..opcode.b1 { lines = lines + [{ k: LINE_ADDED, text: diff.b[j], a: (), b: j }] }
        }
    }
    let old_count = old_end - old_start
    let new_count = new_end - new_start
    { a0: old_start, a1: old_end, b0: new_start, b1: new_end,
       os: if old_count == 0 => old_start else => old_start + 1, oc: old_count,
       ns: if new_count == 0 => new_start else => new_start + 1, nc: new_count,
       lines: lines,
       a_noeol: !diff.a_eol && old_end == len(diff.a) && old_count > 0, b_noeol: !diff.b_eol && new_end == len(diff.b) && new_count > 0 }
}

/// Side-by-side rows: `[#{ kind, a, b }]`; `kind` `"same"`, `"change"`
/// (a replaced line beside its replacement), `"del"` (`b` `()`), `"add"`
/// (`a` `()`), or with `context` ≥ 0 `"fold"` for a run of same lines
/// left out (`#{ kind, a0, a1, b0, b1 }`); `a`, `b` 0-based lines.
share fn side_by_side_rows(diff, context = -1) = {
    let mut rows = []
    for (index, opcode) in enumerate(diff.ops) {
        if opcode.tag == OPCODE_EQUAL => {
            let size = opcode.a1 - opcode.a0
            let kept_at_head = if index == 0 => 0 else => context
            let kept_at_tail = if index == len(diff.ops) - 1 => 0 else => context
            if context >= 0 && size > kept_at_head + kept_at_tail + 1 => {
                for offset in 0..kept_at_head { rows = rows + [{ kind: KIND_SAME, a: opcode.a0 + offset, b: opcode.b0 + offset }] }
                rows = rows + [{ kind: KIND_FOLDED, a0: opcode.a0 + kept_at_head, a1: opcode.a1 - kept_at_tail, b0: opcode.b0 + kept_at_head, b1: opcode.b1 - kept_at_tail }]
                for offset in (size - kept_at_tail)..size { rows = rows + [{ kind: KIND_SAME, a: opcode.a0 + offset, b: opcode.b0 + offset }] }
            } else => {
                for offset in 0..size { rows = rows + [{ kind: KIND_SAME, a: opcode.a0 + offset, b: opcode.b0 + offset }] }
            }
        } else => {
            let old_count = opcode.a1 - opcode.a0
            let new_count = opcode.b1 - opcode.b0
            for offset in 0..max(old_count, new_count) {
                let old_line = if offset < old_count => opcode.a0 + offset else => ()
                let new_line = if offset < new_count => opcode.b0 + offset else => ()
                let kind = if old_line != () && new_line != () => KIND_CHANGED else if old_line != () => KIND_REMOVED else => KIND_ADDED
                rows = rows + [{ kind: kind, a: old_line, b: new_line }]
            }
        }
    }
    rows
}

test "lines split and joined back" {
    assert_eq(split_lines(""), ([], true))
    assert_eq(split_lines("a\nb\n"), (["a", "b"], true))
    assert_eq(split_lines("a\nb"), (["a", "b"], false))
    assert_eq(split_lines("\n"), ([""], true))
    for t in ["", "a", "a\n", "\n\n", "a\nb"] {
        let (ls, e) = split_lines(t)
        assert_eq(join_lines(ls, e), t)
    }
}

test "keys under the options" {
    assert_eq(line_key("  a \t b  ", { ignore: "change" }), " a b")
    assert_eq(line_key(" a b ", { ignore: "all" }), "ab")
    assert_eq(line_key("A b \r", { ignore: "eol", case: true }), "a b")
    assert_eq(line_key("x\r", { crlf: true }), "x")
    let d = diff_lines("a\nb  c\n", "a\nb c\n", { ignore: "change" })
    assert(has_no_changes(d))
    assert(!has_no_changes(diff_lines("a\nb  c\n", "a\nb c\n")))
}

test "a diff's edits, stats and side-by-side rows" {
    let d = diff_lines("a\nb\nc\nd\n", "a\nB\nc\nd\ne\n", { algo: "myers" })
    assert_eq(map(d.ops, (o) => o.tag), ["equal", "replace", "equal", "insert"])
    assert_eq(count_added_and_removed_lines(d), (2, 1))
    assert_eq(map(line_edits(d), (e) => e.kind), ["same", "del", "add", "same", "same", "add"])
    assert_eq(map(side_by_side_rows(d), (r) => r.kind), ["same", "change", "same", "same", "add"])
    assert_eq(map(side_by_side_rows(d, 0), (r) => r.kind), ["same", "change", "fold", "add"])
}

test "hunks with context, merged when close, split when far" {
    let old = join_lines(map(range(0, 20), (i) => "l" + show(i)))
    let near = str.replace(str.replace(old, "l3\n", "X\n"), "l7\n", "Y\n")
    let hs = diff_hunks(diff_lines(old, near), 3)
    assert_eq(len(hs), 1)
    assert_eq((hs[0].os, hs[0].oc, hs[0].ns, hs[0].nc), (1, 11, 1, 11))
    let far = str.replace(str.replace(old, "l2\n", "X\n"), "l15\n", "Y\n")
    let hs2 = diff_hunks(diff_lines(old, far), 3)
    assert_eq(map(hs2, (h) => (h.os, h.oc)), [(1, 6), (13, 7)])
    assert_eq(diff_hunks(diff_lines(old, old)), [])
}

test "a missing line end is a change of the last line" {
    let d = diff_lines("a\nb", "a\nb\n")
    let hs = diff_hunks(d)
    assert_eq(map(hs[0].lines, (l) => l.k), [" ", "-", "+"])
    assert(hs[0].a_noeol && !hs[0].b_noeol)
}
