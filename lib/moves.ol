//! moves: a block removed in one place and added in another, said as
//! moved (with what was edited inside it) and not as unrelated lines
//! gone and come.
//!
//!     let d = diff_lines(old, new)
//!     let mv = moved_blocks(d)             // [#{ a0, a1, b0, b1, sim, inner }]
//!     mark_moves(side_by_side_rows(d), mv) // the rows of a moved block say `moved`

use lib.seq { OPCODE_DELETE, OPCODE_INSERT, OPCODE_REPLACE }
use lib.text { diff_lines, count_added_and_removed_lines, KIND_REMOVED, KIND_ADDED, KIND_CHANGED }

// How alike a removed run and an added run must be to be a move, 0 to 1.
let DEFAULT_MOVE_SIMILARITY = 0.6

// The fewest non-blank lines a moved block has.
let DEFAULT_MIN_MOVED_LINES = 3

// The whitespace option the diff inside a moved block is made with: a
// change of indentation alone is no edit.
let INNER_DIFF_IGNORE = "change"

// The non-blank lines of a run, trimmed: what a move is recognised by
// (its indentation may change with it).
fn trimmed_nonblank_lines(lines, start, end) = filter(map(col.slice(lines, start, end), (line) => str.trim(line)), (line) => line != "")

// How alike two lists of lines are, 0 to 1 (Dice over the multisets);
// two empty lists are not alike.
fn line_similarity(old_lines, new_lines) = {
    if len(old_lines) + len(new_lines) == 0 => return 0.0
    let mut unmatched_counts = #{}
    for line in old_lines { unmatched_counts = map_set(unmatched_counts, line, (map_get(unmatched_counts, line) ?? 0) + 1) }
    let mut common = 0
    for line in new_lines {
        let unmatched = map_get(unmatched_counts, line) ?? 0
        if unmatched > 0 => {
            unmatched_counts = map_set(unmatched_counts, line, unmatched - 1)
            common = common + 1
        }
    }
    2.0 * to_float(common) / to_float(len(old_lines) + len(new_lines))
}

// A run without the blank lines at its ends: what moved is the code.
fn range_without_blank_ends(lines, start, end) = {
    let mut trimmed_start = start
    let mut trimmed_end = end
    while trimmed_start < trimmed_end && str.trim(lines[trimmed_start]) == "" { trimmed_start = trimmed_start + 1 }
    while trimmed_end > trimmed_start && str.trim(lines[trimmed_end - 1]) == "" { trimmed_end = trimmed_end - 1 }
    (trimmed_start, trimmed_end)
}

/// The moved blocks of a diff (`diff_lines`'): a run removed and a run
/// added elsewhere, alike enough (`options.sim`, 0.6, over their
/// non-blank lines, indentation aside) and at least `options.min_lines`
/// (3) non-blank lines long; best pairs first, each run in one move at
/// most. `[#{ a0, a1, b0, b1, sim, inner }]`, `inner` the diff from the
/// old block to the new (`diff_lines`'), its edits inside the move.
share fn moved_blocks(diff, options = #{}) = {
    let needed_similarity = options.sim ?? DEFAULT_MOVE_SIMILARITY
    let min_lines = options.min_lines ?? DEFAULT_MIN_MOVED_LINES
    let indexed_opcodes = map(enumerate(diff.ops), (index_and_opcode) => (index_and_opcode[0], index_and_opcode[1]))
    let removals = filter(indexed_opcodes, (index_and_opcode) => index_and_opcode[1].tag == OPCODE_DELETE || index_and_opcode[1].tag == OPCODE_REPLACE)
    let additions = filter(indexed_opcodes, (index_and_opcode) => index_and_opcode[1].tag == OPCODE_INSERT || index_and_opcode[1].tag == OPCODE_REPLACE)
    // (the similarity negated, so a sort puts the best first; the removal's opcode; the addition's)
    let mut candidates = []
    for (removal_index, removal) in removals {
        let removed_lines = trimmed_nonblank_lines(diff.a, removal.a0, removal.a1)
        if len(removed_lines) >= min_lines => {
            for (addition_index, addition) in additions {
                if removal_index != addition_index => {
                    let added_lines = trimmed_nonblank_lines(diff.b, addition.b0, addition.b1)
                    if len(added_lines) >= min_lines => {
                        let similarity = line_similarity(removed_lines, added_lines)
                        if similarity >= needed_similarity => { candidates = candidates + [(0.0 - similarity, removal_index, addition_index)] }
                    }
                }
            }
        }
    }
    let mut used_removals = #{}
    let mut used_additions = #{}
    let mut moves = []
    for (negated_similarity, removal_index, addition_index) in sort(candidates) {
        if map_get(used_removals, removal_index) == () && map_get(used_additions, addition_index) == () => {
            used_removals = map_set(used_removals, removal_index, true)
            used_additions = map_set(used_additions, addition_index, true)
            let (old_start, old_end) = range_without_blank_ends(diff.a, diff.ops[removal_index].a0, diff.ops[removal_index].a1)
            let (new_start, new_end) = range_without_blank_ends(diff.b, diff.ops[addition_index].b0, diff.ops[addition_index].b1)
            let inner = diff_lines(col.slice(diff.a, old_start, old_end), col.slice(diff.b, new_start, new_end), { ignore: INNER_DIFF_IGNORE })
            moves = moves + [{ a0: old_start, a1: old_end, b0: new_start, b1: new_end, sim: 0.0 - negated_similarity, inner: inner }]
        }
    }
    col.sort_by(moves, (move) => move.b0)
}

/// Side-by-side rows (`side_by_side_rows`') with each row of a moved
/// block marked: `moved` the move's index in `moves`, on a `del` (moved
/// away) or an `add` (moved here); a `change` row whose either side
/// moved is split into its `del` and `add`.
share fn mark_moves(rows, moves) = {
    let move_from = (old_line) => find(range(0, len(moves)), (k) => old_line != () && old_line >= moves[k].a0 && old_line < moves[k].a1)
    let move_to = (new_line) => find(range(0, len(moves)), (k) => new_line != () && new_line >= moves[k].b0 && new_line < moves[k].b1)
    let mut marked = []
    for row in rows {
        if row.kind == KIND_REMOVED || row.kind == KIND_ADDED || row.kind == KIND_CHANGED => {
            let moved_away = if row.kind == KIND_ADDED => () else => move_from(row.a)
            let moved_here = if row.kind == KIND_REMOVED => () else => move_to(row.b)
            if row.kind == KIND_CHANGED && (moved_away != () || moved_here != ()) => {
                marked = marked + [{ kind: KIND_REMOVED, a: row.a, b: (), moved: moved_away }, { kind: KIND_ADDED, a: (), b: row.b, moved: moved_here }]
            } else => { marked = marked + [#{ ...row, "moved": if row.kind == KIND_ADDED => moved_here else => moved_away }] }
        } else => { marked = marked + [row] }
    }
    marked
}

test "a function moved down the file, an edit inside it" {
    let f = ["fn helper(x) = {", "    let y = x * 2", "    let z = y + 1", "    z", "}"]
    let mid = map(range(0, 12), (i) => "let k" + show(i) + " = " + show(i))
    let old = join(f + [""] + mid, "\n") + "\n"
    let f2 = col.set(f, 2, "    let z = y + 2")
    let new = join(mid + [""] + f2, "\n") + "\n"
    let d = diff_lines(old, new, { algo: "histogram" })
    let mv = moved_blocks(d)
    assert_eq(len(mv), 1)
    assert_eq((mv[0].a0, mv[0].a1, mv[0].b0, mv[0].b1), (0, 5, 13, 18))
    assert_eq(count_added_and_removed_lines(mv[0].inner), (1, 1))
}

test "a block removed and another added are not a move when unlike" {
    let d = diff_lines("a\nb\nc\nd\nx1\nx2\nx3\n", "a\ny1\ny2\ny3\nb\nc\nd\n")
    assert_eq(moved_blocks(d), [])
}
