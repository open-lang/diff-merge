//! merge3: three versions of a text merged against their base (diff3):
//! what one side changed is taken, what both changed alike is taken
//! once, and what they changed differently is a conflict, kept as a
//! value (its base, ours and theirs) and not only as markers.
//!
//!     let m = merge_texts(base, ours, theirs)
//!     m.clean        // no conflict
//!     m.text         // the merge; a conflict written with Git's markers
//!     m.conflicts    // [#{ base, ours, theirs, at }]
//!     m.from         // per line of m.text: "base", "ours", "theirs", "both" or "conflict"
//!     m.regions      // [#{ kind, base, ours, theirs, lines }]
//!
//! Texts are compared by line (`"\n"`), and a text's end is a line like
//! any other, so the merge gives back exactly what the sides wrote.

use lib.seq { diff_interned_sequences, change_marks_to_opcodes, DEFAULT_ALGORITHM, DEFAULT_BUDGET_MS, OPCODE_EQUAL }

// The three sides, as labels, choices and the `from` of a merged line.
let SIDE_BASE = "base"
let SIDE_OURS = "ours"
let SIDE_THEIRS = "theirs"

// A region's kinds: all three alike, one side changed it, both changed
// it alike, or the sides changed it differently.
let REGION_SAME = "same"
let REGION_OURS = SIDE_OURS
let REGION_THEIRS = SIDE_THEIRS
let REGION_BOTH = "both"
let REGION_CONFLICT = "conflict"

// The choice that settles a conflict with ours, then theirs.
let CHOICE_BOTH = "both"

// How a conflict is written: ours and theirs, or the base between them.
let STYLE_MERGE = "merge"
let STYLE_DIFF3 = "diff3"

// Git's conflict markers.
let OURS_MARKER = "<<<<<<< "
let BASE_MARKER = "||||||| "
let SEPARATOR_MARKER = "======="
let THEIRS_MARKER = ">>>>>>> "

// What a base line with no match on a side is matched to.
let NOT_MATCHED = -1

// Two conflicts this many unchanged lines apart, or fewer, are made one.
let LONGEST_GAP_JOINED = 3

// The character codes that bound ASCII's digits and letters, and the
// last ASCII code: a character past it counts as a letter.
let CODE_DIGIT_ZERO = 48
let CODE_DIGIT_NINE = 57
let CODE_UPPER_A = 65
let CODE_UPPER_Z = 90
let CODE_LOWER_A = 97
let CODE_LOWER_Z = 122
let CODE_LAST_ASCII = 127

// The three line lists interned in one table: equal lines, equal Ints.
fn intern_three_sides(base: [Any], ours: [Any], theirs: [Any]) -> [[Int]] = {
    let mut ids = #{}
    let mut sides = []
    for lines in [base, ours, theirs] {
        let mut side_ids = col.filled(len(lines), 0)
        for (place, line) in enumerate(lines) {
            let id = map_get(ids, line)
            if id == () => {
                let next_id = map_len(ids)
                ids = map_set(ids, line, next_id)
                side_ids[place] = next_id
            } else => { side_ids[place] = id }
        }
        sides = sides + [side_ids]
    }
    sides
}

// For each base line, the line of the other side it is matched to, or
// `NOT_MATCHED`.
fn base_line_matches(base_ids: [Int], side_ids: [Int], options, deadline: Int | Float) -> [Int] = {
    let marks = diff_interned_sequences(base_ids, side_ids, options.algo ?? DEFAULT_ALGORITHM, 0, deadline)
    let mut matches = col.filled(len(base_ids), NOT_MATCHED)
    for opcode in change_marks_to_opcodes(marks.ca, marks.cb) {
        if opcode.tag == OPCODE_EQUAL => {
            for offset in 0..(opcode.a1 - opcode.a0) { matches = col.set(matches, opcode.a0 + offset, opcode.b0 + offset) }
        }
    }
    matches
}

/// The regions of a three-way merge of line lists: `[#{ kind, base,
/// ours, theirs }]`; `kind` `"same"` (all three alike), `"ours"` or
/// `"theirs"` (that side changed it), `"both"` (both changed it alike),
/// `"conflict"`. `options`: `algo`, `budget_ms` (as `diff_lines`),
/// `zealous` (true: a conflict's common head and tail are taken out of
/// it), `simplify` (true: conflicts a few unchanged lines apart made one).
share fn merge_line_regions(base, ours, theirs, options = #{}) = {
    let budget_ms = options.budget_ms ?? DEFAULT_BUDGET_MS
    let deadline = if budget_ms > 0 => time.monotonic_ms() + budget_ms else => 0
    let side_ids = intern_three_sides(base, ours, theirs)
    let base_ids = side_ids[0]
    let ours_ids = side_ids[1]
    let theirs_ids = side_ids[2]
    let ours_matches = base_line_matches(base_ids, ours_ids, options, deadline)
    let theirs_matches = base_line_matches(base_ids, theirs_ids, options, deadline)
    let base_count = len(base)
    let mut regions = []
    let mut base_at = 0
    let mut ours_at = 0
    let mut theirs_at = 0
    while base_at < base_count || ours_at < len(ours) || theirs_at < len(theirs) {
        // a stable run: the base line matched to the next line of both
        let stable_start = base_at
        while base_at < base_count && ours_matches[base_at] == ours_at && theirs_matches[base_at] == theirs_at {
            base_at = base_at + 1
            ours_at = ours_at + 1
            theirs_at = theirs_at + 1
        }
        if base_at > stable_start => {
            let stable_lines = col.slice(base, stable_start, base_at)
            regions = regions + [{ kind: REGION_SAME, base: stable_lines, ours: stable_lines, theirs: stable_lines }]
        }
        if base_at < base_count || ours_at < len(ours) || theirs_at < len(theirs) => {
            // the next base line matched in both: the unstable chunk ends there
            let mut base_end = base_at
            while base_end < base_count && (ours_matches[base_end] < 0 || theirs_matches[base_end] < 0) { base_end = base_end + 1 }
            let ours_end = if base_end < base_count => ours_matches[base_end] else => len(ours)
            let theirs_end = if base_end < base_count => theirs_matches[base_end] else => len(theirs)
            let base_chunk = col.slice(base, base_at, base_end)
            let ours_chunk = col.slice(ours, ours_at, ours_end)
            let theirs_chunk = col.slice(theirs, theirs_at, theirs_end)
            if len(base_chunk) > 0 || len(ours_chunk) > 0 || len(theirs_chunk) > 0 => {
                regions = regions + classify_chunk(base_chunk, ours_chunk, theirs_chunk, options.zealous ?? true)
            }
            base_at = base_end
            ours_at = ours_end
            theirs_at = theirs_end
        }
    }
    if options.simplify ?? true => regions_with_near_conflicts_joined(regions) else => regions
}

// A line with a letter or a digit in it.
fn has_letter_or_digit(line) = any(str.chars(line), (character) => {
    let code = str.char_code(character)
    (code >= CODE_DIGIT_ZERO && code <= CODE_DIGIT_NINE) || (code >= CODE_UPPER_A && code <= CODE_UPPER_Z) ||
        (code >= CODE_LOWER_A && code <= CODE_LOWER_Z) || code > CODE_LAST_ASCII
})

// Two conflicts with only a few unchanged lines between them (3 or
// fewer, or any number with no letter or digit: braces, blank lines)
// made one, as Git does: the conflict reads as one change.
fn regions_with_near_conflicts_joined(regions) = {
    let mut joined = []
    for region in regions {
        let follows_conflict_and_gap = region.kind == REGION_CONFLICT && len(joined) >= 2 && last(joined).kind == REGION_SAME && joined[len(joined) - 2].kind == REGION_CONFLICT
        if follows_conflict_and_gap => {
            let gap = last(joined)
            if len(gap.ours) <= LONGEST_GAP_JOINED || !any(gap.ours, has_letter_or_digit) => {
                let earlier = joined[len(joined) - 2]
                let one_conflict = { kind: REGION_CONFLICT, base: earlier.base + gap.base + region.base, ours: earlier.ours + gap.ours + region.ours, theirs: earlier.theirs + gap.theirs + region.theirs }
                joined = take(joined, len(joined) - 2) + [one_conflict]
            } else => { joined = joined + [region] }
        } else => { joined = joined + [region] }
    }
    joined
}

// The regions of one unstable chunk: what each side has between two
// lines all three agree on.
fn classify_chunk(base, ours, theirs, zealous) = {
    if ours == theirs => [{ kind: if ours == base => REGION_SAME else => REGION_BOTH, base: base, ours: ours, theirs: theirs }]
    else if ours == base => [{ kind: REGION_THEIRS, base: base, ours: ours, theirs: theirs }]
    else if theirs == base => [{ kind: REGION_OURS, base: base, ours: ours, theirs: theirs }]
    else if !zealous => [{ kind: REGION_CONFLICT, base: base, ours: ours, theirs: theirs }]
    else => {
        // the lines both sides start and end with alike are agreed
        let mut head_count = 0
        while head_count < len(ours) && head_count < len(theirs) && ours[head_count] == theirs[head_count] { head_count = head_count + 1 }
        let mut tail_count = 0
        while tail_count < len(ours) - head_count && tail_count < len(theirs) - head_count && ours[len(ours) - 1 - tail_count] == theirs[len(theirs) - 1 - tail_count] { tail_count = tail_count + 1 }
        let head = if head_count > 0 => [{ kind: REGION_BOTH, base: [], ours: take(ours, head_count), theirs: take(theirs, head_count) }] else => []
        let tail = if tail_count > 0 => [{ kind: REGION_BOTH, base: [], ours: skip(ours, len(ours) - tail_count), theirs: skip(theirs, len(theirs) - tail_count) }] else => []
        let ours_middle = col.slice(ours, head_count, len(ours) - tail_count)
        let theirs_middle = col.slice(theirs, head_count, len(theirs) - tail_count)
        let middle = if len(ours_middle) == 0 && len(theirs_middle) == 0 => [] else => [{ kind: REGION_CONFLICT, base: base, ours: ours_middle, theirs: theirs_middle }]
        head + middle + tail
    }
}

/// Three texts merged (see the module). `options`: `merge_line_regions`'
/// and `labels` (`#{ ours, base, theirs }`: the markers' names), `style`
/// (`"merge"`: ours and theirs; `"diff3"`: the base between them).
share fn merge_texts(base, ours, theirs, options = #{}) = {
    let regions = merge_line_regions(str.split(base, "\n"), str.split(ours, "\n"), str.split(theirs, "\n"), options)
    let labels = options.labels ?? #{}
    let style = options.style ?? STYLE_MERGE
    let mut lines = []
    let mut line_sources = []
    let mut conflicts = []
    let mut regions_with_lines = []
    for region in regions {
        let taken = if region.kind == REGION_THEIRS => region.theirs else if region.kind == REGION_CONFLICT => () else => region.ours
        if taken != () => {
            lines = lines + taken
            let source = if region.kind == REGION_SAME => SIDE_BASE else => region.kind
            line_sources = line_sources + col.filled(len(taken), source)
            regions_with_lines = regions_with_lines + [#{ ...region, "lines": taken }]
        } else => {
            let marked = [OURS_MARKER + (labels.ours ?? SIDE_OURS)] + region.ours +
                (if style == STYLE_DIFF3 => [BASE_MARKER + (labels.base ?? SIDE_BASE)] + region.base else => []) +
                [SEPARATOR_MARKER] + region.theirs + [THEIRS_MARKER + (labels.theirs ?? SIDE_THEIRS)]
            conflicts = conflicts + [{ base: join(region.base, "\n"), ours: join(region.ours, "\n"), theirs: join(region.theirs, "\n"), at: len(lines) }]
            lines = lines + marked
            line_sources = line_sources + col.filled(len(marked), REGION_CONFLICT)
            regions_with_lines = regions_with_lines + [#{ ...region, "lines": marked }]
        }
    }
    { text: join(lines, "\n"), clean: len(conflicts) == 0, conflicts: conflicts, from: line_sources, regions: regions_with_lines }
}

/// The merged text when the sides do not conflict, else `()`.
share fn merge_texts_if_clean(base, ours, theirs, options = #{}) = {
    let merge = merge_texts(base, ours, theirs, options)
    if merge.clean => merge.text else => ()
}

/// A merge's conflicts settled: `choices` one per conflict, in order:
/// `"ours"`, `"theirs"`, `"both"` (ours then theirs), `"base"`, or a
/// text of its own. Answers the text.
share fn resolve_conflicts(merge, choices) = {
    let mut lines = []
    let mut conflict_index = 0
    for region in merge.regions {
        if region.kind == REGION_CONFLICT => {
            let choice = if conflict_index < len(choices) => choices[conflict_index] else => SIDE_OURS
            lines = lines + (if choice == SIDE_OURS => region.ours else if choice == SIDE_THEIRS => region.theirs else if choice == CHOICE_BOTH => region.ours + region.theirs
                else if choice == SIDE_BASE => region.base else => str.split(choice, "\n"))
            conflict_index = conflict_index + 1
        } else => { lines = lines + region.lines }
    }
    join(lines, "\n")
}

test "changes to different lines merge; the same change is taken once" {
    let m = merge_texts("a\nb\nc\n", "A\nb\nc\n", "a\nb\nC\n")
    assert(m.clean)
    assert_eq(m.text, "A\nb\nC\n")
    assert_eq(m.from, ["ours", "base", "theirs", "base"])
    assert_eq(merge_texts("a\nb\n", "a\nX\n", "a\nX\n").text, "a\nX\n")
}

test "a conflict as a value and as markers" {
    let m = merge_texts("a\nb\nc", "a\nB1\nc", "a\nB2\nc")
    assert(!m.clean)
    assert_eq(m.conflicts, [{ base: "b", ours: "B1", theirs: "B2", at: 1 }])
    assert_eq(m.text, "a\n<<<<<<< ours\nB1\n=======\nB2\n>>>>>>> theirs\nc")
    assert_eq(resolve_conflicts(m, ["theirs"]), "a\nB2\nc")
    assert_eq(resolve_conflicts(m, ["both"]), "a\nB1\nB2\nc")
    let d3 = merge_texts("a\nb\nc", "a\nB1\nc", "a\nB2\nc", { style: "diff3" })
    assert(str.contains(d3.text, "||||||| base\nb\n======="))
}

test "zealous: lines both sides added alike are not in the conflict" {
    let m = merge_texts("x\n", "x\nsame\nmine\n", "x\nsame\ntheirs\n")
    assert_eq(len(m.conflicts), 1)
    assert_eq((m.conflicts[0].ours, m.conflicts[0].theirs), ("mine", "theirs"))
    assert(str.starts_with(m.text, "x\nsame\n<<<<<<<"))
}

test "many changes on both sides, apart" {
    let base = join(map(range(0, 40), (i) => "l" + show(i)), "\n")
    let ours = str.replace(str.replace(base, "l3\n", "o3\n"), "l20\n", "o20\n")
    let theirs = str.replace(str.replace(base, "l10\n", "t10\n"), "l30\n", "t30\n")
    let m = merge_texts(base, ours, theirs)
    assert(m.clean)
    assert_eq(m.text, str.replace(str.replace(ours, "l10\n", "t10\n"), "l30\n", "t30\n"))
    assert_eq(merge_texts_if_clean(base, ours, base), ours)
    assert_eq(merge_texts_if_clean(base, base, theirs), theirs)
}

test "deleted on one side, edited on the other: a conflict" {
    let m = merge_texts("a\nb\nc", "a\nc", "a\nB\nc")
    assert(!m.clean)
    assert_eq(m.conflicts[0].ours, "")
}
