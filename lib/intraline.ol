//! intraline: what changed within a changed line: by word or by
//! character, never splitting a visible character (a grapheme cluster).
//!
//!     intraline_changes("let x = 1", "let y = 1")
//!     // #{ a: [(4, 5)], b: [(4, 5)], a_parts, b_parts }
//!
//! Spans are half-open character (code point) ranges, the ones
//! `str.substring` takes; parts are the line cut at them, each
//! `#{ text, changed }`, ready to draw.

use lib.seq { diff_interned_sequences, change_marks_to_opcodes, intern_sequences, ALGORITHM_MYERS, OPCODE_EQUAL, OPCODE_REPLACE }

// The ways a line is cut into tokens.
let MODE_WORD = "word"
let MODE_CHARACTER = "char"

// A grapheme's class: a word's, whitespace, punctuation.
let CLASS_WORD = 0
let CLASS_WHITESPACE = 1
let CLASS_PUNCTUATION = 2

// The class before a line's first grapheme: none.
let NO_CLASS = -1

// The character codes that bound ASCII's digits and letters, and the
// underscore, which counts as a word's character.
let CODE_DIGIT_ZERO = 48
let CODE_DIGIT_NINE = 57
let CODE_UPPER_A = 65
let CODE_UPPER_Z = 90
let CODE_LOWER_A = 97
let CODE_LOWER_Z = 122
let CODE_UNDERSCORE = 95

// The milliseconds one line's comparison may take.
let DEFAULT_LINE_BUDGET_MS = 20

// The longest run of equal tokens between two changes that is said
// changed too, by word and by character.
let DEFAULT_MIN_EQUAL_WORDS = 1
let DEFAULT_MIN_EQUAL_CHARACTERS = 2

// The two sides of an opcode: its fields are the side's letter and 0
// (the start) or 1 (the end).
let OLD_SIDE = "a"
let NEW_SIDE = "b"
let START_SUFFIX = "0"
let END_SUFFIX = "1"

fn is_ascii_word_code(code: Int) -> Bool =
    (code >= CODE_DIGIT_ZERO && code <= CODE_DIGIT_NINE) || (code >= CODE_UPPER_A && code <= CODE_UPPER_Z) ||
    (code >= CODE_LOWER_A && code <= CODE_LOWER_Z) || code == CODE_UNDERSCORE

// A grapheme's class. One outside ASCII is a word's.
fn grapheme_class(grapheme: String) -> Int = {
    if str.trim(grapheme) == "" => CLASS_WHITESPACE
    else if str.is_ascii(grapheme) => (if is_ascii_word_code(str.char_code(grapheme)) => CLASS_WORD else => CLASS_PUNCTUATION)
    else => CLASS_WORD
}

/// A line cut into tokens: by `"word"` (runs of word characters, runs of
/// whitespace, each punctuation mark alone) or `"char"` (each grapheme).
share fn line_tokens(line: String, mode: String = MODE_WORD) -> [String] = {
    let graphemes = str.graphemes(line)
    if mode == MODE_CHARACTER => return graphemes
    let mut tokens = []
    let mut token = ""
    let mut token_class = NO_CLASS
    for grapheme in graphemes {
        let class = grapheme_class(grapheme)
        if class == token_class && class != CLASS_PUNCTUATION => { token = token + grapheme }
        else => {
            if token != "" => { tokens = tokens + [token] }
            token = grapheme
            token_class = class
        }
    }
    if token != "" => { tokens = tokens + [token] }
    tokens
}

/// What differs between lines `old_line` and `new_line`: `#{ a, b,
/// a_parts, b_parts }` (see the module). `options`: `mode` (`"word"`,
/// `"char"`), `case` (true ignores case), `budget_ms` (20), `min_equal`
/// (a run of this many tokens or fewer between two changes is said
/// changed too, so a line reads as a few changes and not as confetti: 1
/// by word, 2 by char).
share fn intraline_changes(old_line, new_line, options = #{}) = {
    let mode = options.mode ?? MODE_WORD
    let old_tokens = line_tokens(old_line, mode)
    let new_tokens = line_tokens(new_line, mode)
    let key_of = if options.case ?? false => (token) => str.to_lower(token) else => ()
    let (old_ids, new_ids, _distinct) = intern_sequences(old_tokens, new_tokens, key_of)
    let marks = diff_interned_sequences(old_ids, new_ids, ALGORITHM_MYERS, options.budget_ms ?? DEFAULT_LINE_BUDGET_MS)
    let min_equal = options.min_equal ?? (if mode == MODE_CHARACTER => DEFAULT_MIN_EQUAL_CHARACTERS else => DEFAULT_MIN_EQUAL_WORDS)
    let opcodes = opcodes_with_short_equal_runs_folded(change_marks_to_opcodes(marks.ca, marks.cb), min_equal, old_tokens)
    let (old_spans, old_parts) = changed_spans_and_parts(old_tokens, opcodes, OLD_SIDE)
    let (new_spans, new_parts) = changed_spans_and_parts(new_tokens, opcodes, NEW_SIDE)
    { a: old_spans, b: new_spans, a_parts: old_parts, b_parts: new_parts, timed_out: marks.timed_out }
}

// Short equal runs between two changes folded into the change, except
// whitespace-only ones kept when they are the gap between words.
fn opcodes_with_short_equal_runs_folded(opcodes: [Map], min_equal: Int, old_tokens: [String]) -> [Map] = {
    if min_equal <= 0 || len(opcodes) < 3 => return opcodes
    let mut folded = []
    for (index, opcode) in enumerate(opcodes) {
        let is_inner = index > 0 && index < len(opcodes) - 1
        let is_short = opcode.tag == OPCODE_EQUAL && is_inner && opcode.a1 - opcode.a0 <= min_equal &&
            any(range(opcode.a0, opcode.a1), (t) => str.trim(old_tokens[t]) != "")
        let current = if is_short => #{ ...opcode, "tag": OPCODE_REPLACE } else => opcode
        let previous = last(folded)
        if previous != () && previous.tag != OPCODE_EQUAL && current.tag != OPCODE_EQUAL => {
            folded = col.set(folded, len(folded) - 1, { tag: OPCODE_REPLACE, a0: previous.a0, a1: current.a1, b0: previous.b0, b1: current.b1 })
        } else => { folded = folded + [current] }
    }
    folded
}

// A side's changed spans (code point ranges) and parts.
fn changed_spans_and_parts(tokens: [String], opcodes: [Map], side: String) -> ([(Int, Int)], [Map]) = {
    let start_field = side + START_SUFFIX
    let end_field = side + END_SUFFIX
    // each token's start, in code points, and the line's length after them
    let mut token_starts = col.filled(len(tokens) + 1, 0)
    let mut position = 0
    for (place, token) in enumerate(tokens) {
        token_starts[place] = position
        position = position + str.length(token)
    }
    token_starts[len(tokens)] = position
    let mut spans = []
    let mut parts = []
    for opcode in opcodes {
        let first_token = map_get(opcode, start_field)
        let end_token = map_get(opcode, end_field)
        if end_token > first_token => {
            let text = join(col.slice(tokens, first_token, end_token), "")
            let changed = opcode.tag != OPCODE_EQUAL
            if changed => {
                let last_span = last(spans)
                if last_span != () && last_span[1] == token_starts[first_token] => { spans = col.set(spans, len(spans) - 1, (last_span[0], token_starts[end_token])) }
                else => { spans = spans + [(token_starts[first_token], token_starts[end_token])] }
            }
            let last_part = last(parts)
            if last_part != () && last_part.changed == changed => { parts = col.set(parts, len(parts) - 1, { text: last_part.text + text, changed: changed }) }
            else => { parts = parts + [{ text: text, changed: changed }] }
        }
    }
    (spans, parts)
}

test "tokens by word and by character, clusters kept whole" {
    assert_eq(line_tokens("let x_1 = f(y);"), ["let", " ", "x_1", " ", "=", " ", "f", "(", "y", ")", ";"])
    assert_eq(line_tokens("e\u{301}t\u{e9}", "char"), ["e\u{301}", "t", "\u{e9}"])
    assert_eq(line_tokens("naïve café"), ["naïve", " ", "café"])
}

test "a word changed within a line" {
    let r = intraline_changes("let x = 1", "let y = 1")
    assert_eq((r.a, r.b), ([(4, 5)], [(4, 5)]))
    assert_eq(r.b_parts, [{ text: "let ", changed: false }, { text: "y", changed: true }, { text: " = 1", changed: false }])
}

test "by character, spans are code points and never split a cluster" {
    let r = intraline_changes("cafe\u{301} ok", "cafe ok", { mode: "char" })
    // é as e + combining accent is one grapheme, two code points
    assert_eq(r.a, [(3, 5)])
    assert_eq(r.b, [(3, 4)])
}

test "nothing differs, everything differs" {
    assert_eq(intraline_changes("same", "same").a, [])
    let r = intraline_changes("", "new words")
    assert_eq((r.a, r.b), ([], [(0, 9)]))
}
