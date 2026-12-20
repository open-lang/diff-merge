//! structural: olang compared and merged by its declarations, not by
//! its lines: what was added, removed, changed (and how many
//! statements), renamed or moved, said as a summary an agent reads; and a
//! three-way merge that takes changes to different declarations cleanly
//! even when their lines interleave.
//!
//!     let s = diff_olang(old, new)
//!     s.summary   // ["`fn foo`: body changed (2 statements)", "`fn bar`: moved after `baz`", "`let X` renamed to `Y`"]
//!     s.changes   // [#{ change, kind, name, old_name, a_lines, b_lines, stmts, moved }]
//!     let m = merge_olang(base, ours, theirs)   // #{ text, clean, conflicts, structural }
//!
//! The tree is `meta.parse`'s (declarations and statements). A side that does not
//! parse falls back to the text diff and merge, said by `structural: false`.

use lib.seq { ALGORITHM_HISTOGRAM, ALGORITHM_MYERS, OPCODE_EQUAL }
use lib.text { diff_lines, diff_sequences }
use lib.merge3 { merge_texts }

// ── declarations ─────────────────────────────────────────────────────

// The fields of a node that say where it is: its line and column and,
// since meta.parse carries byte spans, its start, end and
// name_span.
let PLACE_FIELDS = ["line", "column", "start", "end", "name_span"]

// The kinds of `meta.parse`'s nodes read here.
let KIND_FUNCTION = "fn"
let KIND_META_FUNCTION = "meta_fn"
let KIND_TEST = "test"
let KIND_TYPE = "type"
let KIND_TRAIT = "trait"
let KIND_BINDING = "let"
let KIND_USE = "use"
let KIND_IMPL = "impl"
let KIND_DECORATED_TYPE = "decorated_type"
let KIND_BLOCK = "block"

// The kinds that have parameters, that have a body of statements, and
// that are named by their `name` field.
let FUNCTION_KINDS = [KIND_FUNCTION, KIND_META_FUNCTION]
let KINDS_WITH_BODY = [KIND_FUNCTION, KIND_META_FUNCTION, KIND_TEST]
let KINDS_NAMED_BY_NAME = [KIND_FUNCTION, KIND_META_FUNCTION, KIND_TEST, KIND_TYPE, KIND_TRAIT]

// What a comment line and a module's doc line start with.
let COMMENT_START = "//"
let MODULE_DOC_START = "//!"

// Between the parts of a declaration's identity when matched by its code.
let FINGERPRINT_SEPARATOR = "\u{0}"

// What a change is, and how a matched pair of declarations differs
// (`PAIR_SAME`, or one of the changes).
let CHANGE_ADDED = "added"
let CHANGE_REMOVED = "removed"
let CHANGE_CHANGED = "changed"
let CHANGE_RENAMED = "renamed"
let CHANGE_MOVED = "moved"
let PAIR_SAME = "same"

// How alike two bodies must be for one to be the other renamed, and the
// fewest statements a body has to be matched that way.
let DEFAULT_RENAME_SIMILARITY = 0.6
let FEWEST_STATEMENTS_MATCHED_BY_LIKENESS = 2

// What a summary says when a side does not parse, and when the lines
// before the first declaration changed.
let NOT_PARSED_SUMMARY = "not parsed: compared as text"
let HEADER_CHANGED_SUMMARY = "the module's header changed"

// Where a merged declaration came from.
let FROM_BOTH = "both"
let FROM_OURS = "ours"
let FROM_THEIRS = "theirs"
let FROM_MERGED = "merged"

// The key a conflict in the lines before the first declaration has.
let HEADER_CONFLICT_KEY = "(header)"

// A node without its places: equal for equal code wherever it is.
fn node_without_places(node) = {
    let type_name = typeof(node)
    if type_name == "Map" => {
        let mut stripped = #{}
        for (field, value) in entries(node) {
            if !contains(PLACE_FIELDS, field) => { stripped = map_set(stripped, field, node_without_places(value)) }
        }
        stripped
    } else if type_name == "List" => map(node, node_without_places)
    else => node
}

// A node without its places, as text.
fn node_fingerprint(node) = show(node_without_places(node))

// The name of a type under decorators, whose declaration the parser keeps
// as its source text.
fn decorated_type_name(declaration_text) = match meta.parse(declaration_text) {
    Ok(nodes) => first(nodes).name ?? "",
    Err(_) => ""
}

// A declaration's name, as a person says it.
fn declaration_name(node) = {
    let kind = node.kind
    if contains(KINDS_NAMED_BY_NAME, kind) => node.name ?? ""
    else if kind == KIND_BINDING => node.name ?? (node.pattern.text ?? "")
    else if kind == KIND_USE => show(node.path ?? "")
    else if kind == KIND_IMPL => (node.trait ?? "") + " for " + show(node.type ?? "")
    else if kind == KIND_DECORATED_TYPE => decorated_type_name(node.decl)
    else => ""
}

// A declaration's statements: a function's or a test's body's, a
// binding's value; each a fingerprint.
fn statement_fingerprints(node) = {
    let body = if contains(KINDS_WITH_BODY, node.kind) => node.body else if node.kind == KIND_BINDING => node.value else => ()
    if body == () => []
    else if (typeof(body) == "Map" || typeof(body) == "Object") && body.kind == KIND_BLOCK => map(body.body ?? [], node_fingerprint)
    else => [node_fingerprint(body)]
}

// The parts of a declaration other than its statements (a function's
// parameters, return type, sharing), as text.
fn signature_fingerprint(node) = {
    if contains(FUNCTION_KINDS, node.kind) => show([node_without_places(node.params ?? []), node_without_places(node.return_type ?? ()), node.shared ?? false, node_without_places(node.type_params ?? [])])
    else if node.kind == KIND_BINDING => show([node.mutable ?? false, node.shared ?? false, node_without_places(node.type ?? ())])
    else => ""
}

// Whether a line is a comment (a declaration's doc above it) and not the
// module's doc.
fn is_comment_line(line) = str.starts_with(str.trim_start(line), COMMENT_START) && !str.starts_with(str.trim_start(line), MODULE_DOC_START)

/// A source's declarations: `Ok(#{ header, decls, eol })`; `header` the
/// lines before the first declaration (the module's doc, blank lines),
/// each declaration `#{ kind, name, label, key, start, end, lines, body,
/// gap, hash, sig, stmts }` with its lines `start..end` (0-based, its doc
/// comments above it included, the blank lines after it too: `body` is
/// them without those `gap` blank lines) so that the header's and the
/// declarations' lines put together are the source; `Err` when it does
/// not parse.
share fn olang_declarations(source) = {
    let parsed = meta.parse(source)
    if is_err(parsed) => return parsed
    let nodes = unwrap(parsed)
    let split_source = str.split(source, "\n")
    let ends_with_line_end = len(split_source) > 0 && last(split_source) == ""
    let source_lines = if ends_with_line_end => take(split_source, len(split_source) - 1) else => split_source
    // each node's first line, its doc comments above it taken in
    let mut first_lines = []
    let mut lowest_line = 0
    for node in nodes {
        let mut first_line = (node.line ?? 1) - 1
        while first_line - 1 >= lowest_line && is_comment_line(source_lines[first_line - 1]) { first_line = first_line - 1 }
        if first_line < lowest_line => { first_line = lowest_line }
        first_lines = first_lines + [first_line]
        lowest_line = (node.line ?? 1)
    }
    let mut declarations = []
    let mut label_counts = #{}
    for (index, node) in enumerate(nodes) {
        let start = first_lines[index]
        let end = if index + 1 < len(nodes) => first_lines[index + 1] else => len(source_lines)
        let name = declaration_name(node)
        let kind = if node.kind == KIND_DECORATED_TYPE => KIND_TYPE else => node.kind
        let label = if name == "" => kind else => kind + " " + name
        let earlier_with_label = map_get(label_counts, label) ?? 0
        label_counts = map_set(label_counts, label, earlier_with_label + 1)
        let lines = col.slice(source_lines, start, end)
        let mut gap = 0
        while gap < len(lines) && str.trim(lines[len(lines) - 1 - gap]) == "" { gap = gap + 1 }
        // a second declaration with a label is told apart by its number
        let key = if earlier_with_label == 0 => label else => label + " #" + show(earlier_with_label + 1)
        declarations = declarations + [{ kind: kind, name: name, label: label, key: key,
            start: start, end: end, lines: lines, body: take(lines, len(lines) - gap), gap: gap,
            hash: node_fingerprint(node), sig: signature_fingerprint(node), stmts: statement_fingerprints(node) }]
    }
    let header_end = if len(declarations) > 0 => first(declarations).start else => len(source_lines)
    Ok({ header: col.slice(source_lines, 0, header_end), decls: declarations, eol: ends_with_line_end })
}

// ── the diff ─────────────────────────────────────────────────────────

// How alike two statement lists are, 0 to 1 (Dice over the multisets);
// two empty lists are alike.
fn statement_similarity(old_statements, new_statements) = {
    if len(old_statements) + len(new_statements) == 0 => return 1.0
    let mut unmatched_counts = #{}
    for statement in old_statements { unmatched_counts = map_set(unmatched_counts, statement, (map_get(unmatched_counts, statement) ?? 0) + 1) }
    let mut common = 0
    for statement in new_statements {
        let unmatched = map_get(unmatched_counts, statement) ?? 0
        if unmatched > 0 => {
            unmatched_counts = map_set(unmatched_counts, statement, unmatched - 1)
            common = common + 1
        }
    }
    2.0 * to_float(common) / to_float(len(old_statements) + len(new_statements))
}

// A body's statements compared: `#{ added, removed, changed }` (a
// replaced run's pairs are changed, the rest added or removed).
fn count_statement_changes(old_statements, new_statements) = {
    let diff = diff_sequences(old_statements, new_statements, { algo: ALGORITHM_HISTOGRAM, key: (statement) => statement })
    fold(diff.ops, #{ "added": 0, "removed": 0, "changed": 0 }, (counts, opcode) => {
        let old_count = opcode.a1 - opcode.a0
        let new_count = opcode.b1 - opcode.b0
        if opcode.tag == OPCODE_EQUAL => counts
        else => { added: counts.added + max(0, new_count - old_count), removed: counts.removed + max(0, old_count - new_count), changed: counts.changed + min(old_count, new_count) }
    })
}

// Why a side did not parse, as text.
fn parse_error_text(parsed) = match parsed { Err(why) => show(why), _ => "" }

// A count and its noun, plural when the count is not one.
fn count_with_noun(count, noun) = show(count) + " " + noun + (if count == 1 => "" else => "s")

// What a declaration is matched by when its code is the same under
// another name: its kind, signature and statements.
fn code_fingerprint(declaration) = declaration.kind + FINGERPRINT_SEPARATOR + declaration.sig + FINGERPRINT_SEPARATOR + show(declaration.stmts)

/// Two olang sources compared by declaration: `#{ structural, changes,
/// summary, pairs, text }`. Each change `#{ change, kind, name, old_name,
/// label, a_lines, b_lines, stmts, sig, moved, after }`; `change`
/// `"added"`, `"removed"`, `"changed"`, `"renamed"` or `"moved"` (a
/// change also moved says `moved: true`); `a_lines`/`b_lines` the
/// 0-based `(start, end)` lines on each side; `stmts` the statement counts
/// of a body changed; `sig` whether the parameters (or a binding's form)
/// changed. `summary` says each in a line. `options.rename` (0.6): how
/// alike two bodies must be for one to be the other renamed. When a side
/// does not parse: `structural: false` and `text` the line diff.
share fn diff_olang(old, new, options = #{}) = {
    let old_parsed = olang_declarations(old)
    let new_parsed = olang_declarations(new)
    if is_err(old_parsed) || is_err(new_parsed) => return { structural: false, changes: [], summary: [NOT_PARSED_SUMMARY], pairs: [],
        error: parse_error_text(if is_err(old_parsed) => old_parsed else => new_parsed), text: diff_lines(old, new, options) }
    let old_declarations = unwrap(old_parsed).decls
    let new_declarations = unwrap(new_parsed).decls
    // 1 where a declaration is matched
    let mut old_matched = col.filled(len(old_declarations), 0)
    let mut new_matched = col.filled(len(new_declarations), 0)
    let mut pairs = []      // (old index, new index, how they differ)
    // 1. top down: the same code under the same key
    let mut new_index_by_key = #{}
    for (new_index, declaration) in enumerate(new_declarations) { new_index_by_key = map_set(new_index_by_key, declaration.key, new_index) }
    for (old_index, declaration) in enumerate(old_declarations) {
        let new_index = map_get(new_index_by_key, declaration.key)
        if new_index != () => {
            if new_matched[new_index] == 0 => {
                old_matched = col.set(old_matched, old_index, 1)
                new_matched = col.set(new_matched, new_index, 1)
                pairs = pairs + [(old_index, new_index, if old_declarations[old_index].hash == new_declarations[new_index].hash => PAIR_SAME else => CHANGE_CHANGED)]
            }
        }
    }
    // 2. the same code under another name: renamed
    let mut new_index_by_code = #{}
    for (new_index, declaration) in enumerate(new_declarations) {
        if new_matched[new_index] == 0 => { new_index_by_code = map_set(new_index_by_code, code_fingerprint(declaration), new_index) }
    }
    for (old_index, declaration) in enumerate(old_declarations) {
        if old_matched[old_index] == 0 && len(declaration.stmts) > 0 => {
            let new_index = map_get(new_index_by_code, code_fingerprint(declaration))
            if new_index != () => { if new_matched[new_index] == 0 => {
                old_matched = col.set(old_matched, old_index, 1)
                new_matched = col.set(new_matched, new_index, 1)
                pairs = pairs + [(old_index, new_index, CHANGE_RENAMED)]
            } }
        }
    }
    // 3. bottom up: alike bodies of the same kind, renamed and changed
    let needed_similarity = options.rename ?? DEFAULT_RENAME_SIMILARITY
    for (old_index, declaration) in enumerate(old_declarations) {
        if old_matched[old_index] == 0 && len(declaration.stmts) >= FEWEST_STATEMENTS_MATCHED_BY_LIKENESS => {
            let mut best_index = -1
            let mut best_similarity = needed_similarity
            for (new_index, candidate) in enumerate(new_declarations) {
                if new_matched[new_index] == 0 && candidate.kind == declaration.kind && len(candidate.stmts) >= FEWEST_STATEMENTS_MATCHED_BY_LIKENESS => {
                    let similarity = statement_similarity(declaration.stmts, candidate.stmts)
                    if similarity >= best_similarity => { best_index = new_index; best_similarity = similarity }
                }
            }
            if best_index >= 0 => {
                old_matched = col.set(old_matched, old_index, 1)
                new_matched = col.set(new_matched, best_index, 1)
                pairs = pairs + [(old_index, best_index, CHANGE_RENAMED)]
            }
        }
    }
    // moves: the matched pairs off the longest run kept in order
    let pairs_in_old_order = col.sort_by(pairs, (pair) => pair[0])
    let new_indexes = map(pairs_in_old_order, (pair) => pair[1])
    let new_indexes_in_order = sort(new_indexes)
    let order = diff_sequences(new_indexes, new_indexes_in_order, { algo: ALGORITHM_MYERS, key: (new_index) => show(new_index) })
    let mut is_moved = #{}
    for opcode in order.ops {
        if opcode.tag != OPCODE_EQUAL => { for place in opcode.b0..opcode.b1 { is_moved = map_set(is_moved, new_indexes_in_order[place], true) } }
    }
    let label_before = (new_index) => if new_index == 0 => () else => new_declarations[new_index - 1].label
    let mut changes = []
    for (old_index, new_index, difference) in pairs_in_old_order {
        let old_declaration = old_declarations[old_index]
        let new_declaration = new_declarations[new_index]
        let moved = map_get(is_moved, new_index) ?? false
        if difference != PAIR_SAME || moved => {
            let statement_counts = if old_declaration.hash == new_declaration.hash => () else => count_statement_changes(old_declaration.stmts, new_declaration.stmts)
            let change = if difference == PAIR_SAME => CHANGE_MOVED else => difference
            changes = changes + [{ change: change, kind: new_declaration.kind, name: new_declaration.name, old_name: old_declaration.name, label: new_declaration.label, old_label: old_declaration.label,
                a_lines: (old_declaration.start, old_declaration.end), b_lines: (new_declaration.start, new_declaration.end), stmts: statement_counts,
                sig: old_declaration.sig != new_declaration.sig, moved: moved, after: label_before(new_index) }]
        }
    }
    for (old_index, declaration) in enumerate(old_declarations) {
        if old_matched[old_index] == 0 => { changes = changes + [{ change: CHANGE_REMOVED, kind: declaration.kind, name: declaration.name, old_name: declaration.name, label: declaration.label, old_label: declaration.label,
            a_lines: (declaration.start, declaration.end), b_lines: (), stmts: (), sig: false, moved: false, after: () }] }
    }
    for (new_index, declaration) in enumerate(new_declarations) {
        if new_matched[new_index] == 0 => { changes = changes + [{ change: CHANGE_ADDED, kind: declaration.kind, name: declaration.name, old_name: (), label: declaration.label, old_label: (),
            a_lines: (), b_lines: (declaration.start, declaration.end), stmts: (), sig: false, moved: false, after: label_before(new_index) }] }
    }
    let header_changed = unwrap(old_parsed).header != unwrap(new_parsed).header
    { structural: true, changes: changes, summary: (if header_changed => [HEADER_CHANGED_SUMMARY] else => []) + map(changes, describe_change), pairs: pairs_in_old_order, text: () }
}

// A change said in a line.
fn describe_change(change) = {
    let quoted_label = "`" + change.label + "`"
    if change.change == CHANGE_ADDED => quoted_label + " added" + (if change.after == () => " first" else => " after `" + change.after + "`")
    else if change.change == CHANGE_REMOVED => "`" + change.old_label + "` removed"
    else => {
        let mut parts = []
        if change.change == CHANGE_RENAMED => { parts = parts + ["renamed from `" + change.old_name + "`"] }
        if change.sig => { parts = parts + [if contains(FUNCTION_KINDS, change.kind) => "parameters changed" else => "its form changed"] }
        if change.stmts != () => {
            let counts = change.stmts
            let total = counts.added + counts.removed + counts.changed
            if total > 0 => {
                let counts_said = filter([(counts.changed, "changed"), (counts.added, "added"), (counts.removed, "removed")], (count_and_word) => count_and_word[0] > 0)
                parts = parts + ["body changed (" + count_with_noun(total, "statement") + ": " + join(map(counts_said, (count_and_word) => show(count_and_word[0]) + " " + count_and_word[1]), ", ") + ")"]
            } else if !change.sig && change.change != CHANGE_RENAMED => { parts = parts + ["reformatted"] }
        }
        if change.moved => { parts = parts + ["moved " + (if change.after == () => "to the top" else => "after `" + change.after + "`")] }
        quoted_label + ": " + join(parts, ", ")
    }
}

// ── the merge ────────────────────────────────────────────────────────

// A merge that needed no merging: one side's text, whole.
fn whole_side_merge(text) = { text: text, clean: true, conflicts: [], decisions: [], structural: true }

/// Three olang sources merged by declaration: a declaration one side
/// changed (added, removed, edited) is taken from that side; one both
/// changed is merged as text within it (`merge_texts`), a conflict only
/// there. Ours' order, a declaration only theirs added put after the one
/// it follows in theirs. `#{ text, clean, conflicts, decisions,
/// structural }`; each conflict `#{ key, base, ours, theirs }`, each
/// decision `#{ key, from }` (`"ours"`, `"theirs"`, `"both"`,
/// `"merged"`). Falls back to `merge_texts` (`structural: false`) when a
/// side does not parse.
share fn merge_olang(base, ours, theirs, options = #{}) = {
    // a side unchanged as a whole: the other, exactly
    if ours == theirs => return whole_side_merge(ours)
    if theirs == base => return whole_side_merge(ours)
    if ours == base => return whole_side_merge(theirs)
    let base_parsed = olang_declarations(base)
    let ours_parsed = olang_declarations(ours)
    let theirs_parsed = olang_declarations(theirs)
    if is_err(base_parsed) || is_err(ours_parsed) || is_err(theirs_parsed) => {
        let text_merge = merge_texts(base, ours, theirs, options)
        return #{ ...text_merge, "decisions": [], "structural": false }
    }
    let base_source = unwrap(base_parsed)
    let ours_source = unwrap(ours_parsed)
    let theirs_source = unwrap(theirs_parsed)
    let declarations_by_key = (declarations) => fold(declarations, #{}, (by_key, declaration) => map_set(by_key, declaration.key, declaration))
    let base_by_key = declarations_by_key(base_source.decls)
    let ours_by_key = declarations_by_key(ours_source.decls)
    let theirs_by_key = declarations_by_key(theirs_source.decls)
    // the order: ours', then theirs' new ones after their predecessor
    let mut order = map(ours_source.decls, (declaration) => declaration.key)
    let mut previous_key = ()
    for declaration in theirs_source.decls {
        if map_get(ours_by_key, declaration.key) == () && map_get(base_by_key, declaration.key) == () => {
            let insert_at = if previous_key == () => 0 else => (col.index_of(order, previous_key) ?? (len(order) - 1)) + 1
            order = col.splice(order, insert_at, 0, [declaration.key])
        }
        if col.index_of(order, declaration.key) != () => { previous_key = declaration.key }
    }
    // the header, merged as text
    let base_header = join(base_source.header, "\n")
    let ours_header = join(ours_source.header, "\n")
    let theirs_header = join(theirs_source.header, "\n")
    let header_merge = merge_texts(base_header, ours_header, theirs_header, options)
    let mut conflicts = if header_merge.clean => [] else => [{ key: HEADER_CONFLICT_KEY, base: base_header, ours: ours_header, theirs: theirs_header }]
    let mut merged_lines = if len(ours_source.header) + len(theirs_source.header) + len(base_source.header) == 0 => [] else => str.split(header_merge.text, "\n")
    let mut decisions = []
    let keys = order + filter(map(base_source.decls, (declaration) => declaration.key), (key) => !contains(order, key))
    let mut kept = []      // (body, gap)
    for key in keys {
        let base_declaration = map_get(base_by_key, key)
        let ours_declaration = map_get(ours_by_key, key)
        let theirs_declaration = map_get(theirs_by_key, key)
        // a side without the declaration has `()` for its body
        let base_body = base_declaration.body
        let ours_body = ours_declaration.body
        let theirs_body = theirs_declaration.body
        let mut taken_body = ()
        let mut from = ""
        if ours_body == theirs_body => { taken_body = ours_body; from = FROM_BOTH }
        else if ours_body == base_body => { taken_body = theirs_body; from = FROM_THEIRS }
        else if theirs_body == base_body => { taken_body = ours_body; from = FROM_OURS }
        else => {
            let base_text = join(base_body ?? [], "\n")
            let ours_text = join(ours_body ?? [], "\n")
            let theirs_text = join(theirs_body ?? [], "\n")
            let body_merge = merge_texts(base_text, ours_text, theirs_text, options)
            taken_body = str.split(body_merge.text, "\n")
            from = FROM_MERGED
            if !body_merge.clean => { conflicts = conflicts + [{ key: key, base: base_text, ours: ours_text, theirs: theirs_text }] }
        }
        if from != FROM_BOTH => { decisions = decisions + [{ key: key, from: from }] }
        // the blank lines after it: ours' where ours has it, else theirs'
        let gap = if ours_declaration != () => ours_declaration.gap else if theirs_declaration != () => theirs_declaration.gap else => 1
        if taken_body != () => { kept = kept + [(taken_body, gap)] }
    }
    for (index, body_and_gap) in enumerate(kept) {
        let (body, gap) = body_and_gap
        let is_last = index == len(kept) - 1
        // between declarations at least one blank line; after the last, ours' own
        let blank_lines = if is_last => (if len(ours_source.decls) > 0 => last(ours_source.decls).gap else => 0) else => max(gap, 1)
        merged_lines = merged_lines + body + col.filled(blank_lines, "")
    }
    let text = join(merged_lines, "\n") + (if ours_source.eol && len(merged_lines) > 0 => "\n" else => "")
    { text: text, clean: len(conflicts) == 0, conflicts: conflicts, decisions: decisions, structural: true }
}

test "declarations cover the source exactly, doc comments with their declaration" {
    let src = "//! the module\nuse lib.x { a }\n\n/// f's doc\nfn f(x) = x + 1\n\nlet K = 3\n"
    let r = unwrap(olang_declarations(src))
    assert_eq(map(r.decls, (d) => d.key), ["use lib.x", "fn f", "let K"])
    assert_eq(r.decls[1].lines, ["/// f's doc", "fn f(x) = x + 1", ""])
    let back = join(r.header + flatten(map(r.decls, (d) => d.lines)), "\n") + "\n"
    assert_eq(back, src)
}

test "a body changed, a declaration added and removed, said in words" {
    let old = "fn a(x) = {\n    let y = x\n    y + 1\n}\n\nfn gone() = 1\n"
    let new = "fn a(x) = {\n    let y = x * 2\n    let z = y\n    z + 1\n}\n\nfn fresh() = 2\n"
    let s = diff_olang(old, new)
    assert(s.structural)
    assert_eq(s.summary, ["`fn a`: body changed (3 statements: 2 changed, 1 added)", "`fn gone` removed", "`fn fresh` added after `fn a`"])
}

test "a type under a decorator is compared by its name" {
    let old = "@json\ntype Reading = struct { kwh: Float }\n"
    let new = "@json\ntype Reading = struct { kwh: Float, at: Int }\n"
    assert_eq(map(diff_olang(old, new).changes, (c) => (c.change, c.name)), [("changed", "Reading")])
}

test "a pure reordering shows moves, not deletions; a rename shows as a rename" {
    let old = "fn a() = 1\n\nfn b() = 2\n\nfn c() = 3\n"
    let moved = "fn b() = 2\n\nfn c() = 3\n\nfn a() = 1\n"
    let s = diff_olang(old, moved)
    assert_eq(map(s.changes, (c) => (c.change, c.label)), [("moved", "fn a")])
    assert_eq(s.summary, ["`fn a`: moved after `fn c`"])
    let renamed = diff_olang("fn total(xs) = {\n    let s = sum(xs)\n    s * 2\n}\n", "fn doubled_total(xs) = {\n    let s = sum(xs)\n    s * 2\n}\n")
    assert_eq(renamed.summary, ["`fn doubled_total`: renamed from `total`"])
    let both = diff_olang("fn f(a) = {\n    let x = a\n    let y = x\n    y\n}\n", "fn g(a) = {\n    let x = a\n    let y = x\n    y + 1\n}\n")
    assert_eq(map(both.changes, (c) => (c.change, c.old_name, c.name)), [("renamed", "f", "g")])
}

test "parameters changed; reformatting alone is no change; unparsable falls back to text" {
    assert_eq(diff_olang("fn f(a) = a\n", "fn f(a, b) = a\n").summary, ["`fn f`: parameters changed"])
    assert_eq(diff_olang("fn f(a) = a + 1\n", "fn f(a) =   a+1\n").changes, [])
    let t = diff_olang("fn f(a) = a\n", "fn f(a = \n")
    assert(!t.structural)
    assert(t.text != ())
}

test "changes to different declarations merge even where their lines interleave" {
    let base = "fn a() = 1\n\nfn b() = 2\n"
    // both add a declaration at the end, and each edits another
    let ours = "fn a() = 10\n\nfn b() = 2\n\nfn mine() = 3\n"
    let theirs = "fn a() = 1\n\nfn b() = 20\n\nfn theirs() = 4\n"
    assert(!merge_texts(base, ours, theirs).clean, "a text merge conflicts here")
    let m = merge_olang(base, ours, theirs)
    assert(m.clean)
    assert_eq(m.text, "fn a() = 10\n\nfn b() = 20\n\nfn theirs() = 4\n\nfn mine() = 3\n")
    assert(is_ok(meta.parse(m.text)))
}

test "a declaration both changed merges within it; differently on the same line conflicts there" {
    let base = "fn f() = {\n    let a = 1\n    let b = 2\n    a + b\n}\n"
    let ours = "fn f() = {\n    let a = 10\n    let b = 2\n    a + b\n}\n"
    let theirs = "fn f() = {\n    let a = 1\n    let b = 2\n    a * b\n}\n"
    let m = merge_olang(base, ours, theirs)
    assert(m.clean)
    assert_eq(m.text, "fn f() = {\n    let a = 10\n    let b = 2\n    a * b\n}\n")
    let c = merge_olang(base, ours, str.replace(base, "let a = 1", "let a = 99"))
    assert(!c.clean)
    assert_eq(map(c.conflicts, (x) => x.key), ["fn f"])
    assert_eq(merge_olang(base, base, theirs).text, theirs)
    assert_eq(merge_olang(base, ours, base).text, ours)
}
