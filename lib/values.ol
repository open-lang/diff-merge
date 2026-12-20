//! values: olang values compared, patched and merged: maps by key,
//! records by field, lists by an element's key or by LCS, nested, every
//! change at a path (`["rows", 3, "summary"]`).
//!
//!     let ops = diff_values(a, b, #{ "key": "id" })   // [#{ op, path, value, old }]
//!     apply_values(a, ops) == b                       // true
//!     apply_values(b, invert_values(ops)) == a        // true
//!     ops_to_json_patch(ops)                          // RFC 6902's ops
//!     let m = merge_values(base, ours, theirs, #{ "policy": "newer", "at": #{ "ours": t1, "theirs": t2 } })
//!     m.value; m.decisions; flip_decision(m, 0)
//!
//! `options.key` names the field that identifies a list's elements (a
//! String, or a function of the list's path answering one or `()`): such
//! a list (every element a map with that field) is matched by it, and its
//! elements are addressed in paths by their key. Other lists are matched
//! by LCS and addressed by index.

use lib.seq { DEFAULT_ALGORITHM, OPCODE_EQUAL }
use lib.text { diff_sequences }

/// What stands for a value that is not there (a key absent on a side),
/// in decisions and in `set_value_at_path`.
share let ABSENT_VALUE = "\u{0}diff_merge:absent"

// What a value is for comparing: a map (or a record), a list, or
// anything else.
let KIND_MAP = "map"
let KIND_LIST = "list"
let KIND_ATOM = "atom"

// The ops a diff makes. `apply_values` matches on these and on JSON
// Patch's other three (`move`, `copy`, `test`) as literals: a name in a
// pattern binds, so a pattern cannot read a constant.
let OP_ADD = "add"
let OP_REMOVE = "remove"
let OP_REPLACE = "replace"

// The path segment that names the end of a list (JSON Pointer's).
let END_OF_LIST_SEGMENT = "-"

// JSON Pointer: the separator, and how `~` and `/` are written in a
// segment.
let POINTER_SEPARATOR = "/"
let POINTER_TILDE = "~0"
let POINTER_SLASH = "~1"

// A decision's kinds, and the side it took.
let DECISION_ONE_SIDE = "one-side"
let DECISION_CONFLICT = "conflict"
let SIDE_OURS = "ours"
let SIDE_THEIRS = "theirs"
let SIDE_CUSTOM = "custom"

// The policies that have a name (a function is the other kind).
let POLICY_OURS = "ours"
let POLICY_THEIRS = "theirs"
let POLICY_NEWER = "newer"

// Why a decision was made, as a person reads it.
let WHY_ONE_SIDE = "changed on one side"
let WHY_POLICY_FUNCTION = "the policy's function"
let WHY_NEWER = "both changed; the newer side"
let WHY_FLIPPED = "flipped"

fn is_map(value) = {
    let type_name = typeof(value)
    type_name == "Map" || type_name == "Object" || type_name == "JsonObject"
}

fn value_kind(value) = {
    let type_name = typeof(value)
    if type_name == "Map" || type_name == "Object" || type_name == "JsonObject" => KIND_MAP else if type_name == "List" => KIND_LIST else => KIND_ATOM
}

// The field `options.key` names for the list at `path`, or `()`.
fn key_field_at(path, options) = {
    let key = options.key ?? ()
    if key == () => () else if typeof(key) == "String" => key else => key(path)
}

// The key field for the list at `path`, when every element has it.
fn key_field_of_list(elements, path, options) = {
    let field = key_field_at(path, options)
    if field == () => return ()
    for element in elements {
        if !is_map(element) || !map_has_key(element, field) => return ()
    }
    field
}

// A keyed list's elements by key.
fn elements_by_key(elements, field) = {
    let mut by_key = #{}
    for element in elements { by_key = map_set(by_key, map_get(element, field), element) }
    by_key
}

// ── diffs ────────────────────────────────────────────────────────────

/// The changes from `old` to `new`: `[#{ op, path, value, old }]`; `op`
/// `"add"`, `"remove"` or `"replace"`; applied in order they turn `old`
/// into `new` (list indexes as they stand when each op applies, as JSON
/// Patch has them). `options`: `key` (see the module), `algo` (the LCS's,
/// `diff_sequences`').
share fn diff_values(old, new, options = #{}) = diff_values_at(old, new, [], options, [])

// The ops so far (`ops`) with the changes from `old` to `new`, both at
// `path`, added.
fn diff_values_at(old, new, path, options, ops) = {
    if old == new => return ops
    let old_kind = value_kind(old)
    let new_kind = value_kind(new)
    if old_kind == KIND_MAP && new_kind == KIND_MAP => {
        let mut all_ops = ops
        for key in map_keys(old) {
            if !map_has_key(new, key) => { all_ops = all_ops + [{ op: OP_REMOVE, path: path + [key], value: (), old: map_get(old, key) }] }
            else => { all_ops = diff_values_at(map_get(old, key), map_get(new, key), path + [key], options, all_ops) }
        }
        for key in map_keys(new) {
            if !map_has_key(old, key) => { all_ops = all_ops + [{ op: OP_ADD, path: path + [key], value: map_get(new, key), old: () }] }
        }
        all_ops
    } else if old_kind == KIND_LIST && new_kind == KIND_LIST => {
        let field = key_field_of_list(old + new, path, options)
        if field != () => diff_keyed_lists(old, new, path, field, options, ops) else => diff_unkeyed_lists(old, new, path, options, ops)
    } else => ops + [{ op: OP_REPLACE, path: path, value: new, old: old }]
}

// Lists by LCS: a replaced run's pairs diffed within, the rest removed
// or added.
fn diff_unkeyed_lists(old, new, path, options, ops) = {
    let diff = diff_sequences(old, new, { algo: options.algo ?? DEFAULT_ALGORITHM })
    let mut all_ops = ops
    let mut index = 0
    for opcode in diff.ops {
        let old_count = opcode.a1 - opcode.a0
        let new_count = opcode.b1 - opcode.b0
        if opcode.tag == OPCODE_EQUAL => { index = index + old_count }
        else => {
            let pair_count = min(old_count, new_count)
            for offset in 0..pair_count {
                all_ops = diff_values_at(old[opcode.a0 + offset], new[opcode.b0 + offset], path + [index], options, all_ops)
                index = index + 1
            }
            for offset in pair_count..old_count { all_ops = all_ops + [{ op: OP_REMOVE, path: path + [index], value: (), old: old[opcode.a0 + offset] }] }
            for offset in pair_count..new_count {
                all_ops = all_ops + [{ op: OP_ADD, path: path + [index], value: new[opcode.b0 + offset], old: () }]
                index = index + 1
            }
        }
    }
    all_ops
}

// Lists by key: elements matched by their key (in order, by LCS of the
// keys), a matched pair diffed within at the key's path; the rest
// removed or added by index.
fn diff_keyed_lists(old, new, path, field, options, ops) = {
    let key_of = (element) => map_get(element, field)
    let diff = diff_sequences(map(old, key_of), map(new, key_of), { algo: options.algo ?? DEFAULT_ALGORITHM })
    let mut all_ops = ops
    let mut index = 0
    for opcode in diff.ops {
        if opcode.tag == OPCODE_EQUAL => {
            for offset in 0..(opcode.a1 - opcode.a0) {
                all_ops = diff_values_at(old[opcode.a0 + offset], new[opcode.b0 + offset], path + [index], options, all_ops)
                index = index + 1
            }
        } else => {
            for old_index in opcode.a0..opcode.a1 { all_ops = all_ops + [{ op: OP_REMOVE, path: path + [index], value: (), old: old[old_index] }] }
            for new_index in opcode.b0..opcode.b1 {
                all_ops = all_ops + [{ op: OP_ADD, path: path + [index], value: new[new_index], old: () }]
                index = index + 1
            }
        }
    }
    all_ops
}

// ── patches ──────────────────────────────────────────────────────────

// A list's index from a path segment: an Int, a JSON Pointer's digits,
// `"-"` (the end), or a key's value matched against `field` (the last
// element with it; when none has it, the end if `adding`, else -1).
fn list_index_of_segment(elements, segment, field, adding) = {
    if typeof(segment) == "Int" => segment
    else if segment == END_OF_LIST_SEGMENT => len(elements)
    else if typeof(segment) == "String" && field == () && is_ok(str.parse_int(segment)) => unwrap(str.parse_int(segment))
    else if field != () => {
        let mut index = if adding => len(elements) else => -1
        for (i, element) in enumerate(elements) { if map_get(element, field) == segment => { index = i } }
        index
    } else => raise("diff_merge: no element " + show(segment) + " in a list")
}

/// The value at `path` in `value`, or `ABSENT_VALUE`.
share fn get_value_at_path(value, path, options = #{}) = {
    let mut current = value
    let mut path_so_far = []
    for segment in path {
        let kind = value_kind(current)
        if kind == KIND_MAP => {
            if !map_has_key(current, segment) => return ABSENT_VALUE
            current = map_get(current, segment)
        } else if kind == KIND_LIST => {
            let field = if typeof(segment) == "Int" => () else => key_field_of_list(current, path_so_far, options)
            let index = list_index_of_segment(current, segment, field, false)
            if index < 0 || index >= len(current) => return ABSENT_VALUE
            current = current[index]
        } else => return ABSENT_VALUE
        path_so_far = path_so_far + [segment]
    }
    current
}

/// `value` with `new_value` at `path` (`ABSENT_VALUE` removes it); in a
/// list, `insert` true puts it before the element there and not over it.
/// `path_so_far` is the path down to `value`, for `options.key`.
share fn set_value_at_path(value, path, new_value, insert = false, options = #{}, path_so_far = []) = {
    if len(path) == 0 => return new_value
    let segment = path[0]
    let rest = skip(path, 1)
    let is_last_segment = len(rest) == 0
    let kind = value_kind(value)
    if kind == KIND_LIST => {
        let field = if typeof(segment) == "Int" => () else => key_field_of_list(value, path_so_far, options)
        let index = list_index_of_segment(value, segment, field, is_last_segment && new_value != ABSENT_VALUE)
        if is_last_segment => {
            if new_value == ABSENT_VALUE => (if index >= 0 && index < len(value) => col.splice(value, index, 1, []) else => value)
            else if insert || index >= len(value) => col.splice(value, index, 0, [new_value])
            else => col.set(value, index, new_value)
        } else => col.set(value, index, set_value_at_path(value[index], rest, new_value, insert, options, path_so_far + [segment]))
    } else => {
        let fields = if kind == KIND_MAP => value else => #{}
        if is_last_segment => (if new_value == ABSENT_VALUE => map_remove(fields, segment) else => map_set(fields, segment, new_value))
        else => map_set(fields, segment, set_value_at_path(map_get(fields, segment) ?? #{}, rest, new_value, insert, options, path_so_far + [segment]))
    }
}

/// Ops (`diff_values`' or `ops_from_json_patch`'s) applied in order.
share fn apply_values(value, ops, options = #{}) = fold(ops, value, (current, op) =>
    match op.op {
        "remove" => set_value_at_path(current, op.path, ABSENT_VALUE, false, options),
        "add" => set_value_at_path(current, op.path, op.value, true, options),
        "replace" => set_value_at_path(current, op.path, op.value, false, options),
        "move" => set_value_at_path(set_value_at_path(current, op.from, ABSENT_VALUE, false, options), op.path, get_value_at_path(current, op.from, options), true, options),
        "copy" => set_value_at_path(current, op.path, get_value_at_path(current, op.from, options), true, options),
        "test" => if get_value_at_path(current, op.path, options) == op.value => current else => raise("diff_merge: test failed at " + show(op.path)),
        _ => raise("diff_merge: no op " + show(op.op)),
    })

/// Ops turned around: applied to the new value they give the old.
share fn invert_values(ops) = map(col.reverse(ops), (op) =>
    if op.op == OP_ADD => { op: OP_REMOVE, path: op.path, value: (), old: op.value }
    else if op.op == OP_REMOVE => { op: OP_ADD, path: op.path, value: op.old, old: () }
    else => { op: OP_REPLACE, path: op.path, value: op.old, old: op.value })

fn path_to_json_pointer(path) = join(map(path, (segment) =>
    POINTER_SEPARATOR + str.replace(str.replace(to_string(segment), "~", POINTER_TILDE), POINTER_SEPARATOR, POINTER_SLASH)), "")

fn path_from_json_pointer(pointer) =
    if pointer == "" => []
    else => map(skip(str.split(pointer, POINTER_SEPARATOR), 1), (segment) => str.replace(str.replace(segment, POINTER_SLASH, POINTER_SEPARATOR), POINTER_TILDE, "~"))

/// Ops as RFC 6902 JSON Patch: `[#{ op, path, value }]`, paths as JSON
/// Pointers.
share fn ops_to_json_patch(ops) = map(ops, (op) =>
    if op.op == OP_REMOVE => { op: OP_REMOVE, path: path_to_json_pointer(op.path) }
    else => { op: op.op, path: path_to_json_pointer(op.path), value: op.value })

/// JSON Patch ops (maps, or parsed JSON) as ops `apply_values` takes
/// (`add`, `remove`, `replace`, `move`, `copy`, `test`).
share fn ops_from_json_patch(json_patch) = map(json_patch, (op) =>
    { op: op.op, path: path_from_json_pointer(op.path), value: map_get(op, "value"), old: (),
      from: if map_get(op, "from") == () => () else => path_from_json_pointer(op.from) })

// ── merges ───────────────────────────────────────────────────────────

/// Three versions of a value merged against the base: a change on one
/// side is taken; changes on both go to `options.policy`: `"ours"`,
/// `"theirs"`, `"newer"` (by `options.at`: `#{ ours, theirs }` stamps, or
/// a function `(path, side) => stamp`; a tie keeps ours) or a function
/// `(c) => value` of `#{ path, base, ours, theirs }`. Maps merge key by
/// key, keyed lists element by element (`options.key`); anything else
/// changed on both sides is one decision. Answers `#{ value, decisions,
/// conflicts }`; every decision `#{ path, kind, from, taken, kept, why }`
/// (`kind` `"one-side"` or `"conflict"`; `from` the side taken; `kept` the
/// value not taken, `ABSENT_VALUE` for none), so `flip_decision` can turn
/// it.
share fn merge_values(base, ours, theirs, options = #{}) = {
    let (value, decisions) = merge_values_at(base, ours, theirs, [], options)
    { value: value, decisions: decisions, conflicts: len(filter(decisions, (decision) => decision.kind == DECISION_CONFLICT)), opts: options }
}

fn new_decision(path, kind, from, taken, kept, why) = { path: path, kind: kind, from: from, taken: taken, kept: kept, why: why }

// The three versions at `path` merged: `(value, decisions)`.
fn merge_values_at(base, ours, theirs, path, options) = {
    if ours == theirs => return (ours, [])
    if ours == base => return (theirs, [new_decision(path, DECISION_ONE_SIDE, SIDE_THEIRS, theirs, base, WHY_ONE_SIDE)])
    if theirs == base => return (ours, [new_decision(path, DECISION_ONE_SIDE, SIDE_OURS, ours, base, WHY_ONE_SIDE)])
    let ours_kind = value_kind(ours)
    let theirs_kind = value_kind(theirs)
    let base_kind = if base == ABSENT_VALUE => ours_kind else => value_kind(base)
    if ours_kind == KIND_MAP && theirs_kind == KIND_MAP && base_kind == KIND_MAP => {
        let base_fields = if base == ABSENT_VALUE => #{} else => base
        let keys = col.unique(map_keys(ours) + map_keys(theirs) + map_keys(base_fields))
        let mut merged = ours
        let mut decisions = []
        for key in keys {
            let value_or_absent = (fields) => if map_has_key(fields, key) => map_get(fields, key) else => ABSENT_VALUE
            let (value, value_decisions) = merge_values_at(value_or_absent(base_fields), value_or_absent(ours), value_or_absent(theirs), path + [key], options)
            merged = if value == ABSENT_VALUE => map_remove(merged, key) else => map_set(merged, key, value)
            decisions = decisions + value_decisions
        }
        return (merged, decisions)
    }
    if ours_kind == KIND_LIST && theirs_kind == KIND_LIST && base_kind == KIND_LIST => {
        let base_elements = if base == ABSENT_VALUE => [] else => base
        let named_field = key_field_at(path, options)
        // the common case first: the same keys in the same order on all three
        if named_field != () && are_lists_aligned(base_elements, ours, theirs, named_field) => return merge_aligned_lists(base_elements, ours, theirs, path, named_field, options)
        let field = key_field_of_list(ours, path, options)
        if field != () && key_field_of_list(theirs, path, options) != () && key_field_of_list(base_elements, path, options) != () => return merge_keyed_lists(base_elements, ours, theirs, path, field, options)
    }
    // changed on both sides, differently: the policy decides
    let policy = options.policy ?? POLICY_NEWER
    if typeof(policy) != "String" => {
        let value = policy({ path: path, base: base, ours: ours, theirs: theirs })
        return (value, [new_decision(path, DECISION_CONFLICT, SIDE_CUSTOM, value, ours, WHY_POLICY_FUNCTION)])
    }
    let take_theirs = if policy == POLICY_THEIRS => true else if policy == POLICY_OURS => false else => {
        let stamps = options.at ?? #{}
        let ours_stamp = if value_kind(stamps) == KIND_MAP => map_get(stamps, SIDE_OURS) else => stamps(path, SIDE_OURS)
        let theirs_stamp = if value_kind(stamps) == KIND_MAP => map_get(stamps, SIDE_THEIRS) else => stamps(path, SIDE_THEIRS)
        ours_stamp != () && theirs_stamp != () && theirs_stamp > ours_stamp || ours_stamp == () && theirs_stamp != ()
    }
    let why = if policy == POLICY_NEWER => WHY_NEWER else => "both changed; " + policy + " by policy"
    if take_theirs => (theirs, [new_decision(path, DECISION_CONFLICT, SIDE_THEIRS, theirs, ours, why)])
    else => (ours, [new_decision(path, DECISION_CONFLICT, SIDE_OURS, ours, theirs, why)])
}

// Whether three lists hold maps with `field`, the same keys in the same
// order.
fn are_lists_aligned(base, ours, theirs, field) = {
    let count = len(ours)
    if len(theirs) != count || len(base) != count => return false
    for i in 0..count {
        let ours_row = ours[i]
        let theirs_row = theirs[i]
        let base_row = base[i]
        if value_kind(ours_row) != KIND_MAP || value_kind(theirs_row) != KIND_MAP || value_kind(base_row) != KIND_MAP => return false
        if !map_has_key(ours_row, field) || !map_has_key(theirs_row, field) || !map_has_key(base_row, field) => return false
        let row_key = map_get(ours_row, field)
        if row_key != map_get(theirs_row, field) || row_key != map_get(base_row, field) => return false
    }
    true
}

// Aligned keyed lists merged row by row: a row alike on all sides, or
// changed on one, settled without a path or a call (the most rows).
fn merge_aligned_lists(base, ours, theirs, path, field, options) = {
    let mut merged = []
    let mut decisions = []
    for i in 0..len(ours) {
        let ours_row = ours[i]
        let theirs_row = theirs[i]
        let base_row = base[i]
        if ours_row == theirs_row => { merged = merged + [ours_row] }
        else if ours_row == base_row => {
            merged = merged + [theirs_row]
            decisions = decisions + [new_decision(path + [map_get(ours_row, field)], DECISION_ONE_SIDE, SIDE_THEIRS, theirs_row, base_row, WHY_ONE_SIDE)]
        } else if theirs_row == base_row => {
            merged = merged + [ours_row]
            decisions = decisions + [new_decision(path + [map_get(ours_row, field)], DECISION_ONE_SIDE, SIDE_OURS, ours_row, base_row, WHY_ONE_SIDE)]
        } else => {
            let (row, row_decisions) = merge_values_at(base_row, ours_row, theirs_row, path + [map_get(ours_row, field)], options)
            if row != ABSENT_VALUE => { merged = merged + [row] }
            decisions = decisions + row_decisions
        }
    }
    (merged, decisions)
}

// A keyed list merged element by element: ours' order, then the
// elements only theirs added, in theirs' order.
fn merge_keyed_lists(base, ours, theirs, path, field, options) = {
    let base_by_key = elements_by_key(base, field)
    let ours_by_key = elements_by_key(ours, field)
    let theirs_by_key = elements_by_key(theirs, field)
    let mut keys = []
    let mut seen_keys = #{}
    for elements in [ours, theirs, base] {
        for element in elements {
            let key = map_get(element, field)
            if !map_has_key(seen_keys, key) => {
                seen_keys = map_set(seen_keys, key, true)
                keys = keys + [key]
            }
        }
    }
    let mut merged = []
    let mut decisions = []
    for key in keys {
        let (element, element_decisions) = merge_values_at(map_get(base_by_key, key) ?? ABSENT_VALUE, map_get(ours_by_key, key) ?? ABSENT_VALUE, map_get(theirs_by_key, key) ?? ABSENT_VALUE, path + [key], options)
        if element != ABSENT_VALUE => { merged = merged + [element] }
        decisions = decisions + element_decisions
    }
    (merged, decisions)
}

/// A merge with decision `index` turned: the value not taken put at its
/// path instead (a key or a keyed element removed or put back), the
/// decision's sides swapped. Flipping twice gives the merge back.
share fn flip_decision(merge, index) = {
    let decision = merge.decisions[index]
    let options = merge.opts ?? #{}
    let value = set_value_at_path(merge.value, decision.path, decision.kept, false, options)
    let other_side = if decision.from == SIDE_OURS => SIDE_THEIRS else if decision.from == SIDE_THEIRS => SIDE_OURS else => SIDE_CUSTOM
    let flipped = #{ ...decision, "from": other_side, "taken": decision.kept, "kept": decision.taken, "why": WHY_FLIPPED }
    #{ ...merge, "value": value, "decisions": col.set(merge.decisions, index, flipped) }
}

test "maps, records and nested lists diffed with paths, applied and inverted" {
    let a = { name: "x", tags: ["a", "b"], meta: { size: 1, kind: "f" } }
    let b = { name: "y", tags: ["a", "c", "b"], meta: { size: 2, kind: "f" }, new: true }
    let ops = diff_values(a, b)
    assert_eq(map(ops, (o) => (o.op, o.path)), [("replace", ["name"]), ("add", ["tags", 1]), ("replace", ["meta", "size"]), ("add", ["new"])])
    assert_eq(apply_values(a, ops), b)
    assert_eq(apply_values(b, invert_values(ops)), a)
}

test "lists of rows by key: a row's field changed, one removed, one added" {
    let a = [{ id: 1, s: "one" }, { id: 2, s: "two" }, { id: 3, s: "three" }]
    let b = [{ id: 1, s: "ONE" }, { id: 3, s: "three" }, { id: 4, s: "four" }]
    let ops = diff_values(a, b, { key: "id" })
    assert_eq(map(ops, (o) => (o.op, o.path)), [("replace", [0, "s"]), ("remove", [1]), ("add", [2])])
    assert_eq(apply_values(a, ops), b)
    assert_eq(apply_values(b, invert_values(ops)), a)
}

test "JSON Patch out and in" {
    let a = unwrap(json.parse("{\"a/b\": 1, \"l\": [1, 2]}"))
    let b = unwrap(json.parse("{\"a/b\": 2, \"l\": [1, 2, 3]}"))
    let jp = ops_to_json_patch(diff_values(a, b))
    assert_eq(jp, [{ op: "replace", path: "/a~1b", value: 2 }, { op: "add", path: "/l/2", value: 3 }])
    assert_eq(apply_values(a, ops_from_json_patch(jp)), b)
    let moved = apply_values({ x: 1, l: [] }, ops_from_json_patch([{ op: "move", from: "/x", path: "/y" }, { op: "add", path: "/l/-", value: 5 }]))
    assert_eq(moved, { l: [5], y: 1 })
}

test "a value merge: one side's changes taken, both sides' decided, every decision flippable" {
    let base = { title: "t", state: "open", pri: "low" }
    let ours = { title: "T mine", state: "open", pri: "high" }
    let theirs = { title: "t", state: "done", pri: "normal" }
    let m = merge_values(base, ours, theirs, { policy: "newer", at: { ours: 10, theirs: 20 } })
    assert_eq(m.value, { title: "T mine", state: "done", pri: "normal" })
    assert_eq(map(m.decisions, (d) => (d.path, d.kind, d.from)), [(["title"], "one-side", "ours"), (["state"], "one-side", "theirs"), (["pri"], "conflict", "theirs")])
    assert_eq(m.conflicts, 1)
    let f = flip_decision(m, 2)
    assert_eq(f.value.pri, "high")
    assert_eq(flip_decision(f, 2).value, m.value)
    assert_eq(flip_decision(m, 0).value.title, "t")
    assert_eq(merge_values(base, ours, theirs, { policy: "ours" }).value.pri, "high")
    assert_eq(merge_values(base, ours, theirs, { policy: (c) => c.ours + "+" + c.theirs }).value.pri, "high+normal")
}

test "keyed rows merged: an edit each side, an add, a delete; a key removed and flipped back" {
    let base = [{ id: 1, s: "a", n: 0 }, { id: 2, s: "b", n: 0 }]
    let ours = [{ id: 1, s: "A", n: 0 }, { id: 2, s: "b", n: 0 }, { id: 3, s: "c", n: 0 }]
    let theirs = [{ id: 1, s: "a", n: 5 }]
    let m = merge_values(base, ours, theirs, { key: "id" })
    assert_eq(m.value, [{ id: 1, s: "A", n: 5 }, { id: 3, s: "c", n: 0 }])
    let gone = find(range(0, len(m.decisions)), (i) => m.decisions[i].path == [2])
    assert_eq(flip_decision(m, gone).value, [{ id: 1, s: "A", n: 5 }, { id: 3, s: "c", n: 0 }, { id: 2, s: "b", n: 0 }])
}

test "aligned rows take the fast path and agree with the keyed merge" {
    let base = map(range(0, 30), (i) => { id: i, s: "r" + show(i), n: 0 })
    let ours = map(base, (r) => if r.id % 4 == 1 => #{ ...r, "s": "mine" } else => r)
    let theirs = map(base, (r) => if r.id % 3 == 1 => #{ ...r, "n": 7 } else if r.id == 9 => #{ ...r, "s": "theirs" } else => r)
    let opts = { key: "id", policy: "theirs" }
    assert(are_lists_aligned(base, ours, theirs, "id"))
    let fast = merge_values(base, ours, theirs, opts)
    let (v, ds) = merge_keyed_lists(base, ours, theirs, [], "id", opts)
    assert_eq(fast.value, v)
    assert_eq(fast.decisions, ds)
    assert_eq(fast.value[9].s, "theirs")
}
