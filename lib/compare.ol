//! compare: two collections of records compared by key, and two of
//! olang's profiles compared by function: what is new, gone, changed (and
//! how), regressions and wins kept apart from noise.
//!
//!     compare_records_by_key(run_a.cells, run_b.cells, (c) => c.name)   // [#{ key, a, b, change, ops }]
//!     profile_diff(before, after, #{ "cv_pct": 2.0 })                   // #{ rows, regressions, wins, new_hot, tier_changes }

use lib.values { diff_values }

// How a record changed between the two lists.
let CHANGE_SAME = "same"
let CHANGE_CHANGED = "changed"
let CHANGE_ADDED = "added"
let CHANGE_REMOVED = "removed"

// What a record's matching key starts with: its own key (with the key's
// type, so 1 and "1" differ), or its place among the records without one.
let OWN_KEY_PREFIX = "k:"
let PLACE_KEY_PREFIX = "i:"

// A profile row's verdicts and flags.
let VERDICT_REGRESSION = "regression"
let VERDICT_WIN = "win"
let VERDICT_NOISE = "noise"
let VERDICT_NEW = "new"
let VERDICT_GONE = "gone"
let FLAG_TIER = "tier"
let FLAG_HOT = "hot"

// Between a function's name and its file in its identity.
let IDENTITY_SEPARATOR = "\u{0}"

// The name of a function a profile does not name.
let UNKNOWN_FUNCTION_NAME = "?"

// The options' defaults: a bench's run-to-run variation (percent of a
// function's time), the least change that counts (ms), and the share of
// the profile's time (percent) from which a function is hot.
let DEFAULT_VARIATION_PERCENT = 3.0
let DEFAULT_MIN_MS = 0.5
let DEFAULT_HOT_PERCENT = 5.0

// A change in a count of samples is noise within this many standard
// deviations.
let SAMPLING_DEVIATIONS = 2.0

// A percent as a share, and a share as a percent.
let PERCENT = 100.0

/// Two lists of records matched by `key` (a field's name, or a function
/// of a record; a record without one is matched by its place among the
/// others without one): `[#{ key, a, b, change, ops, at }]` in the new
/// list's order, the records only the old list has after; `change`
/// `"same"`, `"changed"`, `"added"` or `"removed"`; `ops` what changed in
/// it (`diff_values`', or `options.compare(old, new)`'s, whose `()` means
/// same).
share fn compare_records_by_key(old_records, new_records, key, options = #{}) = {
    let key_of = if typeof(key) == "String" => (record) => map_get(record, key) else => key
    let matching_keys = (records) => {
        let mut keys = []
        let mut unkeyed_count = 0
        for record in records {
            let own_key = key_of(record)
            if own_key != () => { keys = keys + [OWN_KEY_PREFIX + typeof(own_key) + ":" + show(own_key)] }
            else => { keys = keys + [PLACE_KEY_PREFIX + show(unkeyed_count)]; unkeyed_count = unkeyed_count + 1 }
        }
        keys
    }
    let old_keys = matching_keys(old_records)
    let new_keys = matching_keys(new_records)
    let mut old_index_by_key = #{}
    for (old_index, matching_key) in enumerate(old_keys) {
        if map_get(old_index_by_key, matching_key) == () => { old_index_by_key = map_set(old_index_by_key, matching_key, old_index) }
    }
    let mut is_in_new = #{}
    for matching_key in new_keys { is_in_new = map_set(is_in_new, matching_key, true) }
    let changes_between = options.compare ?? ((old_record, new_record) => { let ops = diff_values(old_record, new_record, options); if len(ops) == 0 => () else => ops })
    let mut rows = []
    for (new_index, new_record) in enumerate(new_records) {
        let old_index = map_get(old_index_by_key, new_keys[new_index])
        let old_record = if old_index == () => () else => old_records[old_index]
        let ops = if old_record == () => () else => changes_between(old_record, new_record)
        let change = if old_record == () => CHANGE_ADDED else if ops == () => CHANGE_SAME else => CHANGE_CHANGED
        rows = rows + [{ key: key_of(new_record), a: old_record, b: new_record, change: change, ops: ops, at: new_index }]
    }
    for (old_index, old_record) in enumerate(old_records) {
        if map_get(is_in_new, old_keys[old_index]) == () => {
            rows = rows + [{ key: key_of(old_record), a: old_record, b: (), change: CHANGE_REMOVED, ops: (), at: len(new_records) + old_index }]
        }
    }
    rows
}

// ── profiles ─────────────────────────────────────────────────────────

// A profile's functions by identity (name and file): `#{ id: row }`, each
// row `#{ name, file, line, self_ms, total_ms, self, tier, alloc }`.
fn profile_functions_by_identity(profile) = {
    let frames = profile.frames ?? []
    let mut functions = #{}
    for function in profile.functions ?? [] {
        let frame = if function.frame != () && function.frame < len(frames) => frames[function.frame] else => #{}
        let name = frame.name ?? (function.name ?? UNKNOWN_FUNCTION_NAME)
        let file = frame.file ?? (function.file ?? "")
        let identity = name + IDENTITY_SEPARATOR + show(file)
        functions = map_set(functions, identity, { name: name, file: file, line: frame.line ?? function.line,
            self_ms: to_float(function.self_ms ?? 0.0), total_ms: to_float(function.total_ms ?? 0.0),
            self: function.self ?? 0, tier: function.tier ?? "", alloc: function.alloc ?? (function.alloc_b ?? ()) })
    }
    functions
}

/// Two of olang's profiles (`olang profile`'s JSON: `functions` and
/// `frames`) compared by function: `#{ rows, regressions, wins, new_hot,
/// tier_changes, total_a_ms, total_b_ms }`. Each row `#{ name, file,
/// line, self_a_ms, self_b_ms, d_self_ms, d_pct, d_alloc_b, tier_a,
/// tier_b, verdict, flags }`, sorted by how much its time moved; `verdict`
/// `"regression"`, `"win"`, `"noise"`, `"new"` or `"gone"`. A change is
/// noise unless it passes both the run-to-run noise (`options.cv_pct`, a
/// bench's coefficient of variation, 3 by default, as a share of the
/// function's time) and the sampling noise (two standard deviations of a
/// count of samples), and `options.min_ms` (0.5). `flags`: `"tier"` (its
/// tier changed), `"hot"` (new or newly at least `options.hot_pct`, 5, of
/// the profile's time).
share fn profile_diff(before, after, options = #{}) = {
    let functions_before = profile_functions_by_identity(before)
    let functions_after = profile_functions_by_identity(after)
    let variation = to_float(options.cv_pct ?? DEFAULT_VARIATION_PERCENT) / PERCENT
    let min_ms = to_float(options.min_ms ?? DEFAULT_MIN_MS)
    let hot_share = to_float(options.hot_pct ?? DEFAULT_HOT_PERCENT) / PERCENT
    let sample_ms_before = to_float(before.ms_per_sample ?? 1.0)
    let sample_ms_after = to_float(after.ms_per_sample ?? 1.0)
    let total_self_ms = (functions) => fold(map_values(functions), 0.0, (total, function) => total + function.self_ms)
    let total_before = total_self_ms(functions_before)
    let total_after = total_self_ms(functions_after)
    let identities = col.unique(map_keys(functions_after) + map_keys(functions_before))
    let mut rows = []
    for identity in identities {
        let function_before = map_get(functions_before, identity)
        let function_after = map_get(functions_after, identity)
        let self_before = if function_before == () => 0.0 else => function_before.self_ms
        let self_after = if function_after == () => 0.0 else => function_after.self_ms
        let self_change = self_after - self_before
        // sampling noise: a count of n samples varies by about sqrt(n)
        let samples_before = if function_before == () => 0 else => function_before.self
        let samples_after = if function_after == () => 0 else => function_after.self
        let sampling_noise = SAMPLING_DEVIATIONS * math.sqrt(to_float(samples_before) * sample_ms_before * sample_ms_before + to_float(samples_after) * sample_ms_after * sample_ms_after)
        let noise = max(max(variation * max(self_before, self_after), sampling_noise), min_ms)
        let verdict = if function_before == () => VERDICT_NEW else if function_after == () => VERDICT_GONE
            else if math.abs(self_change) <= noise => VERDICT_NOISE else if self_change > 0.0 => VERDICT_REGRESSION else => VERDICT_WIN
        let tier_before = if function_before == () => "" else => function_before.tier
        let tier_after = if function_after == () => "" else => function_after.tier
        let share_after = if total_after > 0.0 => self_after / total_after else => 0.0
        let share_before = if total_before > 0.0 => self_before / total_before else => 0.0
        let mut flags = []
        if function_before != () && function_after != () && tier_before != tier_after => { flags = flags + [FLAG_TIER] }
        if share_after >= hot_share && (function_before == () || share_before < hot_share) => { flags = flags + [FLAG_HOT] }
        let function = function_after ?? function_before
        let both_count_allocation = function_before != () && function_after != () && function_before.alloc != () && function_after.alloc != ()
        let allocation_change = if both_count_allocation => function_after.alloc - function_before.alloc else => ()
        rows = rows + [{ name: function.name, file: function.file, line: function.line, self_a_ms: self_before, self_b_ms: self_after, d_self_ms: self_change,
            d_pct: if self_before > 0.0 => self_change / self_before * PERCENT else => (), d_alloc_b: allocation_change,
            tier_a: tier_before, tier_b: tier_after, verdict: verdict, flags: flags }]
    }
    let sorted_rows = col.sort_by(rows, (row) => 0.0 - math.abs(row.d_self_ms))
    { rows: sorted_rows,
       regressions: filter(sorted_rows, (row) => row.verdict == VERDICT_REGRESSION || (row.verdict == VERDICT_NEW && contains(row.flags, FLAG_HOT))),
       wins: filter(sorted_rows, (row) => row.verdict == VERDICT_WIN),
       new_hot: filter(sorted_rows, (row) => contains(row.flags, FLAG_HOT)),
       tier_changes: filter(sorted_rows, (row) => contains(row.flags, FLAG_TIER)),
       total_a_ms: total_before, total_b_ms: total_after }
}

test "records compared by key: changed, added, removed, unnamed by place" {
    let a = [{ name: "load", v: 1 }, { name: (), v: 2 }, { name: "gone", v: 3 }]
    let b = [{ name: (), v: 2 }, { name: "load", v: 5 }, { name: "new", v: 0 }]
    let r = compare_records_by_key(a, b, "name")
    assert_eq(map(r, (x) => (show(x.key), x.change)), [("()", "same"), ("load", "changed"), ("new", "added"), ("gone", "removed")])
    assert_eq(r[1].ops, [{ op: "replace", path: ["v"], value: 5, old: 1 }])
}

fn profile_of(fns) = { ms_per_sample: 1.0, frames: map(fns, (f) => { name: f[0], file: "m.ol", line: 1 }),
    functions: map(enumerate(fns), (p) => { frame: p[0], self: to_int(p[1][1]), self_ms: p[1][1], total_ms: p[1][1], tier: p[1][2] }) }

test "profiles compared: a regression, a win, noise, a new hot spot, a tier change" {
    let a = profile_of([("parse", 400.0, "native"), ("render", 300.0, "bytecode"), ("tiny", 10.0, "bytecode"), ("old", 50.0, "bytecode")])
    let b = profile_of([("parse", 402.0, "native"), ("render", 150.0, "native"), ("tiny", 30.0, "bytecode"), ("fresh", 200.0, "bytecode")])
    let d = profile_diff(a, b)
    let v = (n) => find(d.rows, (r) => r.name == n)
    assert_eq(v("parse").verdict, "noise")
    assert_eq(v("render").verdict, "win")
    assert_eq(v("render").flags, ["tier"])
    assert_eq(v("tiny").verdict, "regression")
    assert_eq((v("fresh").verdict, v("fresh").flags), ("new", ["hot"]))
    assert_eq(v("old").verdict, "gone")
    assert_eq(map(d.regressions, (r) => r.name), ["fresh", "tiny"])
    assert_eq(first(d.rows).name, "fresh")
}
