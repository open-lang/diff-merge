//! Fuzzing: random bytes, control characters, huge lines and
//! pathological pairs never crash anything, and a diff stays inside its
//! time budget (with room for the linear work around it).
use lib.text { diff_lines, diff_hunks, side_by_side_rows }
use lib.intraline { intraline_changes }
use lib.patch { make_patch, format_patch, parse_patch, apply_patch }
use lib.merge3 { merge_texts }

let ALPHABET = ["a", "b", "\n", "\r\n", "\t", " ", "\u{0}", "\u{7f}", "é", "e\u{301}", "🇯🇵", "\\", "-", "+", "@@ ", "--- ", "\\ No newline"]

fn noise(n) = join(map(range(0, n), (_i) => random.choice(ALPHABET)), "")

test "random texts through every function: nothing raises, patches round-trip" {
    random.seed(21)
    for case in 0..150 {
        let a = noise(random.randint(0, 60))
        let b = if random.randbool() => noise(random.randint(0, 60)) else => a + noise(random.randint(0, 5))
        let opts = { algo: random.choice(["myers", "patience", "histogram"]), ignore: random.choice(["none", "all", "change", "eol"]), crlf: random.randbool() }
        let d = diff_lines(a, b, opts)
        let _h = diff_hunks(d, random.randint(0, 3))
        let _r = side_by_side_rows(d, random.randint(-1, 2))
        let _i = intraline_changes(a, b, { mode: random.choice(["word", "char"]) })
        let fp = make_patch(a, b)
        let back = parse_patch(format_patch(fp))
        if len(back) > 0 => { assert_eq(apply_patch(a, back[0]).text, b, `case ${case}`) }
        let _m = merge_texts(a, b, noise(random.randint(0, 40)))
        // a random text read as a patch never raises either
        let _p = parse_patch(noise(random.randint(0, 200)))
    }
}

test "huge lines and many empty lines" {
    let long = str.repeat("x", 200000)
    let d = diff_lines(long + "\n", long + "y\n")
    assert_eq(len(diff_hunks(d)), 1)
    let r = intraline_changes(long, long + "y", { mode: "char" })
    assert(len(r.b) >= 1)
    let blanks = str.repeat("\n", 5000)
    assert_eq(len(diff_hunks(diff_lines(blanks, blanks + "z\n"))), 1)
}

test "a pathological pair stays inside the time budget" {
    // 20,000 lines with nothing in common but a sprinkling: Myers' worst case
    let n = 20000
    let a = join(map(range(0, n), (i) => "a" + show(i)), "\n")
    let b = join(map(range(0, n), (i) => if i % 97 == 0 => "a" + show(n - i) else => "b" + show(i)), "\n")
    for algo in ["myers", "patience", "histogram"] {
        let t0 = time.monotonic_ms()
        let d = diff_lines(a, b, { algo: algo, budget_ms: 50 })
        let ms = time.monotonic_ms() - t0
        // the budget bounds the search; reading, interning and opcodes are linear on top
        assert(ms < 1500, `${algo}: ${ms} ms`)
        let applied = apply_patch(a, make_patch(a, b, { algo: algo, budget_ms: 50 }))
        assert(applied.ok && applied.text == b, algo + ": still a correct edit")
        let _ = d
    }
}

use lib.structural { diff_olang, merge_olang }
use lib.moves { moved_blocks, mark_moves }
use lib.values { diff_values, apply_values, merge_values, flip_decision }
use lib.compare { compare_records_by_key }

// olang-ish text: declarations, half-finished ones, noise.
fn olangish(n) = {
    let parts = ["fn f(x) = x + 1\n", "fn g() = {\n    let a = 1\n    a\n}\n", "let K = 3\n", "\n", "// note\n", "fn (\n", "test \"t\" { assert(true) }\n", "}\n", "use lib.x { y }\n", "fn h(a, b) = a * b\n"]
    join(map(range(0, n), (_i) => random.choice(parts)), "")
}

test "structural diff and merge over random olang, parsed or not: nothing raises, unchanged sides hold" {
    random.seed(31)
    for case in 0..80 {
        let b = olangish(random.randint(0, 8))
        let o = olangish(random.randint(0, 8))
        let t = if random.randbool() => olangish(random.randint(0, 8)) else => b
        let d = diff_olang(b, o)
        assert(len(d.summary) >= 0)
        let m = merge_olang(b, o, t)
        if t == b => { assert_eq(m.text, o, `case ${case}: theirs unchanged`) }
        assert_eq(merge_olang(b, b, o).text, o, `case ${case}: ours unchanged`)
        let dl = diff_lines(b, o)
        let _mv = mark_moves(side_by_side_rows(dl), moved_blocks(dl, { min_lines: 1 }))
    }
}

test "value merges and flips over random values: nothing raises, a flip twice is the merge" {
    random.seed(32)
    let atoms = [1, 2, "a", "b", true, (), [1], { x: 1 }]
    let gen = (d) => if d <= 0 || random.randint(0, 2) == 0 => random.choice(atoms) else => {
        let mut m = #{}
        for _i in 0..random.randint(0, 3) { m = map_set(m, random.choice(["p", "q", "r"]), random.choice(atoms)) }
        m
    }
    for case in 0..150 {
        let b = gen(2)
        let o = if random.randbool() => gen(2) else => b
        let t = gen(2)
        let pol = random.choice(["ours", "theirs", "newer"])
        let m = merge_values(b, o, t, { policy: pol, at: { ours: random.randint(0, 3), theirs: random.randint(0, 3) } })
        for i in 0..len(m.decisions) {
            assert_eq(flip_decision(flip_decision(m, i), i).value, m.value, `case ${case} decision ${i}`)
        }
        let _c = compare_records_by_key([b, o], [t, b], (x) => if (typeof(x) == "Map" || typeof(x) == "Object") => map_get(x, "p") else => ())
    }
}
