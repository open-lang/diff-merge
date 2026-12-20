//! Each case's median over a few runs against its budget. Reports only:
//! a budget missed does not fail.
//!
//!     olang tools/bench.ol            # every case
//!     olang tools/bench.ol text       # the cases whose name has "text"

use lib.text { diff_lines }
use lib.intraline { intraline_changes }
use lib.merge3 { merge_texts }
use lib.values { merge_values }
use lib.structural { diff_olang, merge_olang }
use lib.moves { moved_blocks }

fn median(xs) = sort(xs)[len(xs) / 2]

fn timed(runs, f) = {
    let mut ts = []
    for _r in 0..runs {
        let t0 = time.monotonic()
        let _v = f()
        ts = ts + [time.monotonic() - t0]
    }
    median(ts)
}

// A file of `n` lines like source code: indented, braces, repeats.
fn source(n) = join(map(range(0, n), (i) =>
    if i % 10 == 0 => "fn f" + show(i) + "(x) = {"
    else if i % 10 == 9 => "}"
    else if i % 10 == 5 => ""
    else => "    let v" + show(i % 7) + " = x * " + show(i) + " + " + show(i % 13)), "\n") + "\n"

// `text` with every `every`-th line changed.
fn changed(text, every) = join(map(enumerate(str.split(text, "\n")), (p) => if p[0] % every == 7 => p[1] + " // edited" else => p[1]), "\n")

fn report(name, ms, budget) = println(str.pad_end(name, 52, " ") + str.pad_start(str.fixed(ms, 2), 9, " ") + " ms   budget " + str.pad_start(show(budget), 4, " ") + " ms   " + (if ms <= to_float(budget) => "ok" else => "over"))

let only = if len(os.args()) > 1 => os.args()[1] else => ""
let want = (name) => only == "" || str.contains(name, only)

let a10 = source(10000)
let b10 = changed(a10, 100)
for algo in ["histogram", "myers", "patience"] {
    let name = "text: 10,000 lines, 1% changed, " + algo
    if want(name) => report(name, timed(5, () => diff_lines(a10, b10, { algo: algo })), 20)
}

let n = 100000
let pa = join(map(range(0, n), (i) => "a" + show(i)), "\n")
let pb = join(map(range(0, n), (i) => if i % 101 == 0 => "a" + show(n - i) else => "b" + show(i)), "\n")
for algo in ["myers", "histogram"] {
    let name = "text: 100,000-line pathological pair, " + algo
    if want(name) => report(name, timed(3, () => diff_lines(pa, pb, { algo: algo, budget_ms: 200 })), 200)
}

let la = "    let total = fold(rows, 0, (acc, r) => acc + r.amount * rate) // the sum"
let lb = "    let total = fold(rows, 0.0, (acc, row) => acc + row.amount * rate)  // the sum, as a Float"
for mode in ["word", "char"] {
    let name = "intraline: a typical changed line, by " + mode
    if want(name) => report(name, timed(50, () => intraline_changes(la, lb, { mode: mode })), 1)
}

let base = a10
let ours = changed(base, 100)
let theirs = join(map(enumerate(str.split(base, "\n")), (p) => if p[0] % 100 == 57 => "// theirs " + p[1] else => p[1]), "\n")
let mname = "merge: three-way text, 10,000 lines"
if want(mname) => report(mname, timed(5, () => merge_texts(base, ours, theirs)), 40)

let rows_ = map(range(0, 10000), (i) => { id: i, title: "issue " + show(i), state: "open", n: i % 17 })
let rows_o = map(rows_, (r) => if r.id % 50 == 3 => #{ ...r, "state": "done" } else => r)
let rows_t = map(rows_, (r) => if r.id % 70 == 5 => #{ ...r, "title": r.title + "!" } else => r)
let vname = "merge: values, 10,000 rows by key"
if want(vname) => report(vname, timed(5, () => merge_values(rows_, rows_o, rows_t, { key: "id" })), 30)

// olang of `n` functions, ten lines each
fn olang_src(n, tag) = join(map(range(0, n), (i) =>
    "/// f" + show(i) + "'s doc\nfn f" + show(i) + "(x, y) = {\n    let a = x * " + show(i) + "\n    let b = y + a\n" +
    (if i % 37 == 5 => "    let c = b * 2 // " + tag + "\n" else => "    let c = b * 2\n") +
    "    if c > 10 => c - 1 else => c + 1\n}\n\n"), "")
let oa = olang_src(200, "old")
let ob0 = olang_src(200, "new")
// a function moved, one renamed
let ob = str.replace(ob0, "fn f7(", "fn f7_renamed(")
let sname = "structural: two 2,000-line olang files"
if want(sname) => report(sname, timed(5, () => diff_olang(oa, ob)), 100)
let smname = "structural: three-way merge, 2,000 lines"
if want(smname) => report(smname, timed(5, () => merge_olang(oa, ob, str.replace(oa, "fn f100(", "fn f100b("))), 100)
let mvname = "moves: 10,000 lines, a block moved"
let a_mv = a10
let blk = join(take(skip(str.split(a10, "\n"), 500), 40), "\n") + "\n"
let b_mv = str.replace(a10, blk, "") + blk
if want(mvname) => report(mvname, timed(5, () => moved_blocks(diff_lines(a_mv, b_mv))), 40)
