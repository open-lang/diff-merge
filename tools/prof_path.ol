//! A profiling target: the 100,000-line pathological pair under a 200 ms budget.
use lib.text { diff_lines }
let n = 100000
let pa = join(map(range(0, n), (i) => "a" + show(i)), "\n")
let pb = join(map(range(0, n), (i) => if i % 101 == 0 => "a" + show(n - i) else => "b" + show(i)), "\n")
let algo = if len(os.args()) > 1 => os.args()[1] else => "myers"
for _i in 0..2 {
    let t0 = time.monotonic()
    let _d = diff_lines(pa, pb, { algo: algo, budget_ms: 200 })
    eprintln(str.fixed(time.monotonic() - t0, 1))
}
