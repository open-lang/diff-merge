//! A profiling target: histogram over 10,000 lines, 1% changed.
use lib.text { diff_lines }
fn source(n) = join(map(range(0, n), (i) =>
    if i % 10 == 0 => "fn f" + show(i) + "(x) = {" else if i % 10 == 9 => "}" else if i % 10 == 5 => ""
    else => "    let v" + show(i % 7) + " = x * " + show(i) + " + " + show(i % 13)), "\n") + "\n"
let a = source(10000)
let b = join(map(enumerate(str.split(a, "\n")), (p) => if p[0] % 100 == 7 => p[1] + " // edited" else => p[1]), "\n")
let algo = if len(os.args()) > 1 => os.args()[1] else => "histogram"
for _i in 0..3 { let _d = diff_lines(a, b, { algo: algo }) }
