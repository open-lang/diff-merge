//! A profiling target: a three-way text merge of 10,000 lines and a value merge of 10,000 rows.
use lib.merge3 { merge_texts }
use lib.values { merge_values }
let base = join(map(range(0, 10000), (i) => if i % 10 == 9 => "}" else => "    let v = x * " + show(i)), "\n")
let ours = join(map(enumerate(str.split(base, "\n")), (p) => if p[0] % 100 == 7 => p[1] + " // ours" else => p[1]), "\n")
let theirs = join(map(enumerate(str.split(base, "\n")), (p) => if p[0] % 100 == 57 => "// theirs " + p[1] else => p[1]), "\n")
let rows_ = map(range(0, 10000), (i) => { id: i, title: "issue " + show(i), state: "open", n: i % 17 })
let rows_o = map(rows_, (r) => if r.id % 50 == 3 => #{ ...r, "state": "done" } else => r)
let rows_t = map(rows_, (r) => if r.id % 70 == 5 => #{ ...r, "title": r.title + "!" } else => r)
let what = if len(os.args()) > 1 => os.args()[1] else => "text"
for _i in 0..4 {
    if what == "text" => { let _m = merge_texts(base, ours, theirs) } else => { let _v = merge_values(rows_, rows_o, rows_t, { key: "id" }) }
}
