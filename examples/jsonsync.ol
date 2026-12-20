//! A JSON sync: two copies of a JSON document edited apart, merged
//! against the copy both started from, field by field. Rows in arrays
//! are matched by `--key` (id). Every decision is printed, and the newer
//! side (`--at OURS_STAMP THEIRS_STAMP`) or `--policy` settles the
//! fields both changed.
//!
//!     olang examples/jsonsync.ol BASE OURS THEIRS [--key id] [--policy newer|ours|theirs] [--at 10 20] [-o OUT]

use diff_merge { merge_values, diff_values, ops_to_json_patch }

fn flag(args, name, default) = {
    let at = col.index_of(args, name)
    if at == () || at + 1 >= len(args) => default else => args[at + 1]
}

let args = skip(os.args(), 1)
let files = take(args, 3)
if len(files) < 3 => {
    eprintln("usage: olang examples/jsonsync.ol BASE OURS THEIRS [--key id] [--policy P] [--at A B] [-o OUT]")
    os.exit(2)
}
let load = (p) => match fs.read_file(p) {
    Ok(t) => match json.parse(t) { Ok(v) => v, Err(e) => { eprintln(p + ": " + e); os.exit(2) } },
    Err(e) => { eprintln(p + ": " + e); os.exit(2) }
}
let base = load(files[0])
let ours = load(files[1])
let theirs = load(files[2])
let at_i = col.index_of(args, "--at")
let at = if at_i == () || at_i + 2 >= len(args) => #{} else => { ours: to_int(args[at_i + 1]), theirs: to_int(args[at_i + 2]) }
let m = merge_values(base, ours, theirs, { key: flag(args, "--key", "id"), policy: flag(args, "--policy", "newer"), at: at })
for d in m.decisions {
    println(join(map(d.path, (s) => to_string(s)), "/") + ": " + d.from + (if d.kind == "conflict" => " (" + d.why + ")" else => ""))
}
let out = unwrap(json.stringify(m.value))
let dest = flag(args, "-o", ())
if dest == () => println(out) else => unwrap(fs.write_file(dest, out))
eprintln(show(len(ops_to_json_patch(diff_values(ours, m.value, { key: "id" })))) + " change(s) to ours")
