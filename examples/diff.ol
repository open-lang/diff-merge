//! A tiny `diff`: two files compared, unified output (Git's form), or by
//! declaration for olang.
//!
//!     olang examples/diff.ol OLD NEW [--algo histogram|myers|patience] [-U N] [--ignore all|change|eol] [--olang] [--words]
//!
//! Exit code 0 when they are the same, 1 when they differ, 2 on trouble.

use diff_merge { diff_lines, make_patch, format_patch, diff_olang, diff_hunks, intraline_changes, has_no_changes }

fn flag(args, name, default) = {
    let at = col.index_of(args, name)
    if at == () || at + 1 >= len(args) => default else => args[at + 1]
}

// a path as a patch names it: no leading slash (Git writes a/tmp/x)
fn rel(p) = if str.starts_with(p, "/") => rel(str.substring(p, 1, str.length(p))) else => p

let args = skip(os.args(), 1)
let files = filter(args, (a) => !str.starts_with(a, "-") && !contains(map(filter(range(0, len(args)), (i) => i > 0 && str.starts_with(args[i - 1], "-") && args[i - 1] != "--olang" && args[i - 1] != "--words"), (i) => args[i]), a))
if len(files) < 2 => {
    eprintln("usage: olang examples/diff.ol OLD NEW [--algo A] [-U N] [--ignore W] [--olang] [--words]")
    os.exit(2)
}
let read = (p) => match fs.read_file(p) { Ok(t) => t, Err(e) => { eprintln(p + ": " + e); os.exit(2) } }
let old = read(files[0])
let new = read(files[1])
let opts = { algo: flag(args, "--algo", "histogram"), ignore: flag(args, "--ignore", "none"), context: to_int(flag(args, "-U", "3")), old: rel(files[0]), new: rel(files[1]) }
if contains(args, "--olang") => {
    let s = diff_olang(old, new, opts)
    for l in s.summary { println(l) }
    os.exit(if len(s.changes) == 0 && s.structural => 0 else => 1)
}
let d = diff_lines(old, new, opts)
if has_no_changes(d) => os.exit(0)
if contains(args, "--words") => {
    // each changed line with its changed words in [-…-] and {+…+}
    for h in diff_hunks(d, opts.context) {
        for l in h.lines {
            if l.k == " " => println("  " + l.text)
        }
        let dels = filter(h.lines, (l) => l.k == "-")
        let adds = filter(h.lines, (l) => l.k == "+")
        for i in 0..max(len(dels), len(adds)) {
            let a = if i < len(dels) => dels[i].text else => ""
            let b = if i < len(adds) => adds[i].text else => ""
            if a == "" && b == "" => continue
            if a == "" => { println("+ " + b); continue }
            if b == "" => { println("- " + a); continue }
            let r = intraline_changes(a, b)
            println("~ " + join(map(r.a_parts, (p) => if p.changed => "[-" + p.text + "-]" else => p.text), "") + "  →  " + join(map(r.b_parts, (p) => if p.changed => "{+" + p.text + "+}" else => p.text), ""))
        }
    }
} else => { print(format_patch(make_patch(old, new, opts))) }
os.exit(1)
