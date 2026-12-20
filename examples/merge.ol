//! A three-way merge tool, as `git merge-file` is one: OURS is
//! replaced by the merge of BASE's changes in OURS and THEIRS; conflicts
//! are written with Git's markers. `--olang` merges by declaration.
//!
//!     olang examples/merge.ol OURS BASE THEIRS [--olang] [--diff3] [-p]
//!
//! `-p` prints the merge instead of writing OURS. Exit code: the number of
//! conflicts (0 clean), 255 on trouble.

use diff_merge { merge_texts, merge_olang }

let args = skip(os.args(), 1)
let files = filter(args, (a) => !str.starts_with(a, "-"))
if len(files) != 3 => {
    eprintln("usage: olang examples/merge.ol OURS BASE THEIRS [--olang] [--diff3] [-p]")
    os.exit(255)
}
let read = (p) => match fs.read_file(p) { Ok(t) => t, Err(e) => { eprintln(p + ": " + e); os.exit(255) } }
let ours = read(files[0])
let base = read(files[1])
let theirs = read(files[2])
let opts = { style: if contains(args, "--diff3") => "diff3" else => "merge", labels: { ours: files[0], base: files[1], theirs: files[2] } }
let m = if contains(args, "--olang") => merge_olang(base, ours, theirs, opts) else => merge_texts(base, ours, theirs, opts)
if contains(args, "-p") => print(m.text) else => unwrap(fs.write_file(files[0], m.text))
for c in m.conflicts { eprintln("conflict" + (if c.key != () => " in " + c.key else => "")) }
os.exit(min(len(m.conflicts), 254))
