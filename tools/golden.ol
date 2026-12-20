//! Re-make tests/golden/ from the history of Git repositories that hold
//! olang files (read only: `git log`, `git show`, `git diff` and
//! `git merge-file -p`, which writes nothing to a repository).
//!
//!     olang tools/golden.ol <repository> [<repository> ...]
//!
//! The set here came from the repositories of olang, ohmen, heddle and
//! loom. A pair is an .ol file before and after a commit, with Git's
//! patches: `--minimal`, and `--histogram` without the indent heuristic
//! (it moves a hunk's edges for looks). A triple is a file at three
//! commits (base the middle, ours the oldest, theirs the newest: a
//! revert against a later change) with `git merge-file`'s answer. Files
//! this olang does not parse are passed over.

let REPOSITORIES = drop(os.args(), 1)
let GOLDEN_FOLDER = "tests/golden"
let PAIRS_WANTED = 32
let TRIPLES_WANTED = 8
let LARGEST_PAIR_FILE = 24000
let LARGEST_TRIPLE_FILE = 40000

// How many cases one repository gives, so that each of them has some.
fn share_of(wanted) = wanted / len(REPOSITORIES) + 1

fn fits(text, largest) = text != () && str.length(text) < largest && is_ok(meta.parse(text))

fn git(repo, args) = {
    let r = unwrap(os.exec(["git", "-c", "core.quotepath=off"] + args, { cwd: repo, timeout_ms: 20000 }))
    if r.code == 0 => r.stdout else => ()
}

fn show_at(repo, rev, path) = git(repo, ["show", rev + ":" + path])

fn write(dir, name, text) = unwrap(fs.write_file(fs.join(dir, name), text))

fn pairs(want) = {
    let mut made = 0
    for repo in REPOSITORIES {
        if made >= want => break
        let log = git(repo, ["log", "--format=%H", "-n", "400", "--no-merges"]) ?? ""
        let mut per_repo = 0
        for c in str.lines(log) {
            if made >= want || per_repo >= share_of(want) => break
            let files = filter(str.lines(git(repo, ["diff-tree", "--no-commit-id", "-r", "--diff-filter=M", "--name-only", c]) ?? ""), (f) => str.ends_with(f, ".ol"))
            let f = first(files)
            if f != () => {
                let old = show_at(repo, c + "^", f)
                let new = show_at(repo, c, f)
                if fits(old, LARGEST_PAIR_FILE) && fits(new, LARGEST_PAIR_FILE) && old != new => {
                    let dir = fs.join(GOLDEN_FOLDER, "p" + str.pad_start(show(made), 3, "0"))
                    unwrap(fs.create_dir_all(dir))
                    write(dir, "old", old)
                    write(dir, "new", new)
                    write(dir, "minimal.patch", git(repo, ["diff", "--no-ext-diff", "--no-color", "--minimal", "-U3", c + "^", c, "--", f]) ?? "")
                    write(dir, "histogram.patch", git(repo, ["diff", "--no-ext-diff", "--no-color", "--histogram", "--no-indent-heuristic", "-U3", c + "^", c, "--", f]) ?? "")
                    write(dir, "source", fs.basename(repo) + " " + c + " " + f + "\n")
                    made = made + 1
                    per_repo = per_repo + 1
                }
            }
        }
    }
    made
}

fn triples(want) = {
    let mut made = 0
    for repo in REPOSITORIES {
        if made >= want => break
        // files changed most often: three of their versions
        let names = str.lines(git(repo, ["log", "--format=", "--name-only", "-n", "300", "--no-merges", "--", "*.ol"]) ?? "")
        let counts = col.frequencies(names)
        let busy = take(col.sort_by(filter(map_keys(counts), (k) => k != "" && counts[k] >= 6), (k) => 0 - counts[k]), share_of(want))
        for f in busy {
            if made >= want => break
            let revs = str.lines(git(repo, ["log", "--format=%H", "-n", "9", "--no-merges", "--", f]) ?? "")
            if len(revs) >= 9 => {
                let ours = show_at(repo, revs[8], f)
                let base = show_at(repo, revs[4], f)
                let theirs = show_at(repo, revs[0], f)
                if fits(ours, LARGEST_TRIPLE_FILE) && fits(base, LARGEST_TRIPLE_FILE) && fits(theirs, LARGEST_TRIPLE_FILE) => {
                    let dir = fs.join(GOLDEN_FOLDER, "m" + str.pad_start(show(made), 3, "0"))
                    unwrap(fs.create_dir_all(dir))
                    write(dir, "base", base)
                    write(dir, "ours", ours)
                    write(dir, "theirs", theirs)
                    let r = unwrap(os.exec(["git", "merge-file", "-p", "ours", "base", "theirs"], { cwd: dir }))
                    write(dir, "git", r.stdout)
                    write(dir, "git_conflicts", show(r.code) + "\n")
                    write(dir, "source", fs.basename(repo) + " " + f + " " + revs[8] + " " + revs[4] + " " + revs[0] + "\n")
                    made = made + 1
                }
            }
        }
    }
    made
}

if len(REPOSITORIES) == 0 => {
    println("usage: olang tools/golden.ol <repository> [<repository> ...]")
    os.exit(2)
}
if fs.exists(GOLDEN_FOLDER) => { unwrap(fs.remove_dir_all(GOLDEN_FOLDER)) }
unwrap(fs.create_dir_all(GOLDEN_FOLDER))
println(`pairs: ${pairs(PAIRS_WANTED)}, triples: ${triples(TRIPLES_WANTED)}`)
