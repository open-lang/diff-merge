//! Golden tests against Git on real olang files' history
//! (tests/golden/, made by tools/golden.ol): Git's patches parse and
//! apply both ways; Myers' edit is exactly as long as Git's `--minimal`;
//! our patches apply; histogram's hunks are mostly Git's own; three-way
//! merges find Git's conflicts and, merged cleanly, Git's text (where a
//! conflict starts and ends may differ by a line Git moves in or out).
use lib.text { diff_lines, count_added_and_removed_lines }
use lib.patch { make_patch, format_patch, parse_patch, apply_patch, invert_patch }
use lib.merge3 { merge_texts }

let DIR = "tests/golden"

fn read(dir, name) = unwrap(fs.read_file(fs.join(DIR, dir, name)))

fn dirs(prefix) = sort(filter(unwrap(fs.list_dir(DIR)), (d) => str.starts_with(d, prefix)))

fn patch_size(fp) = fold(fp.hunks, 0, (acc, h) => acc + len(filter(h.lines, (l) => l.k != " ")))

// The hunks' text alone (no headers), for comparing two patches.
// (Git's function names after a hunk's @@ left out.)
fn body(text) = join(map(filter(str.lines(text), (l) => !str.starts_with(l, "diff --git") && !str.starts_with(l, "index ") && !str.starts_with(l, "--- ") && !str.starts_with(l, "+++ ")),
    (l) => if str.starts_with(l, "@@ ") => str.substring(l, 0, 4 + (str.index_of(str.substring(l, 3, str.length(l)), "@@") ?? 0)) else => l), "\n")

test "Git's patches parse, apply and invert" {
    let ps = dirs("p")
    assert(len(ps) >= 20, "the corpus is there")
    for p in ps {
        let old = read(p, "old")
        let new = read(p, "new")
        for name in ["minimal.patch", "histogram.patch"] {
            let fp = parse_patch(read(p, name))[0]
            let r = apply_patch(old, fp)
            assert(r.ok && r.text == new, p + " " + name + ": applies")
            assert_eq(apply_patch(new, invert_patch(fp)).text, old, p + " " + name + ": inverts")
        }
    }
}

test "Myers' edit is as short as Git's --minimal; every algorithm's patch applies" {
    for p in dirs("p") {
        let old = read(p, "old")
        let new = read(p, "new")
        let git = patch_size(parse_patch(read(p, "minimal.patch"))[0])
        let (a, r) = count_added_and_removed_lines(diff_lines(old, new, { algo: "myers", budget_ms: 0 }))
        assert_eq(a + r, git, p + ": Myers' length")
        for algo in ["myers", "patience", "histogram"] {
            let fp = parse_patch(format_patch(make_patch(old, new, { algo: algo })))[0]
            assert_eq(apply_patch(old, fp).text, new, p + " " + algo)
        }
    }
}

test "histogram's hunks against Git's --histogram" {
    let ps = dirs("p")
    let mut alike = 0
    for p in ps {
        let ours = format_patch(make_patch(read(p, "old"), read(p, "new"), { algo: "histogram" }))
        if body(ours) == body(read(p, "histogram.patch")) => { alike = alike + 1 }
    }
    println(`histogram: ${alike} of ${len(ps)} patches as Git writes them`)
    assert(alike * 10 >= len(ps) * 8, "most hunks as Git writes them")
}

test "three-way merges against git merge-file" {
    let ms = dirs("m")
    let mut agree = 0
    for m in ms {
        let r = merge_texts(read(m, "base"), read(m, "ours"), read(m, "theirs"), { labels: { ours: "ours", theirs: "theirs" } })
        let git_n = to_int(str.trim(read(m, "git_conflicts")))
        if git_n == 0 => {
            assert(r.clean, m + ": Git merged it cleanly")
            assert_eq(r.text, read(m, "git"), m + ": as Git merged it")
        }
        if r.text == read(m, "git") => { agree = agree + 1 }
        assert_eq(len(r.conflicts), git_n, m + ": as many conflicts as Git finds")
    }
    println(`merge3: ${agree} of ${len(ms)} merges as git merge-file writes them`)
}
