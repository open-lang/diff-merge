//! The structural diff and merge against Git on real olang files'
//! history (tests/golden/): the
//! structural diff names no change Git does not see and sees most of
//! Git's hunks; the structural merge is clean wherever git merge-file is,
//! gives olang that parses, and finds no more conflicts than Git; and the
//! merge's properties over random edits of real files.
use lib.structural { diff_olang, merge_olang, olang_declarations }
use lib.patch { parse_patch }

let DIR = "tests/golden"

fn read(dir, name) = unwrap(fs.read_file(fs.join(DIR, dir, name)))

fn dirs(prefix) = sort(filter(unwrap(fs.list_dir(DIR)), (d) => str.starts_with(d, prefix)))

// Git's hunks as 0-based new-side line ranges with a change in them.
fn git_ranges(patch) = flatten(map(parse_patch(patch), (fp) => map(fp.hunks, (h) => (h.ns - 1, h.ns - 1 + max(h.nc, 1)))))

fn overlaps(r, s) = r[0] < s[1] && s[0] < r[1]

test "the structural diff against Git's hunks" {
    let mut seen = 0
    let mut hunks_ = 0
    for p in dirs("p") {
        let old = read(p, "old")
        let new = read(p, "new")
        let s = diff_olang(old, new)
        assert(s.structural, p + ": both parse")
        let gr = git_ranges(read(p, "minimal.patch"))
        // no change Git does not see (a move is lines Git sees too)
        for c in s.changes {
            let r = c.b_lines ?? (c.a_lines ?? (0, 0))
            let mine = c.b_lines
            if mine != () => { assert(any(gr, (g) => overlaps(g, mine)), p + ": " + c.label + " " + c.change + " without a Git hunk") }
            let _ = r
        }
        // most of Git's hunks fall in a declaration said changed (the
        // rest: comments, blank lines, formatting, the header)
        let spans = filter(map(s.changes, (c) => c.b_lines), (x) => x != ())
        for g in gr {
            hunks_ = hunks_ + 1
            if any(spans, (x) => overlaps(g, x)) => { seen = seen + 1 }
        }
    }
    println(`structural: ${seen} of ${hunks_} Git hunks in a declaration said changed`)
    assert(seen * 10 >= hunks_ * 7)
}

// The lines between conflict markers.
fn conflict_lines(text) = {
    let mut n = 0
    let mut inside = false
    for l in str.split(text, "\n") {
        if str.starts_with(l, "<<<<<<< ") => { inside = true }
        else if str.starts_with(l, ">>>>>>> ") => { inside = false }
        else if inside && l != "=======" => { n = n + 1 }
    }
    n
}

test "the structural merge against git merge-file" {
    for m in dirs("m") {
        let r = merge_olang(read(m, "base"), read(m, "ours"), read(m, "theirs"))
        let git_n = to_int(str.trim(read(m, "git_conflicts")))
        assert(r.structural, m + ": all three parse")
        if git_n == 0 => {
            assert(r.clean, m + ": Git merged it cleanly")
            assert(is_ok(meta.parse(r.text)), m + ": the merge parses")
        }
        // Git joins neighbouring conflicts and counts one; compare the lines in conflict
        let mine = conflict_lines(r.text)
        let gits = conflict_lines(read(m, "git"))
        println(`${m}: ${mine} lines in conflict against Git's ${gits}`)
        assert(mine <= gits, m + `: ${mine} lines in conflict against Git's ${gits}`)
        if r.clean => { assert(is_ok(meta.parse(r.text)), m + ": a clean merge parses") }
    }
}

// A real file's declarations, every other one (from `parity`) edited: a
// comment before its body's last line.
fn edit_decls(src, parity, tag) = {
    let d = unwrap(olang_declarations(src))
    let mut out = d.header
    for (i, x) in enumerate(d.decls) {
        if i % 2 == parity && len(x.body) > 1 => {
            let b = x.body
            out = out + take(b, len(b) - 1) + ["// " + tag] + [last(b)] + col.filled(x.gap, "")
        } else => { out = out + x.lines }
    }
    join(out, "\n") + (if d.eol => "\n" else => "")
}

test "merging real files: an unchanged side gives the other; edits to different declarations merge cleanly and parse" {
    for p in take(dirs("p"), 12) {
        let base = read(p, "old")
        let ours = edit_decls(base, 0, "ours")
        let theirs = edit_decls(base, 1, "theirs")
        assert_eq(merge_olang(base, base, theirs).text, theirs, p)
        assert_eq(merge_olang(base, ours, base).text, ours, p)
        let m = merge_olang(base, ours, theirs)
        assert(m.structural, p)
        assert(m.clean, p + ": " + show(map(m.conflicts, (c) => c.key)))
        assert(is_ok(meta.parse(m.text)), p + ": parses")
        // every declaration of both sides' edits is in the merge
        assert_eq(str.count(m.text, "// ours"), str.count(ours, "// ours"), p)
        assert_eq(str.count(m.text, "// theirs"), str.count(theirs, "// theirs"), p)
    }
}
