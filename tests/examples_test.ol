//! The examples run as a person runs them: the diff command, the merge
//! tool and the JSON sync, on files in a temporary folder.


fn run(args) = unwrap(os.exec([unwrap_or(os.exe_path(), "olang")] + args, { timeout_ms: 60000 }))

fn tmp(name, text) = {
    let dir = fs.join(os.temp_dir(), "diff-merge-examples-" + show(os.pid()))
    let _d = fs.create_dir_all(dir)
    let p = fs.join(dir, name)
    unwrap(fs.write_file(p, text))
    p
}

test "the diff command: a patch, a summary by declaration, the exit code" {
    let a = tmp("a.ol", "fn a() = 1\n\nfn b() = 2\n")
    let b = tmp("b.ol", "fn a() = 10\n\nfn b() = 2\n")
    let r = run(["examples/diff.ol", a, b])
    assert_eq(r.code, 1)
    assert(str.contains(r.stdout, "-fn a() = 1\n+fn a() = 10\n"), r.stdout)
    assert_eq(run(["examples/diff.ol", a, b, "--olang"]).stdout, "`fn a`: body changed (1 statement: 1 changed)\n")
    assert_eq(run(["examples/diff.ol", a, a]).code, 0)
}

test "the merge tool: a conflict as text, none by declaration" {
    let base = tmp("base.ol", "fn a() = 1\n\nfn b() = 2\n")
    let ours = tmp("ours.ol", "fn a() = 10\n\nfn b() = 2\n\nfn mine() = 3\n")
    let theirs = tmp("theirs.ol", "fn a() = 1\n\nfn b() = 20\n\nfn theirs() = 4\n")
    assert_eq(run(["examples/merge.ol", ours, base, theirs, "-p"]).code, 1)
    let s = run(["examples/merge.ol", ours, base, theirs, "-p", "--olang"])
    assert_eq(s.code, 0)
    assert_eq(s.stdout, "fn a() = 10\n\nfn b() = 20\n\nfn theirs() = 4\n\nfn mine() = 3\n")
}

test "the JSON sync: rows by id, the newer side's field, every decision printed" {
    let b = tmp("b.json", "{\"rows\":[{\"id\":1,\"s\":\"a\"},{\"id\":2,\"s\":\"b\"}],\"title\":\"t\"}")
    let o = tmp("o.json", "{\"rows\":[{\"id\":1,\"s\":\"A\"},{\"id\":2,\"s\":\"b\"}],\"title\":\"mine\"}")
    let t = tmp("t.json", "{\"rows\":[{\"id\":1,\"s\":\"a\"},{\"id\":2,\"s\":\"B\"},{\"id\":3,\"s\":\"c\"}],\"title\":\"theirs\"}")
    let r = run(["examples/jsonsync.ol", b, o, t, "--at", "10", "20"])
    assert_eq(r.code, 0)
    assert(str.contains(r.stdout, "title: theirs (both changed; the newer side)"), r.stdout)
    assert(str.contains(r.stdout, "{\"rows\":[{\"id\":1,\"s\":\"A\"},{\"id\":2,\"s\":\"B\"},{\"id\":3,\"s\":\"c\"}],\"title\":\"theirs\"}"), r.stdout)
}
