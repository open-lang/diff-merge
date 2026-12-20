//! Random texts and values for the property and fuzz tests, from a
//! seeded stream (the same cases every run).

/// A text of `n` lines drawn from an alphabet of `k` lines (small `k`:
/// many repeats, the hard case for anchors), ending with a line end or not.
share fn gen_text(n, k) = {
    let mut ls = []
    for _i in 0..n { ls = ls + ["line " + show(random.randint(0, k - 1))] }
    join(ls, "\n") + (if random.randbool() => "\n" else => "")
}

/// `text` edited `e` times: a line removed, added or changed.
share fn gen_edit(text, e, k) = {
    let mut ls = str.split(text, "\n")
    for _i in 0..e {
        let r = random.randint(0, 2)
        let at = random.randint(0, len(ls))
        if r == 0 && at < len(ls) => { ls = col.splice(ls, at, 1, []) }
        else if r == 1 => { ls = col.splice(ls, at, 0, ["new " + show(random.randint(0, k))]) }
        else if at < len(ls) => { ls = col.set(ls, at, "changed " + show(random.randint(0, k))) }
    }
    join(ls, "\n")
}

/// A random nested value: maps, lists, rows with ids, atoms.
share fn gen_value(depth) = {
    let r = random.randint(0, if depth <= 0 => 2 else => 5)
    if r == 0 => random.randint(0, 5)
    else if r == 1 => random.choice(["a", "b", "c"])
    else if r == 2 => random.randbool()
    else if r == 3 => {
        let mut m = #{}
        for _i in 0..random.randint(0, 4) { m = map_set(m, random.choice(["k", "l", "m", "n", "o"]), gen_value(depth - 1)) }
        m
    } else if r == 4 => map(range(0, random.randint(0, 4)), (_i) => gen_value(depth - 1))
    else => col.unique(map(range(0, random.randint(0, 4)), (_i) => random.randint(0, 6))) |> map((i) => { id: i, v: gen_value(depth - 2) })
}

/// `v` changed a little: a field set or dropped, a list's element changed.
share fn gen_mutate(v, depth) = {
    let t = typeof(v)
    if (t == "Map" || t == "Object") && map_len(v) > 0 && random.randint(0, 3) > 0 => {
        let k = random.choice(map_keys(v))
        let r = random.randint(0, 3)
        if r == 0 => map_remove(v, k) else if r == 1 => map_set(v, random.choice(["p", "q"]), gen_value(1)) else => map_set(v, k, gen_mutate(map_get(v, k), depth + 1))
    } else if t == "List" && len(v) > 0 && random.randint(0, 3) > 0 => {
        let i = random.randint(0, len(v) - 1)
        let r = random.randint(0, 2)
        if r == 0 => col.splice(v, i, 1, []) else => col.set(v, i, gen_mutate(v[i], depth + 1))
    } else => gen_value(2)
}
