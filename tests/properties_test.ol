//! The library's properties, over seeded random cases: a patch
//! applied to the old text gives the new, inverted gives the old back;
//! Myers' edit is never longer than the others'; merging with an
//! unchanged side gives the other side, and a clean merge is symmetric;
//! value patches apply and invert.
use lib.text { diff_lines, count_added_and_removed_lines }
use lib.patch { make_patch, format_patch, parse_patch, apply_patch, invert_patch }
use lib.merge3 { merge_texts }
use lib.intraline { intraline_changes }
use lib.values { diff_values, apply_values, invert_values, merge_values, ops_to_json_patch, ops_from_json_patch }
use tests.gen { gen_text, gen_edit, gen_value, gen_mutate }

fn edit_size(d) = {
    let (a, r) = count_added_and_removed_lines(d)
    a + r
}

test "patches round-trip under every algorithm and context" {
    random.seed(11)
    for case in 0..120 {
        let old = gen_text(random.randint(0, 40), random.randint(2, 12))
        let new = gen_edit(old, random.randint(0, 8), 12)
        for algo in ["myers", "patience", "histogram"] {
            let ctx = case % 4
            let fp = make_patch(old, new, { algo: algo, context: ctx })
            let text = format_patch(fp)
            let back = parse_patch(text)
            let fp2 = if len(back) == 0 => fp else => back[0]
            let r = apply_patch(old, fp2)
            assert(r.ok, `case ${case} ${algo}: a hunk rejected`)
            assert_eq(r.text, new, `case ${case} ${algo} ctx ${ctx}: applied`)
            assert_eq(apply_patch(new, invert_patch(fp2)).text, old, `case ${case} ${algo}: inverted`)
        }
    }
}

test "Myers finds the shortest edit; the others are never shorter" {
    random.seed(12)
    for case in 0..150 {
        let old = gen_text(random.randint(0, 30), random.randint(2, 6))
        let new = gen_edit(old, random.randint(0, 10), 6)
        let m = edit_size(diff_lines(old, new, { algo: "myers", budget_ms: 0 }))
        for algo in ["patience", "histogram"] {
            assert(edit_size(diff_lines(old, new, { algo: algo, budget_ms: 0 })) >= m, `case ${case} ${algo}`)
        }
    }
}

test "merging with an unchanged side gives the other side; clean merges are symmetric" {
    random.seed(13)
    let mut clean = 0
    for case in 0..150 {
        let base = gen_text(random.randint(0, 30), 10)
        let a = gen_edit(base, random.randint(0, 4), 10)
        let b = gen_edit(base, random.randint(0, 4), 10)
        assert_eq(merge_texts(base, base, a).text, a, `case ${case}: ours unchanged`)
        assert_eq(merge_texts(base, a, base).text, a, `case ${case}: theirs unchanged`)
        assert_eq(merge_texts(base, a, a).text, a, `case ${case}: alike`)
        let m1 = merge_texts(base, a, b)
        let m2 = merge_texts(base, b, a)
        assert_eq(m1.clean, m2.clean, `case ${case}: clean both ways`)
        if m1.clean => {
            clean = clean + 1
            assert_eq(m1.text, m2.text, `case ${case}: symmetric`)
        }
        assert_eq(len(m1.from), len(str.split(m1.text, "\n")))
    }
    assert(clean > 20, "enough clean merges to mean something")
}

test "intraline's parts put back are the lines" {
    random.seed(14)
    for _case in 0..100 {
        let a = gen_text(random.randint(0, 3), 5)
        let b = gen_edit(a, 2, 5)
        for mode in ["word", "char"] {
            let r = intraline_changes(a, b, { mode: mode })
            assert_eq(join(map(r.a_parts, (p) => p.text), ""), a)
            assert_eq(join(map(r.b_parts, (p) => p.text), ""), b)
        }
    }
}

test "value patches apply, invert and survive JSON Patch; value merges with an unchanged side" {
    random.seed(15)
    for case in 0..200 {
        let a = gen_value(3)
        let b = gen_mutate(gen_mutate(a, 0), 0)
        for key in [(), "id"] {
            let ops = diff_values(a, b, { key: key })
            assert_eq(apply_values(a, ops, { key: key }), b, `case ${case} key ${key}: applied`)
            assert_eq(apply_values(b, invert_values(ops), { key: key }), a, `case ${case} key ${key}: inverted`)
            assert_eq(merge_values(a, a, b, { key: key }).value, b, `case ${case}: ours unchanged`)
            assert_eq(merge_values(a, b, a, { key: key }).value, b, `case ${case}: theirs unchanged`)
        }
        let plain = diff_values(a, b)
        assert_eq(apply_values(a, ops_from_json_patch(ops_to_json_patch(plain))), b, `case ${case}: JSON Patch`)
    }
}
