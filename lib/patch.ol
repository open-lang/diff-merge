//! patch: unified diffs as values: made from a diff, formatted, parsed
//! (with Git's headers: renames, copies, modes, binary markers), applied
//! with an offset and fuzz (each hunk's result said), and inverted; and
//! the similarity of two files, for renames.
//!
//! A file patch is `#{ old, new, status, old_mode, new_mode, sim, binary,
//! git, hunks }`; `status` `"modified"`, `"added"`, `"deleted"`,
//! `"renamed"` or `"copied"`; a hunk `#{ os, oc, ns, nc, head, lines,
//! a_noeol, b_noeol }`, its lines `#{ k, text }` (`k` `" "`, `"-"`, `"+"`).
//!
//!     let fp = make_patch(old, new, #{ "old": "a.ol", "new": "a.ol" })
//!     format_patch(fp)                  // the text git apply takes
//!     apply_patch(old, fp).text == new  // true
//!     apply_patch(new, invert_patch(fp)).text == old

use lib.text { diff_lines, diff_hunks, split_lines, join_lines, LINE_CONTEXT, LINE_REMOVED, LINE_ADDED, DEFAULT_CONTEXT_LINES }

// A file patch's statuses.
let STATUS_MODIFIED = "modified"
let STATUS_ADDED = "added"
let STATUS_DELETED = "deleted"
let STATUS_RENAMED = "renamed"
let STATUS_COPIED = "copied"

// The name a patch gives a file when the caller names none.
let DEFAULT_FILE_NAME = "file"

// The mode Git writes for an ordinary file.
let DEFAULT_FILE_MODE = "100644"

// The name that stands for no file, and the prefixes Git puts before
// the old and the new name. Both prefixes are `PATH_PREFIX_LENGTH` long.
let NO_FILE_NAME = "/dev/null"
let OLD_PATH_PREFIX = "a/"
let NEW_PATH_PREFIX = "b/"
let PATH_PREFIX_LENGTH = 2

// What the lines of a unified diff start with.
let GIT_HEADER = "diff --git "
let OLD_FILE_HEADER = "--- "
let NEW_FILE_HEADER = "+++ "
let HUNK_HEADER_START = "@@ "
let NEW_FILE_MODE_HEADER = "new file mode "
let DELETED_FILE_MODE_HEADER = "deleted file mode "
let OLD_MODE_HEADER = "old mode "
let NEW_MODE_HEADER = "new mode "
let SIMILARITY_HEADER = "similarity index "
let RENAME_FROM_HEADER = "rename from "
let RENAME_TO_HEADER = "rename to "
let COPY_FROM_HEADER = "copy from "
let COPY_TO_HEADER = "copy to "
let INDEX_HEADER = "index "
let BINARY_FILES_HEADER = "Binary files "
let GIT_BINARY_PATCH_LINE = "GIT binary patch"

// The mark that opens and closes a hunk header's ranges.
let HUNK_MARK = "@@"
let HUNK_MARK_LENGTH = 2

// The new side's range read when a hunk header has only one.
let MISSING_RANGE = "+0,0"

// The line that says the line before it has no line end, and what such
// a line starts with.
let NO_LINE_END_LINE = "\\ No newline at end of file"
let NO_LINE_END_START = "\\"

// A hunk's results when applied.
let HUNK_APPLIED = "applied"
let HUNK_OFFSET = "offset"
let HUNK_FUZZ = "fuzz"
let HUNK_REJECTED = "rejected"
let REJECTED_REASON = "its lines are not in the text"

// The most context lines dropped at each end of a hunk to make it fit.
let DEFAULT_MAX_FUZZ = 2

// Two texts wholly alike score this.
let FULL_SIMILARITY = 100

// The least similarity at which a gone file and a come file are a rename.
let DEFAULT_RENAME_THRESHOLD = 50

/// The file patch from `old` to `new` (texts): `options` `old`, `new`
/// (the names, "file" by default), `status` (`"modified"`; `"renamed"` or
/// `"copied"` with `sim` writes Git's rename headers), `context` (3),
/// `git` (true: a `diff --git` header), and `diff_lines`' options.
share fn make_patch(old, new, options = #{}) = {
    let diff = diff_lines(old, new, options)
    let hunks = map(diff_hunks(diff, options.context ?? DEFAULT_CONTEXT_LINES), (hunk) => { os: hunk.os, oc: hunk.oc, ns: hunk.ns, nc: hunk.nc, head: "",
        lines: map(hunk.lines, (line) => { k: line.k, text: line.text }), a_noeol: hunk.a_noeol, b_noeol: hunk.b_noeol })
    let old_name = options.old ?? DEFAULT_FILE_NAME
    let new_name = options.new ?? old_name
    { old: old_name, new: new_name, status: options.status ?? STATUS_MODIFIED, old_mode: (), new_mode: (),
       sim: options.sim, binary: false, git: options.git ?? true, hunks: hunks }
}

// ── formatting ───────────────────────────────────────────────────────

// A name quoted as Git quotes one with a quote, a backslash, a tab or a
// line end in it.
fn quote_file_name(name) = {
    let needs_quotes = any(str.chars(name), (c) => c == "\"" || c == "\\" || c == "\t" || c == "\n")
    if !needs_quotes => name
    else => "\"" + str.replace(str.replace(str.replace(str.replace(name, "\\", "\\\\"), "\"", "\\\""), "\t", "\\t"), "\n", "\\n") + "\""
}

// A hunk header's range: the start alone when it is one line long.
fn format_line_range(start, count) = if count == 1 => show(start) else => show(start) + "," + show(count)

/// A hunk's `@@` line.
share fn hunk_header(hunk) = HUNK_HEADER_START + "-" + format_line_range(hunk.os, hunk.oc) + " +" + format_line_range(hunk.ns, hunk.nc) + " " + HUNK_MARK +
    (if (hunk.head ?? "") == "" => "" else => " " + hunk.head)

// Git's header lines for a file patch: the names, a mode that changed,
// a rename or a copy.
fn git_header_lines(file_patch) = {
    let mut lines = [GIT_HEADER + quote_file_name(OLD_PATH_PREFIX + file_patch.old) + " " + quote_file_name(NEW_PATH_PREFIX + file_patch.new)]
    if file_patch.status == STATUS_ADDED => { lines = lines + [NEW_FILE_MODE_HEADER + (file_patch.new_mode ?? DEFAULT_FILE_MODE)] }
    else if file_patch.status == STATUS_DELETED => { lines = lines + [DELETED_FILE_MODE_HEADER + (file_patch.old_mode ?? DEFAULT_FILE_MODE)] }
    else if file_patch.old_mode != () && file_patch.new_mode != () && file_patch.old_mode != file_patch.new_mode => {
        lines = lines + [OLD_MODE_HEADER + file_patch.old_mode, NEW_MODE_HEADER + file_patch.new_mode]
    }
    if file_patch.status == STATUS_RENAMED || file_patch.status == STATUS_COPIED => {
        let (from_header, to_header) = if file_patch.status == STATUS_RENAMED => (RENAME_FROM_HEADER, RENAME_TO_HEADER) else => (COPY_FROM_HEADER, COPY_TO_HEADER)
        lines = lines + [SIMILARITY_HEADER + show(file_patch.sim ?? FULL_SIMILARITY) + "%", from_header + quote_file_name(file_patch.old), to_header + quote_file_name(file_patch.new)]
    }
    lines
}

/// File patches (one or a list) as unified diff text.
share fn format_patch(file_patches) = {
    let patch_list = if typeof(file_patches) == "List" => file_patches else => [file_patches]
    let mut lines = []
    for file_patch in patch_list {
        let old_name = if file_patch.status == STATUS_ADDED => NO_FILE_NAME else => OLD_PATH_PREFIX + file_patch.old
        let new_name = if file_patch.status == STATUS_DELETED => NO_FILE_NAME else => NEW_PATH_PREFIX + file_patch.new
        if file_patch.git ?? true => { lines = lines + git_header_lines(file_patch) }
        if file_patch.binary => { lines = lines + [BINARY_FILES_HEADER + quote_file_name(old_name) + " and " + quote_file_name(new_name) + " differ"] }
        else if len(file_patch.hunks) > 0 => {
            lines = lines + [OLD_FILE_HEADER + quote_file_name(old_name), NEW_FILE_HEADER + quote_file_name(new_name)]
            for hunk in file_patch.hunks {
                lines = lines + [hunk_header(hunk)]
                let last_old_line = last_line_index_of_side(hunk.lines, LINE_REMOVED)
                let last_new_line = last_line_index_of_side(hunk.lines, LINE_ADDED)
                for (index, line) in enumerate(hunk.lines) {
                    lines = lines + [line.k + line.text]
                    if (hunk.a_noeol && index == last_old_line) || (hunk.b_noeol && index == last_new_line) => { lines = lines + [NO_LINE_END_LINE] }
                }
            }
        }
    }
    if len(lines) == 0 => "" else => join(lines, "\n") + "\n"
}

// The index of the last line of a side (`"-"`: the old, context and
// removals; `"+"`: the new) in a hunk's lines, -1 when none.
fn last_line_index_of_side(lines, side_mark) = {
    let mut last_index = -1
    for (index, line) in enumerate(lines) { if line.k == LINE_CONTEXT || line.k == side_mark => { last_index = index } }
    last_index
}

// ── parsing ──────────────────────────────────────────────────────────

// What follows `prefix` in a line that starts with it.
fn text_after(line, prefix) = str.substring(line, str.length(prefix), str.length(line))

// A Git-quoted name read back (or the name as it is).
fn unquote_file_name(quoted) = {
    if !str.starts_with(quoted, "\"") || !str.ends_with(quoted, "\"") || str.length(quoted) < 2 => return quoted
    let inner = str.substring(quoted, 1, str.length(quoted) - 1)
    let mut name = ""
    let mut escaped = false
    for character in str.chars(inner) {
        if escaped => {
            name = name + (if character == "n" => "\n" else if character == "t" => "\t" else => character)
            escaped = false
        } else if character == "\\" => { escaped = true }
        else => { name = name + character }
    }
    name
}

// A path without the two characters of its `a/` or `b/` prefix.
fn path_without_prefix(path) = str.substring(path, PATH_PREFIX_LENGTH, str.length(path))

// A `---`/`+++` name: its prefix (`a/`, `b/`) dropped, a tab's date
// dropped, `()` for /dev/null.
fn file_name_from_header(header_rest) = {
    let raw_name = unquote_file_name(first(str.split(str.trim_end(header_rest), "\t")))
    if raw_name == NO_FILE_NAME => ()
    else if str.starts_with(raw_name, OLD_PATH_PREFIX) || str.starts_with(raw_name, NEW_PATH_PREFIX) => path_without_prefix(raw_name)
    else => raw_name
}

// `diff --git a/x b/y`'s two names (a name with a space is ambiguous:
// split where both halves name the same file when they can).
fn file_names_from_git_header(names) = {
    let length = str.length(names)
    if str.starts_with(names, "\"") => {
        // the first name is quoted: it ends at the next quote
        let closing_quote = str.index_of(str.substring(names, 1, length), "\"")
        if closing_quote != () => {
            let old_path = unquote_file_name(str.substring(names, 0, closing_quote + 2))
            let new_path = unquote_file_name(str.trim(str.substring(names, closing_quote + 2, length)))
            return (path_without_prefix(old_path), path_without_prefix(new_path))
        }
    }
    // `a/x b/x`: the space sits at the middle, each half a prefix and the name
    let middle = (length - 1) / 2
    let first_name = () => str.substring(names, PATH_PREFIX_LENGTH, middle)
    let second_name = () => str.substring(names, middle + 1 + PATH_PREFIX_LENGTH, length)
    if length % 2 == 1 && first_name() == second_name() => (first_name(), second_name())
    else => {
        let new_path_at = str.index_of(names, " " + NEW_PATH_PREFIX)
        if new_path_at == () => (names, names)
        else => {
            let old_path = str.substring(names, 0, new_path_at)
            let new_path = str.substring(names, new_path_at + 1, length)
            (unquote_file_name(path_without_prefix(old_path)), unquote_file_name(path_without_prefix(new_path)))
        }
    }
}

// `-12,3` or `+4` read: (start, count).
fn parse_line_range(range_text) = {
    let parts = str.split(str.substring(range_text, 1, str.length(range_text)), ",")
    let start = unwrap_or(str.parse_int(parts[0]), 0)
    let count = if len(parts) > 1 => unwrap_or(str.parse_int(parts[1]), 0) else => 1
    (start, count)
}

// A hunk with no lines yet, from its `@@ -1,2 +3,4 @@ head` line.
fn parse_hunk_header(line) = {
    let length = str.length(line)
    let ranges_start = HUNK_MARK_LENGTH + 1
    // the closing mark, counted from after the opening one
    let closing_mark = str.index_of(str.substring(line, HUNK_MARK_LENGTH, length), HUNK_MARK)
    let ranges = if closing_mark == () => str.substring(line, ranges_start, length) else => str.substring(line, ranges_start, closing_mark + 1)
    let range_texts = str.words(ranges)
    let (old_start, old_count) = parse_line_range(range_texts[0])
    let (new_start, new_count) = parse_line_range(if len(range_texts) > 1 => range_texts[1] else => MISSING_RANGE)
    let head = if closing_mark == () => "" else => str.trim(str.substring(line, closing_mark + 2 * HUNK_MARK_LENGTH, length))
    { os: old_start, oc: old_count, ns: new_start, nc: new_count, head: head, lines: [], a_noeol: false, b_noeol: false }
}

fn new_file_patch(old_name, new_name, has_git_header) = { old: old_name, new: new_name, status: STATUS_MODIFIED, old_mode: (), new_mode: (), sim: (), binary: false, git: has_git_header, hunks: [] }

// A hunk told that a side's last line has no line end: the side of the
// line the marker follows, or both when it follows a context line.
fn hunk_with_missing_line_end(hunk, hunk_lines) = {
    let last_mark = (last(hunk_lines) ?? { k: LINE_CONTEXT }).k
    if last_mark == LINE_REMOVED => #{ ...hunk, "a_noeol": true }
    else if last_mark == LINE_ADDED => #{ ...hunk, "b_noeol": true }
    else => #{ ...hunk, "a_noeol": true, "b_noeol": true }
}

// A file patch with one of Git's extended header lines read into it (a
// line that is none of them leaves it as it was).
fn file_patch_with_header_line(file_patch, line) = {
    if str.starts_with(line, NEW_FILE_MODE_HEADER) => #{ ...file_patch, "status": STATUS_ADDED, "new_mode": text_after(line, NEW_FILE_MODE_HEADER) }
    else if str.starts_with(line, DELETED_FILE_MODE_HEADER) => #{ ...file_patch, "status": STATUS_DELETED, "old_mode": text_after(line, DELETED_FILE_MODE_HEADER) }
    else if str.starts_with(line, OLD_MODE_HEADER) => #{ ...file_patch, "old_mode": text_after(line, OLD_MODE_HEADER) }
    else if str.starts_with(line, NEW_MODE_HEADER) => #{ ...file_patch, "new_mode": text_after(line, NEW_MODE_HEADER) }
    else if str.starts_with(line, SIMILARITY_HEADER) => #{ ...file_patch, "sim": unwrap_or(str.parse_int(str.replace(text_after(line, SIMILARITY_HEADER), "%", "")), ()) }
    else if str.starts_with(line, RENAME_FROM_HEADER) => #{ ...file_patch, "status": STATUS_RENAMED, "old": unquote_file_name(text_after(line, RENAME_FROM_HEADER)) }
    else if str.starts_with(line, RENAME_TO_HEADER) => #{ ...file_patch, "status": STATUS_RENAMED, "new": unquote_file_name(text_after(line, RENAME_TO_HEADER)) }
    else if str.starts_with(line, COPY_FROM_HEADER) => #{ ...file_patch, "status": STATUS_COPIED, "old": unquote_file_name(text_after(line, COPY_FROM_HEADER)) }
    else if str.starts_with(line, COPY_TO_HEADER) => #{ ...file_patch, "status": STATUS_COPIED, "new": unquote_file_name(text_after(line, COPY_TO_HEADER)) }
    else if str.starts_with(line, INDEX_HEADER) => {
        // `index 1234567..89abcde 100644`: the third word is the mode
        let words = str.words(line)
        if len(words) > 2 => #{ ...file_patch, "old_mode": file_patch.old_mode ?? words[2], "new_mode": file_patch.new_mode ?? words[2] } else => file_patch
    }
    else if str.starts_with(line, BINARY_FILES_HEADER) || line == GIT_BINARY_PATCH_LINE => #{ ...file_patch, "binary": true }
    else => file_patch
}

/// Unified diff text read into file patches (see the module). Reads
/// `git diff`'s and `diff -u`'s output; a hunk's lines are counted by
/// its header, so a removed line that starts `--- ` is still a line.
share fn parse_patch(text) = {
    let lines = str.split(text, "\n")
    let mut file_patches = []
    let mut file_patch = ()
    let mut at = 0
    let line_count = len(lines)
    while at < line_count {
        let line = lines[at]
        if str.starts_with(line, GIT_HEADER) => {
            if file_patch != () => { file_patches = file_patches + [file_patch] }
            let (old_name, new_name) = file_names_from_git_header(text_after(line, GIT_HEADER))
            file_patch = new_file_patch(old_name, new_name, true)
            at = at + 1
        } else if str.starts_with(line, OLD_FILE_HEADER) && at + 1 < line_count && str.starts_with(lines[at + 1], NEW_FILE_HEADER) => {
            let old_name = file_name_from_header(text_after(line, OLD_FILE_HEADER))
            let new_name = file_name_from_header(text_after(lines[at + 1], NEW_FILE_HEADER))
            if file_patch == () || len(file_patch.hunks) > 0 || !(file_patch.git ?? false) => {
                if file_patch != () => { file_patches = file_patches + [file_patch] }
                file_patch = new_file_patch(old_name ?? new_name, new_name ?? old_name, false)
            }
            if old_name == () => { file_patch = #{ ...file_patch, "status": STATUS_ADDED, "new": new_name } }
            else if new_name == () => { file_patch = #{ ...file_patch, "status": STATUS_DELETED, "old": old_name } }
            at = at + 2
        } else if str.starts_with(line, HUNK_HEADER_START) && file_patch != () => {
            let mut hunk = parse_hunk_header(line)
            let mut old_lines_left = hunk.oc
            let mut new_lines_left = hunk.nc
            let mut hunk_lines = []
            at = at + 1
            while at < line_count && (old_lines_left > 0 || new_lines_left > 0 || (at < line_count && str.starts_with(lines[at], NO_LINE_END_START))) {
                let hunk_line = lines[at]
                if str.starts_with(hunk_line, NO_LINE_END_START) => { hunk = hunk_with_missing_line_end(hunk, hunk_lines) }
                else => {
                    // an empty line is a context line whose space was trimmed
                    let mark = if hunk_line == "" => LINE_CONTEXT else => str.substring(hunk_line, 0, 1)
                    let line_text = if hunk_line == "" => "" else => str.substring(hunk_line, 1, str.length(hunk_line))
                    if mark == LINE_CONTEXT => { old_lines_left = old_lines_left - 1; new_lines_left = new_lines_left - 1 }
                    else if mark == LINE_REMOVED => { old_lines_left = old_lines_left - 1 }
                    else if mark == LINE_ADDED => { new_lines_left = new_lines_left - 1 }
                    else => { old_lines_left = 0; new_lines_left = 0 }
                    if mark == LINE_CONTEXT || mark == LINE_REMOVED || mark == LINE_ADDED => { hunk_lines = hunk_lines + [{ k: mark, text: line_text }] }
                }
                at = at + 1
            }
            // a marker after the hunk's last counted line
            while at < line_count && str.starts_with(lines[at], NO_LINE_END_START) {
                hunk = hunk_with_missing_line_end(hunk, hunk_lines)
                at = at + 1
            }
            file_patch = #{ ...file_patch, "hunks": file_patch.hunks + [#{ ...hunk, "lines": hunk_lines }] }
        } else if file_patch != () => {
            file_patch = file_patch_with_header_line(file_patch, line)
            at = at + 1
        } else => { at = at + 1 }
    }
    if file_patch != () => { file_patches = file_patches + [file_patch] }
    file_patches
}

// ── applying ─────────────────────────────────────────────────────────

/// A file patch turned around: applying it undoes the original.
share fn invert_patch(file_patch) = {
    let status = if file_patch.status == STATUS_ADDED => STATUS_DELETED else if file_patch.status == STATUS_DELETED => STATUS_ADDED else => file_patch.status
    let invert_line = (line) => if line.k == LINE_REMOVED => #{ ...line, "k": LINE_ADDED } else if line.k == LINE_ADDED => #{ ...line, "k": LINE_REMOVED } else => line
    #{ ...file_patch, "old": file_patch.new, "new": file_patch.old, "old_mode": file_patch.new_mode, "new_mode": file_patch.old_mode, "status": status,
       "hunks": map(file_patch.hunks, (hunk) => #{ ...hunk, "os": hunk.ns, "oc": hunk.nc, "ns": hunk.os, "nc": hunk.oc, "a_noeol": hunk.b_noeol, "b_noeol": hunk.a_noeol,
           "lines": map(hunk.lines, invert_line) }) }
}

// Whether `wanted` sits in `lines` at `at`.
fn lines_match_at(lines, at, wanted) = {
    if at < 0 || at + len(wanted) > len(lines) => return false
    let mut offset = 0
    while offset < len(wanted) {
        if lines[at + offset] != wanted[offset] => return false
        offset = offset + 1
    }
    true
}

// The nearest place at or after `lowest` where `wanted` sits, searching
// out from `at` both ways; -1 when none.
fn find_nearest_match(lines, at, wanted, lowest) = {
    let farthest = len(lines) + 1
    let mut distance = 0
    while distance <= farthest {
        if at + distance >= lowest && lines_match_at(lines, at + distance, wanted) => return at + distance
        if distance > 0 && at - distance >= lowest && lines_match_at(lines, at - distance, wanted) => return at - distance
        if at + distance > len(lines) && at - distance < lowest => return -1
        distance = distance + 1
    }
    -1
}

// The 0-based line a hunk's header says its old side starts at (a hunk
// with no old lines names the line before it).
fn hunk_start_line(hunk) = if hunk.oc == 0 => hunk.os else => hunk.os - 1

/// `file_patch` applied to `text`: `#{ text, ok, hunks }`; `ok` when
/// every hunk applied; each hunk's `#{ status, at, offset, fuzz, reason }`,
/// `status` `"applied"` (where its header said), `"offset"` (moved by
/// `offset` lines), `"fuzz"` (with `fuzz` context lines at each end left
/// unmatched) or `"rejected"` (the rest still applied). `options`: `fuzz`
/// (most context lines dropped, 2).
share fn apply_patch(text, file_patch, options = #{}) = {
    let max_fuzz = options.fuzz ?? DEFAULT_MAX_FUZZ
    let (source_lines, source_ends_with_line_end) = split_lines(text)
    let mut result_lines = []
    let mut ends_with_line_end = source_ends_with_line_end
    let mut copied_up_to = 0     // the source's lines up to here are copied
    let mut shift = 0            // where hunks landed against their headers
    let mut hunk_results = []
    for hunk in file_patch.hunks {
        let old_side = map(filter(hunk.lines, (line) => line.k != LINE_ADDED), (line) => line.text)
        let leading_context = len(col.take_while(hunk.lines, (line) => line.k == LINE_CONTEXT))
        let trailing_context = len(col.take_while(col.reverse(hunk.lines), (line) => line.k == LINE_CONTEXT))
        let expected_at = hunk_start_line(hunk) + shift
        let mut found_at = -1
        let mut fuzz = 0
        while found_at < 0 && fuzz <= max_fuzz && (fuzz == 0 || fuzz <= max(leading_context, trailing_context)) {
            let cut_at_head = min(fuzz, leading_context)
            let cut_at_tail = min(fuzz, trailing_context)
            let wanted = take(skip(old_side, cut_at_head), len(old_side) - cut_at_head - cut_at_tail)
            let match_at = find_nearest_match(source_lines, expected_at + cut_at_head, wanted, copied_up_to)
            if match_at >= 0 && (len(wanted) > 0 || fuzz == 0) => {
                found_at = match_at - cut_at_head
                if found_at < copied_up_to => { found_at = -1 }
            }
            if found_at < 0 => { fuzz = fuzz + 1 }
        }
        if found_at < 0 => {
            hunk_results = hunk_results + [{ status: HUNK_REJECTED, at: (), offset: 0, fuzz: 0, reason: REJECTED_REASON }]
        } else => {
            let cut_at_head = min(fuzz, leading_context)
            let cut_at_tail = min(fuzz, trailing_context)
            for i in copied_up_to..(found_at + cut_at_head) { result_lines = result_lines + [source_lines[i]] }
            // the hunk's new side, its unmatched context kept from the text
            let matched_lines = take(skip(hunk.lines, cut_at_head), len(hunk.lines) - cut_at_head - cut_at_tail)
            let mut source_at = found_at + cut_at_head
            for line in matched_lines {
                if line.k == LINE_CONTEXT => { result_lines = result_lines + [source_lines[source_at]]; source_at = source_at + 1 }
                else if line.k == LINE_REMOVED => { source_at = source_at + 1 }
                else => { result_lines = result_lines + [line.text] }
            }
            copied_up_to = source_at
            let offset = found_at - (expected_at - shift)
            shift = found_at - hunk_start_line(hunk)
            let reaches_end = copied_up_to + cut_at_tail >= len(source_lines)
            if reaches_end && hunk.b_noeol => { ends_with_line_end = false }
            else if reaches_end && hunk.a_noeol => { ends_with_line_end = true }
            let status = if fuzz > 0 => HUNK_FUZZ else if offset != 0 => HUNK_OFFSET else => HUNK_APPLIED
            hunk_results = hunk_results + [{ status: status, at: found_at + 1, offset: offset, fuzz: fuzz, reason: "" }]
        }
    }
    for i in copied_up_to..len(source_lines) { result_lines = result_lines + [source_lines[i]] }
    { text: join_lines(result_lines, ends_with_line_end || len(result_lines) == 0), ok: all(hunk_results, (result) => result.status != HUNK_REJECTED), hunks: hunk_results }
}

// ── similarity ───────────────────────────────────────────────────────

/// How alike two texts are, 0 to 100, as Git scores a rename: the bytes
/// of `old_text`'s lines found in `new_text` (each line as often as it
/// occurs in both), over the larger text's bytes.
share fn text_similarity(old_text, new_text) = {
    if old_text == new_text => return FULL_SIMILARITY
    let (old_lines, _old_end) = split_lines(old_text)
    let (new_lines, _new_end) = split_lines(new_text)
    let mut unmatched_counts = #{}
    for line in new_lines { unmatched_counts = map_set(unmatched_counts, line, (map_get(unmatched_counts, line) ?? 0) + 1) }
    let mut common_size = 0
    for line in old_lines {
        let unmatched = map_get(unmatched_counts, line) ?? 0
        if unmatched > 0 => {
            unmatched_counts = map_set(unmatched_counts, line, unmatched - 1)
            // the line and its line end
            common_size = common_size + str.length(line) + 1
        }
    }
    let larger_size = max(str.length(old_text), str.length(new_text))
    if larger_size == 0 => FULL_SIMILARITY else => min(FULL_SIMILARITY, common_size * FULL_SIMILARITY / larger_size)
}

/// Renames among files gone and come: `gone`, `came` lists of
/// `#{ path, text }`; each gone file paired with the most similar come
/// one at `threshold` (50) or more, best pairs first: `[#{ old, new, sim }]`.
share fn find_renames(gone, came, threshold = DEFAULT_RENAME_THRESHOLD) = {
    // (the similarity negated, so a sort puts the best first; old path; new path)
    let mut candidates = []
    for gone_file in gone {
        for came_file in came {
            let similarity = text_similarity(gone_file.text, came_file.text)
            if similarity >= threshold => { candidates = candidates + [(0 - similarity, gone_file.path, came_file.path)] }
        }
    }
    let mut used_old_paths = #{}
    let mut used_new_paths = #{}
    let mut renames = []
    for (negated_similarity, old_path, new_path) in sort(candidates) {
        if map_get(used_old_paths, old_path) == () && map_get(used_new_paths, new_path) == () => {
            used_old_paths = map_set(used_old_paths, old_path, true)
            used_new_paths = map_set(used_new_paths, new_path, true)
            renames = renames + [{ old: old_path, new: new_path, sim: 0 - negated_similarity }]
        }
    }
    renames
}

test "a patch made, formatted, read back, applied and undone" {
    let old = "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\n"
    let new = "one\nTWO\nthree\nfour\nfive\nsix\nseven\neight\nnine\n"
    let fp = make_patch(old, new, { old: "n.txt" })
    let text = format_patch(fp)
    assert(str.contains(text, "@@ -1,8 +1,9 @@\n one\n-two\n+TWO\n"), text)
    let back = parse_patch(text)
    assert_eq(len(back), 1)
    assert_eq(back[0].hunks, fp.hunks)
    assert_eq(format_patch(back), text)
    let r = apply_patch(old, back[0])
    assert(r.ok)
    assert_eq(r.text, new)
    assert_eq(apply_patch(new, invert_patch(back[0])).text, old)
}

test "no line end at the end: the marker written and read" {
    let fp = make_patch("a\nb", "a\nc")
    let text = format_patch(fp)
    assert(str.contains(text, "-b\n\\ No newline at end of file\n+c\n\\ No newline at end of file\n"), text)
    let back = parse_patch(text)[0]
    assert(back.hunks[0].a_noeol && back.hunks[0].b_noeol)
    assert_eq(apply_patch("a\nb", back).text, "a\nc")
    assert_eq(apply_patch("a\nb\n", make_patch("a\nb\n", "a\nb")).text, "a\nb")
}

test "applied at an offset, with fuzz, or rejected" {
    let base = join_lines(map(range(0, 30), (i) => "l" + show(i)))
    let edited = str.replace(base, "l10\n", "X\n")
    let fp = make_patch(base, edited)
    let moved = "new0\nnew1\n" + base
    let r = apply_patch(moved, fp)
    assert_eq((r.ok, r.hunks[0].status, r.hunks[0].offset), (true, "offset", 2))
    assert_eq(r.text, "new0\nnew1\n" + edited)
    // the context's first line changed: fuzz 1 still applies it
    let fuzzy = str.replace(base, "l7\n", "seven\n")
    let r2 = apply_patch(fuzzy, fp)
    assert_eq((r2.ok, r2.hunks[0].status, r2.hunks[0].fuzz), (true, "fuzz", 1))
    assert_eq(r2.text, str.replace(edited, "l7\n", "seven\n"))
    let r3 = apply_patch(str.replace(base, "l10\n", "ten\n"), fp)
    assert_eq((r3.ok, r3.hunks[0].status), (false, "rejected"))
}

test "Git's headers: a rename with a mode change, a new file, a binary" {
    let text = "diff --git a/old name.ol b/new name.ol\nold mode 100644\nnew mode 100755\nsimilarity index 90%\nrename from old name.ol\nrename to new name.ol\nindex 1234567..89abcde\n--- a/old name.ol\n+++ b/new name.ol\n@@ -1 +1 @@\n-x\n+y\ndiff --git a/n.ol b/n.ol\nnew file mode 100644\nindex 0000000..1111111\n--- /dev/null\n+++ b/n.ol\n@@ -0,0 +1,2 @@\n+a\n+b\ndiff --git a/i.png b/i.png\nindex 1..2 100644\nBinary files a/i.png and b/i.png differ\n"
    let fs_ = parse_patch(text)
    assert_eq(map(fs_, (f) => (f.status, f.old, f.new)), [("renamed", "old name.ol", "new name.ol"), ("added", "n.ol", "n.ol"), ("modified", "i.png", "i.png")])
    assert_eq((fs_[0].old_mode, fs_[0].new_mode, fs_[0].sim), ("100644", "100755", 90))
    assert(fs_[2].binary)
    assert_eq(apply_patch("", fs_[1]).text, "a\nb\n")
    assert_eq(apply_patch("a\nb\n", invert_patch(fs_[1])).text, "")
    let again = parse_patch(format_patch(fs_))
    assert_eq(map(again, (f) => (f.status, f.old, f.new, f.binary)), map(fs_, (f) => (f.status, f.old, f.new, f.binary)))
}

test "similarity and renames" {
    assert_eq(text_similarity("a\nb\n", "a\nb\n"), 100)
    assert_eq(text_similarity("a\nb\nc\nd\n", "a\nb\nc\nX\n"), 75)
    let rn = find_renames([{ path: "x", text: "1\n2\n3\n4\n" }], [{ path: "y", text: "1\n2\n3\n5\n" }, { path: "z", text: "9\n" }])
    assert_eq(rn, [{ old: "x", new: "y", sim: 75 }])
}
