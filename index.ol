//! diff_merge: diff and merge for olang: text, olang's declarations and
//! structured values compared, patched and merged three ways.
//!
//!     use diff_merge { diff_lines, diff_hunks, side_by_side_rows, intraline_changes, make_patch, format_patch, parse_patch, apply_patch, merge_texts, diff_values, merge_values }
//!
//!     let d = diff_lines(old, new, #{ "algo": "histogram", "ignore": "change" })
//!     diff_hunks(d, 3)                             // with 3 lines of context
//!     intraline_changes("let x = 1", "let y = 1")  // the words that changed
//!     let m = merge_texts(base, ours, theirs)      // #{ text, clean, conflicts, from, regions }
//!     merge_values(base, mine, theirs, #{ "policy": "newer", "at": stamps })   // decisions recorded
//!     diff_olang(old, new).summary                 // ["`fn foo`: body changed (2 statements)", …]
//!     merge_olang(base, ours, theirs)              // by declaration
//!     moved_blocks(d); profile_diff(a, b); compare_records_by_key(xs, ys, "id")

share use lib.version { VERSION }
share use lib.seq { diff_interned_sequences, change_marks_to_opcodes, intern_sequences, DIFF_ALGORITHMS }
share use lib.text { split_lines, join_lines, line_key, diff_lines, diff_sequences, has_no_changes, count_added_and_removed_lines, line_edits, diff_hunks, side_by_side_rows }
share use lib.intraline { line_tokens, intraline_changes }
share use lib.patch { make_patch, hunk_header, format_patch, parse_patch, invert_patch, apply_patch, text_similarity, find_renames }
share use lib.merge3 { merge_texts, merge_line_regions, merge_texts_if_clean, resolve_conflicts }
share use lib.values { ABSENT_VALUE, diff_values, apply_values, invert_values, ops_to_json_patch, ops_from_json_patch, merge_values, flip_decision, get_value_at_path, set_value_at_path }
share use lib.structural { olang_declarations, diff_olang, merge_olang }
share use lib.moves { moved_blocks, mark_moves }
share use lib.compare { compare_records_by_key, profile_diff }
