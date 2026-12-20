//! seq: the shortest edit between two sequences of Ints (each element
//! interned: equal elements, equal Ints), by Myers' O(ND) with the
//! linear-space refinement, patience or histogram, under a time budget.
//!
//! The answer is the two change marks (`ca[i]` 1 where the old side's
//! element `i` is gone, `cb[j]` 1 where the new side's element `j` came),
//! as xdiff keeps them; `change_marks_to_opcodes` reads them as opcodes.
//! Every algorithm works on regions popped from one stack (no recursion,
//! so a long input never runs out of stack), and a region left when the
//! budget runs out is said whole: all of it gone, all of it come.

/// The algorithms' names.
share let ALGORITHM_MYERS = "myers"
share let ALGORITHM_PATIENCE = "patience"
share let ALGORITHM_HISTOGRAM = "histogram"

/// The algorithms by name.
share let DIFF_ALGORITHMS = [ALGORITHM_MYERS, ALGORITHM_PATIENCE, ALGORITHM_HISTOGRAM]

/// The algorithm used when none is named.
share let DEFAULT_ALGORITHM = ALGORITHM_HISTOGRAM

/// The milliseconds a diff may take when no budget is given.
share let DEFAULT_BUDGET_MS = 200

/// An opcode's tags.
share let OPCODE_EQUAL = "equal"
share let OPCODE_DELETE = "delete"
share let OPCODE_INSERT = "insert"
share let OPCODE_REPLACE = "replace"

// A change mark: 1 where an element is gone (the old side) or came (the
// new side), 0 where it stays. Callers sum the marks to count edits.
let UNCHANGED = 0
let CHANGED = 1

// How a region on the stack is settled: by the chosen algorithm, or by
// Myers (an anchorless region of patience or histogram).
let SETTLE_BY_CHOSEN_ALGORITHM = 0
let SETTLE_BY_MYERS = 1

// The deadline is read once every this many regions popped.
let REGIONS_BETWEEN_CLOCK_READS = 8

// What `find_middle_snake` answers when the deadline passed.
let PAST_DEADLINE = "late"

// Myers' rounds run in batches between two reads of the clock: at least
// this many rounds, at most this many.
let SMALLEST_ROUND_BATCH = 16
let LARGEST_ROUND_BATCH = 256

// `run_snake_rounds` answers a tuple; these are its positions. The
// status is one of the three below it.
let SNAKE_STATUS = 0
let SNAKE_X = 1
let SNAKE_Y = 2
let SNAKE_ROUND = 3
let SNAKE_FORWARD_LOW_TRIM = 4
let SNAKE_FORWARD_HIGH_TRIM = 5
let SNAKE_BACKWARD_LOW_TRIM = 6
let SNAKE_BACKWARD_HIGH_TRIM = 7
let SNAKE_FORWARD_REACH = 8
let SNAKE_BACKWARD_REACH = 9

// More rounds to go, the two searches met, or no overlap was found.
// `run_snake_rounds` writes these as the literals 0, 1 and 2.
let SNAKE_SEARCHING = 0
let SNAKE_MET = 1

// A region this many times shorter than the elements' bound numbers its
// own elements, so the lists indexed by them stay its size.
let SMALL_REGION_FACTOR = 8

// Elements more common than this in a region are not anchors (Git's
// histogram: MAX_CHAIN_LEN).
let LONGEST_ANCHOR_CHAIN = 64

/// The edit between Int lists `old_ids` and `new_ids`: `#{ ca, cb,
/// timed_out }`. `algorithm` one of `DIFF_ALGORITHMS`; `budget_ms` the
/// time it may take (≤ 0: no limit), or `deadline_at`, a
/// `time.monotonic_ms()` it must end by; past it what is left is said as
/// replaced whole.
share fn diff_interned_sequences(old_ids: [Int], new_ids: [Int], algorithm: String = DEFAULT_ALGORITHM, budget_ms: Int | Float = DEFAULT_BUDGET_MS, deadline_at: Int | Float = 0) = {
    let old_count = len(old_ids)
    let new_count = len(new_ids)
    // the elements' bound (interned Ints from 0)
    let largest = (largest_so_far, id) => if id > largest_so_far => id else => largest_so_far
    let id_bound = max(fold(old_ids, 0, largest), fold(new_ids, 0, largest)) + 1
    let deadline = if deadline_at > 0 => deadline_at else if budget_ms > 0 => time.monotonic_ms() + budget_ms else => 0
    let mut old_marks = col.filled(old_count, UNCHANGED)
    let mut new_marks = col.filled(new_count, UNCHANGED)
    let mut timed_out = false
    // regions to settle: (old start, old end, new start, new end, how)
    let first_settling = if algorithm == ALGORITHM_MYERS => SETTLE_BY_MYERS else => SETTLE_BY_CHOSEN_ALGORITHM
    let mut stack = [(0, old_count, 0, new_count, first_settling)]
    let mut stack_size = 1
    let mut regions_popped = 0
    while stack_size > 0 {
        stack_size = stack_size - 1
        let (region_old_start, region_old_end, region_new_start, region_new_end, settling) = stack[stack_size]
        let mut old_start = region_old_start
        let mut old_end = region_old_end
        let mut new_start = region_new_start
        let mut new_end = region_new_end
        // the common head and tail are free
        while old_start < old_end && new_start < new_end && old_ids[old_start] == new_ids[new_start] {
            old_start = old_start + 1
            new_start = new_start + 1
        }
        while old_start < old_end && new_start < new_end && old_ids[old_end - 1] == new_ids[new_end - 1] {
            old_end = old_end - 1
            new_end = new_end - 1
        }
        regions_popped = regions_popped + 1
        let late = deadline > 0 && regions_popped % REGIONS_BETWEEN_CLOCK_READS == 0 && time.monotonic_ms() > deadline
        if late => { timed_out = true }
        let mut split = ()
        if old_start == old_end || new_start == new_end || timed_out => ()
        else if settling == SETTLE_BY_MYERS => {
            let halves = find_middle_snake(old_ids, new_ids, old_start, old_end, new_start, new_end, deadline)
            if halves == PAST_DEADLINE => { timed_out = true } else => { split = halves }
        } else if algorithm == ALGORITHM_PATIENCE => { split = split_by_patience(old_ids, new_ids, old_start, old_end, new_start, new_end, id_bound) }
        else => { split = split_by_histogram(old_ids, new_ids, old_start, old_end, new_start, new_end, id_bound) }
        if split == () || split == PAST_DEADLINE => {
            if settling == SETTLE_BY_CHOSEN_ALGORITHM && !timed_out && old_start < old_end && new_start < new_end && split == () => {
                // no anchor: Myers settles it
                let region = (old_start, old_end, new_start, new_end, SETTLE_BY_MYERS)
                if stack_size < len(stack) => { stack = col.set(stack, stack_size, region) } else => { stack = stack + [region] }
                stack_size = stack_size + 1
            } else => {
                for i in old_start..old_end { old_marks = col.set(old_marks, i, CHANGED) }
                for j in new_start..new_end { new_marks = col.set(new_marks, j, CHANGED) }
            }
        } else => {
            // a list of sub-regions, pushed last first so the first is settled first
            let mut part = len(split) - 1
            while part >= 0 {
                let (part_old_start, part_old_end, part_new_start, part_new_end) = split[part]
                let region = (part_old_start, part_old_end, part_new_start, part_new_end, settling)
                if stack_size < len(stack) => { stack = col.set(stack, stack_size, region) } else => { stack = stack + [region] }
                stack_size = stack_size + 1
                part = part - 1
            }
        }
    }
    { ca: old_marks, cb: new_marks, timed_out: timed_out }
}

// Myers' middle snake over the old side's `old_start..old_end` and the
// new side's `new_start..new_end` (no common head or tail): the two
// regions either side of it, or `PAST_DEADLINE`, or () when nothing is
// common. The rounds run in `run_snake_rounds`, which the JIT compiles
// (no allocation, clock or `len` in it); the clock is read here
// between batches of 16 to 256 rounds, each about the reach lists' length
// in work, so the copy a call makes of them is paid for and the deadline
// is seen within a millisecond or two.
fn find_middle_snake(old_ids: [Int], new_ids: [Int], old_start: Int, old_end: Int, new_start: Int, new_end: Int, deadline: Int | Float) -> [(Int, Int, Int, Int)] | String | () = {
    let old_count = old_end - old_start
    let new_count = new_end - new_start
    let round_limit = (old_count + new_count + 1) / 2
    let center = round_limit
    let reach_length = 2 * round_limit + 2
    let length_difference = old_count - new_count
    let forward_checks_overlap = if length_difference % 2 != 0 => 1 else => 0
    let first_batch = clamp(reach_length, SMALLEST_ROUND_BATCH, LARGEST_ROUND_BATCH)
    let mut state = run_snake_rounds(old_ids, new_ids, old_start, new_start, old_count, new_count, center, reach_length, length_difference, forward_checks_overlap,
        col.filled(reach_length, -1), col.filled(reach_length, -1), 0, round_limit, first_batch, 0, 0, 0, 0)
    while state[SNAKE_STATUS] == SNAKE_SEARCHING {
        if deadline > 0 && time.monotonic_ms() > deadline => return PAST_DEADLINE
        let round = state[SNAKE_ROUND]
        // about the reach lists' length in work, between 16 and 256 rounds
        let batch = clamp(reach_length / (2 * round + 1), SMALLEST_ROUND_BATCH, LARGEST_ROUND_BATCH)
        state = run_snake_rounds(old_ids, new_ids, old_start, new_start, old_count, new_count, center, reach_length, length_difference, forward_checks_overlap,
            state[SNAKE_FORWARD_REACH], state[SNAKE_BACKWARD_REACH], round, round_limit, batch,
            state[SNAKE_FORWARD_LOW_TRIM], state[SNAKE_FORWARD_HIGH_TRIM], state[SNAKE_BACKWARD_LOW_TRIM], state[SNAKE_BACKWARD_HIGH_TRIM])
    }
    if state[SNAKE_STATUS] == SNAKE_MET => regions_beside_split(old_start, old_end, new_start, new_end, state[SNAKE_X], state[SNAKE_Y]) else => ()
}

// Rounds `first_round` up to `first_round + batch` (at most
// `round_limit`) of the forward and backward searches: `(status, x, y,
// round, forward low trim, forward high trim, backward low trim, backward
// high trim, forward reach, backward reach)` (the `SNAKE_` positions).
// Status 0 is more rounds to go (from `round`), 1 the snake met at
// (x, y), 2 no overlap found. A reach list holds, for each diagonal
// (offset by `center`), how far along the old side its search got; a
// trim narrows the diagonals searched once one runs off a side. Written
// without `&&` and `||`, which the JIT refuses: nested ifs and
// integer flags instead.
fn run_snake_rounds(old_ids: [Int], new_ids: [Int], old_start: Int, new_start: Int, old_count: Int, new_count: Int, center: Int, reach_length: Int, length_difference: Int, forward_checks_overlap: Int,
    forward_reach_given: [Int], backward_reach_given: [Int], first_round: Int, round_limit: Int, batch: Int,
    forward_low_trim_given: Int, forward_high_trim_given: Int, backward_low_trim_given: Int, backward_high_trim_given: Int) -> (Int, Int, Int, Int, Int, Int, Int, Int, [Int], [Int]) = {
    let mut forward_reach = forward_reach_given
    let mut backward_reach = backward_reach_given
    if first_round == 0 => {
        forward_reach = col.set(forward_reach, center + 1, 0)
        backward_reach = col.set(backward_reach, center + 1, 0)
    }
    let mut forward_low_trim = forward_low_trim_given
    let mut forward_high_trim = forward_high_trim_given
    let mut backward_low_trim = backward_low_trim_given
    let mut backward_high_trim = backward_high_trim_given
    let mut round = first_round
    let mut last_round = if first_round + batch < round_limit => first_round + batch else => round_limit
    let mut status = 0
    let mut met_x = 0
    let mut met_y = 0
    while round < last_round {
        let mut diagonal = 0 - round + forward_low_trim
        while diagonal <= round - forward_high_trim {
            let slot = center + diagonal
            let mut down = 0
            if diagonal == 0 - round => { down = 1 } else => {
                if diagonal != round => { if forward_reach[slot - 1] < forward_reach[slot + 1] => { down = 1 } }
            }
            let mut x = if down == 1 => forward_reach[slot + 1] else => forward_reach[slot - 1] + 1
            let mut y = x - diagonal
            let run = count_common_forward(old_ids, new_ids, old_start + x, new_start + y, old_start + old_count, new_start + new_count)
            x = x + run
            y = y + run
            forward_reach = col.set(forward_reach, slot, x)
            if x > old_count => { forward_high_trim = forward_high_trim + 2 }
            else if y > new_count => { forward_low_trim = forward_low_trim + 2 }
            else if forward_checks_overlap == 1 => {
                let backward_slot = center + length_difference - diagonal
                if backward_slot >= 0 => { if backward_slot < reach_length => { if backward_reach[backward_slot] != -1 => {
                    if x >= old_count - backward_reach[backward_slot] => {
                        status = 1
                        met_x = x
                        met_y = y
                        diagonal = round + 2
                    }
                } } }
            }
            diagonal = diagonal + 2
        }
        let mut back_diagonal = if status == 0 => 0 - round + backward_low_trim else => round + 2
        while back_diagonal <= round - backward_high_trim {
            let slot = center + back_diagonal
            let mut down = 0
            if back_diagonal == 0 - round => { down = 1 } else => {
                if back_diagonal != round => { if backward_reach[slot - 1] < backward_reach[slot + 1] => { down = 1 } }
            }
            let mut back_x = if down == 1 => backward_reach[slot + 1] else => backward_reach[slot - 1] + 1
            let mut back_y = back_x - back_diagonal
            let run = count_common_backward(old_ids, new_ids, old_start + old_count - 1 - back_x, new_start + new_count - 1 - back_y, old_start, new_start)
            back_x = back_x + run
            back_y = back_y + run
            backward_reach = col.set(backward_reach, slot, back_x)
            if back_x > old_count => { backward_high_trim = backward_high_trim + 2 }
            else if back_y > new_count => { backward_low_trim = backward_low_trim + 2 }
            else if forward_checks_overlap == 0 => {
                let forward_slot = center + length_difference - back_diagonal
                if forward_slot >= 0 => { if forward_slot < reach_length => { if forward_reach[forward_slot] != -1 => {
                    let x = forward_reach[forward_slot]
                    if x >= old_count - back_x => {
                        status = 1
                        met_x = x
                        met_y = center + x - forward_slot
                        back_diagonal = round + 2
                    }
                } } }
            }
            back_diagonal = back_diagonal + 2
        }
        round = round + 1
        if status != 0 => { last_round = round }
    }
    if status == 0 => { if round >= round_limit => { status = 2 } }
    (status, met_x, met_y, round, forward_low_trim, forward_high_trim, backward_low_trim, backward_high_trim, forward_reach, backward_reach)
}

// How many elements the two lists share going up from `old_at` and
// `new_at`, before `old_end` and `new_end`.
fn count_common_forward(old_ids: [Int], new_ids: [Int], old_at: Int, new_at: Int, old_end: Int, new_end: Int) -> Int = {
    let mut count = 0
    let mut going = 1
    while going == 1 {
        if old_at + count < old_end => {
            if new_at + count < new_end => {
                if old_ids[old_at + count] == new_ids[new_at + count] => { count = count + 1 } else => { going = 0 }
            } else => { going = 0 }
        } else => { going = 0 }
    }
    count
}

// How many elements the two lists share going down from `old_at` and
// `new_at`, not below `old_start` and `new_start`.
fn count_common_backward(old_ids: [Int], new_ids: [Int], old_at: Int, new_at: Int, old_start: Int, new_start: Int) -> Int = {
    let mut count = 0
    let mut going = 1
    while going == 1 {
        if old_at - count >= old_start => {
            if new_at - count >= new_start => {
                if old_ids[old_at - count] == new_ids[new_at - count] => { count = count + 1 } else => { going = 0 }
            } else => { going = 0 }
        } else => { going = 0 }
    }
    count
}

// The regions either side of a split at (x, y) from the region's start;
// () when the split would not make either smaller.
fn regions_beside_split(old_start: Int, old_end: Int, new_start: Int, new_end: Int, x: Int, y: Int) -> [(Int, Int, Int, Int)] | () = {
    if (x == 0 && y == 0) || (old_start + x == old_end && new_start + y == new_end) => ()
    else => [(old_start, old_start + x, new_start, new_start + y), (old_start + x, old_end, new_start + y, new_end)]
}

// Patience: the elements once in each region, matched in the longest
// increasing run (patience sorting) are the anchors; the answer is the
// regions between them. () when none is unique in both.
fn split_by_patience(old_ids: [Int], new_ids: [Int], old_start: Int, old_end: Int, new_start: Int, new_end: Int, id_bound: Int) -> [(Int, Int, Int, Int)] | () = {
    let old_count = old_end - old_start
    let new_count = new_end - new_start
    let (old_local, new_local, local_bound) = number_region_elements(old_ids, new_ids, old_start, old_end, new_start, new_end, id_bound)
    let (pair_count, pair_old_places, pair_new_places) = find_unique_pairs(old_local, new_local, old_count, new_count,
        col.filled(local_bound, 0), col.filled(local_bound, 0), col.filled(local_bound, 0), col.filled(local_bound, 0), col.filled(new_count, 0), col.filled(new_count, 0))
    if pair_count == 0 => return ()
    let (pile_count, pile_tops, back_links) = longest_increasing_run(pair_old_places, pair_count, col.filled(pair_count, 0), col.filled(pair_count, -1))
    // the run, back to front
    let mut anchors = []
    let mut pair = pile_tops[pile_count - 1]
    while pair >= 0 {
        anchors = anchors + [(old_start + pair_old_places[pair], new_start + pair_new_places[pair])]
        pair = back_links[pair]
    }
    regions_between_anchors(old_start, old_end, new_start, new_end, col.reverse(anchors))
}

// The elements once in `old_local` and once in `new_local`, in the new
// side's order: `(pair_count, old_places, new_places)`, the first
// `pair_count` of the two lists their places. Allocation-free for the
// JIT: the count and place lists are given.
fn find_unique_pairs(old_local: [Int], new_local: [Int], old_count: Int, new_count: Int, old_counts_given: [Int], old_last_place_given: [Int], new_counts_given: [Int], new_last_place_given: [Int], old_places_given: [Int], new_places_given: [Int]) -> (Int, [Int], [Int]) = {
    let mut old_counts = old_counts_given
    let mut old_last_place = old_last_place_given
    let mut new_counts = new_counts_given
    let mut new_last_place = new_last_place_given
    let mut old_places = old_places_given
    let mut new_places = new_places_given
    let mut place = 0
    while place < old_count {
        let element = old_local[place]
        old_counts = col.set(old_counts, element, old_counts[element] + 1)
        old_last_place = col.set(old_last_place, element, place)
        place = place + 1
    }
    place = 0
    while place < new_count {
        let element = new_local[place]
        if element >= 0 => {
            new_counts = col.set(new_counts, element, new_counts[element] + 1)
            new_last_place = col.set(new_last_place, element, place)
        }
        place = place + 1
    }
    let mut pair_count = 0
    place = 0
    while place < new_count {
        let element = new_local[place]
        if element >= 0 => { if new_counts[element] == 1 => { if old_counts[element] == 1 => {
            old_places = col.set(old_places, pair_count, old_last_place[element])
            new_places = col.set(new_places, pair_count, place)
            pair_count = pair_count + 1
        } } }
        place = place + 1
    }
    (pair_count, old_places, new_places)
}

// The longest increasing run of `places[0..place_count]`: patience
// sorting's piles (`pile_tops`, each pile's top) with back links.
// `(pile_count, pile_tops, back_links)`.
fn longest_increasing_run(places: [Int], place_count: Int, pile_tops_given: [Int], back_links_given: [Int]) -> (Int, [Int], [Int]) = {
    let mut pile_tops = pile_tops_given
    let mut back_links = back_links_given
    let mut pile_count = 0
    let mut index = 0
    while index < place_count {
        let place = places[index]
        // the leftmost pile whose top is past this place
        let mut low = 0
        let mut high = pile_count
        while low < high {
            let middle = (low + high) / 2
            if places[pile_tops[middle]] < place => { low = middle + 1 } else => { high = middle }
        }
        if low > 0 => { back_links = col.set(back_links, index, pile_tops[low - 1]) }
        pile_tops = col.set(pile_tops, low, index)
        if low == pile_count => { pile_count = pile_count + 1 }
        index = index + 1
    }
    (pile_count, pile_tops, back_links)
}

// The regions between matched anchors `(old place, new place)` (in
// order), each anchor one equal element: the gaps before, between and
// after them.
fn regions_between_anchors(old_start: Int, old_end: Int, new_start: Int, new_end: Int, anchors: [(Int, Int)]) -> [(Int, Int, Int, Int)] = {
    let mut regions = []
    let mut old_at = old_start
    let mut new_at = new_start
    for (anchor_old, anchor_new) in anchors {
        if anchor_old > old_at || anchor_new > new_at => { regions = regions + [(old_at, anchor_old, new_at, anchor_new)] }
        old_at = anchor_old + 1
        new_at = anchor_new + 1
    }
    if old_end > old_at || new_end > new_at => { regions = regions + [(old_at, old_end, new_at, new_end)] }
    regions
}

// A region's elements numbered for flat Int lists: `(old_local,
// new_local, local_bound)`, the old side's, the new side's (-1 for an
// element the old side lacks), every number below `local_bound`. A
// region large against `id_bound` keeps the interned numbers (a slice);
// a small one numbers its own, so the lists indexed by them stay its
// size.
fn number_region_elements(old_ids: [Int], new_ids: [Int], old_start: Int, old_end: Int, new_start: Int, new_end: Int, id_bound: Int) -> ([Int], [Int], Int) = {
    let old_count = old_end - old_start
    let new_count = new_end - new_start
    if old_count * SMALL_REGION_FACTOR >= id_bound => return (col.slice(old_ids, old_start, old_end), col.slice(new_ids, new_start, new_end), id_bound)
    let mut old_local = col.filled(old_count, 0)
    let mut new_local = col.filled(new_count, -1)
    let mut local_numbers = #{}
    let mut local_bound = 0
    for place in 0..old_count {
        let element = old_ids[old_start + place]
        let number = map_get(local_numbers, element)
        if number == () => {
            local_numbers = map_set(local_numbers, element, local_bound)
            old_local = col.set(old_local, place, local_bound)
            local_bound = local_bound + 1
        } else => { old_local = col.set(old_local, place, number) }
    }
    for place in 0..new_count { new_local = col.set(new_local, place, map_get(local_numbers, new_ids[new_start + place]) ?? -1) }
    (old_local, new_local, local_bound)
}

// Histogram (Git's): the run common to both regions whose rarest element
// is least common in the old side, the longest such; the regions either
// side of it. () when no element of the new side occurs in the old at
// most LONGEST_ANCHOR_CHAIN times. `id_bound` bounds the elements: a
// region large against it indexes flat Int lists by element, a small one
// numbers its own elements first.
fn split_by_histogram(old_ids: [Int], new_ids: [Int], old_start: Int, old_end: Int, new_start: Int, new_end: Int, id_bound: Int) -> [(Int, Int, Int, Int)] | () = {
    let old_count = old_end - old_start
    let new_count = new_end - new_start
    let (old_local, new_local, local_bound) = number_region_elements(old_ids, new_ids, old_start, old_end, new_start, new_end, id_bound)
    let (best_old, best_new, best_length, best_rarity) = scan_histogram(old_local, new_local, old_count, new_count,
        col.filled(local_bound, 0), col.filled(local_bound, -1), col.filled(old_count, -1), LONGEST_ANCHOR_CHAIN)
    if best_length == 0 || best_rarity > LONGEST_ANCHOR_CHAIN => return ()
    let run_old_start = old_start + best_old
    let run_new_start = new_start + best_new
    let left = if run_old_start > old_start || run_new_start > new_start => [(old_start, run_old_start, new_start, run_new_start)] else => []
    let right = if old_end > run_old_start + best_length || new_end > run_new_start + best_length => [(run_old_start + best_length, old_end, run_new_start + best_length, new_end)] else => []
    left + right
}

// Histogram's scan over local element numbers (`old_local`, `new_local`;
// -1 in `new_local` for an element the old side lacks), given zeroed
// `counts`, `first_place` and `next_place` to fill: the best run `(old
// start, new start, length, rarest count)`. Allocation-free so the JIT
// compiles it.
fn scan_histogram(old_local: [Int], new_local: [Int], old_count: Int, new_count: Int, counts_given: [Int], first_place_given: [Int], next_place_given: [Int], longest_chain: Int) -> (Int, Int, Int, Int) = {
    let mut counts = counts_given
    let mut first_place = first_place_given
    let mut next_place = next_place_given
    // each element's count in the old side, and its places as a chain, first first
    let mut place = old_count - 1
    while place >= 0 {
        let element = old_local[place]
        next_place = col.set(next_place, place, first_place[element])
        first_place = col.set(first_place, element, place)
        counts = col.set(counts, element, counts[element] + 1)
        place = place - 1
    }
    let mut best_old = -1
    let mut best_new = -1
    let mut best_length = 0
    let mut best_rarity = longest_chain + 1
    let mut new_at = 0
    while new_at < new_count {
        let element = new_local[new_at]
        let mut next_new_at = new_at + 1
        let mut old_at = -1
        if element >= 0 => { if counts[element] > 0 => { if counts[element] <= best_rarity => { old_at = first_place[element] } } }
        while old_at >= 0 {
            // the run through (old_at, new_at), out to both sides
            let before = count_common_backward(old_local, new_local, old_at - 1, new_at - 1, 0, 0)
            let from_here = 1 + count_common_forward(old_local, new_local, old_at + 1, new_at + 1, old_count, new_count)
            let run_start = old_at - before
            let run_length = before + from_here
            // the run's rarest element in the old side
            let mut rarity = counts[element]
            let mut offset = 0
            while offset < run_length {
                let count = counts[old_local[run_start + offset]]
                if count < rarity => { rarity = count }
                offset = offset + 1
            }
            // rarer wins; as rare, longer; as long, nearer the middle
            // (the halves even)
            let off_middle = 2 * run_start + run_length - old_count
            let best_off_middle = 2 * best_old + best_length - old_count
            let distance = if off_middle < 0 => 0 - off_middle else => off_middle
            let best_distance = if best_off_middle < 0 => 0 - best_off_middle else => best_off_middle
            let mut better = 0
            if rarity < best_rarity => { better = 1 } else => {
                if rarity == best_rarity => {
                    if run_length > best_length => { better = 1 } else => { if run_length == best_length => { if distance < best_distance => { better = 1 } } }
                }
            }
            if better == 1 => {
                best_old = run_start
                best_new = new_at - before
                best_length = run_length
                best_rarity = rarity
            }
            if new_at + from_here > next_new_at => { next_new_at = new_at + from_here }
            old_at = next_place[old_at]
        }
        new_at = next_new_at
    }
    (best_old, best_new, best_length, best_rarity)
}

/// The marks read as opcodes: `[#{ tag, a0, a1, b0, b1 }]`, `tag`
/// `"equal"`, `"delete"`, `"insert"` or `"replace"`, half-open ranges.
share fn change_marks_to_opcodes(old_marks: [Int], new_marks: [Int]) -> [Map] = {
    let old_count = len(old_marks)
    let new_count = len(new_marks)
    let mut opcodes = []
    let mut old_at = 0
    let mut new_at = 0
    while old_at < old_count || new_at < new_count {
        let old_from = old_at
        let new_from = new_at
        if old_at < old_count && new_at < new_count && old_marks[old_at] == UNCHANGED && new_marks[new_at] == UNCHANGED => {
            while old_at < old_count && new_at < new_count && old_marks[old_at] == UNCHANGED && new_marks[new_at] == UNCHANGED {
                old_at = old_at + 1
                new_at = new_at + 1
            }
            opcodes = opcodes + [{ tag: OPCODE_EQUAL, a0: old_from, a1: old_at, b0: new_from, b1: new_at }]
        } else => {
            while old_at < old_count && old_marks[old_at] == CHANGED { old_at = old_at + 1 }
            while new_at < new_count && new_marks[new_at] == CHANGED { new_at = new_at + 1 }
            if old_at == old_from && new_at == new_from => {
                // marks out of step (never from diff_interned_sequences): what is left, replaced
                old_at = old_count
                new_at = new_count
            }
            let tag = if old_at == old_from => OPCODE_INSERT else if new_at == new_from => OPCODE_DELETE else => OPCODE_REPLACE
            opcodes = opcodes + [{ tag: tag, a0: old_from, a1: old_at, b0: new_from, b1: new_at }]
        }
    }
    opcodes
}

/// Values interned as Ints, in one table for both lists: `(old_ids,
/// new_ids, count)`, `count` the distinct count. `key_of` makes each
/// value's comparison key.
share fn intern_sequences(old_values: [Any], new_values: [Any], key_of = ()) -> ([Int], [Int], Int) = {
    let mut ids = #{}
    let mut old_ids = col.filled(len(old_values), 0)
    let mut new_ids = col.filled(len(new_values), 0)
    let mut next_id = 0
    for (place, value) in enumerate(old_values) {
        let key = if key_of == () => value else => key_of(value)
        let id = map_get(ids, key)
        if id == () => {
            ids = map_set(ids, key, next_id)
            old_ids[place] = next_id
            next_id = next_id + 1
        } else => { old_ids[place] = id }
    }
    for (place, value) in enumerate(new_values) {
        let key = if key_of == () => value else => key_of(value)
        let id = map_get(ids, key)
        if id == () => {
            ids = map_set(ids, key, next_id)
            new_ids[place] = next_id
            next_id = next_id + 1
        } else => { new_ids[place] = id }
    }
    (old_ids, new_ids, next_id)
}

fn edit_count(marks) = sum(marks.ca) + sum(marks.cb)

test "each algorithm finds a shortest edit on small cases" {
    let cases = [
        ([1, 2, 3], [1, 2, 3], 0), ([], [1, 2], 2), ([1, 2], [], 2),
        ([1, 2, 3, 4], [1, 3, 4], 1), ([1, 2, 3], [4, 5, 6], 6),
        ([1, 2, 3, 1, 2, 3], [3, 2, 1, 3, 2, 1], 6),
    ]
    for (a, b, d) in cases {
        let r = diff_interned_sequences(a, b, "myers", 0)
        assert_eq(edit_count(r), d, show((a, b)))
        for algo in ["patience", "histogram"] {
            let s = diff_interned_sequences(a, b, algo, 0)
            assert(edit_count(s) >= d, algo)
        }
    }
}

test "opcodes cover both sides in order" {
    let r = diff_interned_sequences([1, 2, 3, 4, 5], [1, 9, 3, 5, 6], "myers", 0)
    let ops = change_marks_to_opcodes(r.ca, r.cb)
    assert_eq(map(ops, (o) => o.tag), ["equal", "replace", "equal", "delete", "equal", "insert"])
}

test "patience anchors on unique lines" {
    // the brace lines repeat; the unique lines anchor
    let a = [1, 9, 2, 9, 3]
    let b = [1, 9, 3, 9, 2, 9]
    let r = diff_interned_sequences(a, b, "patience", 0)
    assert_eq(sum(r.ca) - sum(r.cb), len(a) - len(b))
}
