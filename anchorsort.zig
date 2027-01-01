//! ANCHORSORT
//! Stable in-place O(n log n) merge sort, using O(1) words of space.
//! Three Tiers of merge-sort:
//! A(SMALL).   <= 8 mergeSmall
//! B(LARGE).   <= 64 mergeMedium
//! C.          > 64 merge
const std = @import("std");
/// Must be power of two >= log2(n)
const LARGE: usize = 64;
/// must be power of two, sqrt(LARGE)
const SMALL: usize = 8;

/// Bottom-up merge sort,
/// merge runs runs of length 1, 2, 4, 8 ...
pub fn anchorsort(
    comptime T: type,
    items: []T,
    comptime lessThan: fn (a: T, b: T) bool,
) void {
    // continuously divide the arrays until we cannot.
    // one array from [offset..end] other is from [0..mid]
    var mid: usize = 1;
    while (mid < items.len) : (mid *= 2) {
        var offset: usize = 0;
        while (offset < items.len) : (offset += 2 * mid) {
            const end = @min(offset + 2 * mid, items.len);
            const pair = items[offset..end];
            if (pair.len > mid)
                merge(T, pair, mid, lessThan);
        }
    }
}

/// Merges sorted runs [items[0..mid]] and [items[mid..]]
fn merge(
    comptime T: type,
    items: []T,
    mid: usize,
    comptime lessThan: fn (a: T, b: T) bool,
) void {
    if (mid <= LARGE)
        return mergeMedium(T, items, mid, lessThan);
    // Approximate merged order.
    rearrangeBlocks(T, LARGE, items, mid / LARGE, lessThan);
    // Fix up back -> front, everything after the current block
    // should be sorted.
    var i = items.len / LARGE;
    while (i > 0) {
        i -= 1;
        const next = i * LARGE + LARGE;
        const end = next + partitionPoint(
            T,
            items[next..],
            items[next - 1],
            lessThan,
        );
        mergeMedium(T, items[i * LARGE .. end], LARGE, lessThan);
    }
}

/// Left most run is LARGE.
fn mergeMedium(
    comptime T: type,
    items: []T,
    mid: usize,
    comptime lessThan: fn (a: T, b: T) bool,
) void {
    if (mid <= SMALL)
        return mergeSmall(T, items, mid, lessThan);
    rearrangeBlocks(T, SMALL, items, mid / SMALL, lessThan);
    var i = items.len / SMALL;
    while (i > 0) {
        i -= 1;
        mergeSmall(T, items[i * SMALL ..], SMALL, lessThan);
    }
}

/// Binary search.
fn partitionPoint(
    comptime T: type,
    items: []const T,
    value: T,
    comptime lessThan: fn (a: T, b: T) bool,
) usize {
    var left: usize = 0;
    var right: usize = items.len;

    while (left < right) {
        const mid = left + (right - left) / 2;
        if (lessThan(items[mid], value)) {
            left = mid + 1;
        } else {
            right = mid;
        }
    }
    return left;
}

/// Merges the left run of at most SMALL of a right run with any length.
fn mergeSmall(
    comptime T: type,
    items: []T,
    mid: usize,
    comptime lessThan: fn (a: T, b: T) bool,
) void {
    var out: usize = 0;
    var l: usize = 0;
    var r: usize = mid;
    var left_idx: [SMALL]u8 = undefined;
    var left_at: [SMALL]u8 = undefined;
    for (0..SMALL) |i| {
        left_idx[i] = @intCast(i);
        left_at[i] = @intCast(i);
    }
    while (l < mid) {
        // turns the slot number back into a position at or after 'out'
        const left = out +
            (@as(usize, left_idx[l]) -% out) % SMALL;
        // take from right if only strictly smaller.
        const take_right = r < items.len and
            lessThan(items[r], items[left]);
        const from = if (take_right) r else left;
        std.mem.swap(T, &items[out], &items[from]);
        const moved = left_at[out % SMALL];
        left_idx[moved] = @intCast(from % SMALL);
        left_at[from % SMALL] = moved;
        l += @intFromBool(!take_right);
        r += @intFromBool(take_right);
        out += 1;
    }
}

/// Blocks of size B ordered by their "anchors".
/// Left-run block's anchor is first (smallest) element.
/// A Right-run block's anchor is its last (largest) element.
fn rearrangeBlocks(
    comptime T: type,
    comptime B: usize,
    items: []T,
    left_blocks: usize,
    comptime lessThan: fn (a: T, b: T) bool,
) void {
    const whole_blocks = items.len / B;
    // In Each right-run block, swap larg est to front as anchor.
    for (left_blocks..whole_blocks) |i| {
        const start = i * B;
        if (lessThan(items[start], items[start + B - 1])) {
            std.mem.swap(T, &items[start], &items[start + B - 1]);
        }
    }
    // Sort the blocks by their anchor elements.
    for (left_blocks..whole_blocks) |i| {
        const start = sortIdx(T, B, items, left_blocks, i, lessThan);
        // ISSUE: This is meant to detect a cycle not yet processed,
        // but comparing element values does not reliably show that.
        // Can fail with duplicate keys,
        if (lessThan(items[i * B], items[start * B + 2])) {
            var to = start;
            while (to != i) {
                for (1..B) |j| {
                    std.mem.swap(
                        T,
                        &items[i * B + j],
                        &items[to * B + j],
                    );
                }
                to = sortIdx(T, B, items, left_blocks, to, lessThan);
            }
            to = start;
            while (to != i) {
                std.mem.swap(
                    T,
                    &items[i * B + 1],
                    &items[to * B + 1],
                );
                to = sortIdx(T, B, items, left_blocks, to, lessThan);
            }
        }
    }
    // Merge the two sorted sequences of anchors.
    // Results get parked in the second slot of successive blocks.
    var l: usize = 0;
    var r: usize = left_blocks;
    for (0..whole_blocks) |out| {
        const take_right = (l == left_blocks) or
            (r < whole_blocks and
                lessThan(items[r * B], items[l * B]));
        const from = if (take_right) r else l;
        std.mem.swap(
            T,
            &items[from * B],
            &items[out * B + 1],
        );
        l += @intFromBool(!take_right);
        r += @intFromBool(take_right);
    }
    // move anchors to the front and undo the first-last swaps.
    for (0..whole_blocks) |i| {
        const start = i * B;
        std.mem.swap(T, &items[start], &items[start + 1]);
        if (lessThan(items[start + B - 1], items[start])) {
            std.mem.swap(T, &items[start], &items[start + B - 1]);
        }
    }
}

fn sortIdx(
    comptime T: type,
    comptime B: usize,
    items: []const T,
    left_blocks: usize,
    i: usize,
    comptime lessThan: fn (a: T, b: T) bool,
) usize {
    if (i < left_blocks) {
        // find the insertion point among right-block anchors.
        var left: usize = left_blocks;
        var right: usize = items.len / B;
        while (left < right) {
            const mid = left + (right - left) / 2;
            if (lessThan(items[mid * B], items[i * B])) {
                left = mid + 1;
            } else {
                right = mid;
            }
        }
        return i + (left - left_blocks);
    } else {
        const i_r = i - left_blocks;
        var left: usize = 0;
        var right: usize = left_blocks;
        while (left < right) {
            const mid = left + (right - left) / 2;
            if (lessThan(items[i * B], items[mid * B])) {
                right = mid;
            } else {
                left = mid + 1;
            }
        }
        return i_r + left;
    }
}

pub fn main() void {
    var values = [_]i32{
        9, 3, 7, 1, 8, 2, 6, 4,
    };

    anchorsort(i32, &values, struct {
        fn lessThan(a: i32, b: i32) bool {
            return a < b;
        }
    }.lessThan);
    std.debug.print("{any}\n", .{values});
}

fn ascending(a: i32, b: i32) bool {
    return a < b;
}

fn descending(a: i32, b: i32) bool {
    return a > b;
}

test "sorts a small array" {
    var values = [_]i32{ 9, 3, 7, 1, 8, 2, 6, 4 };
    anchorsort(i32, &values, ascending);
    try std.testing.expectEqualSlices(i32, &.{ 1, 2, 3, 4, 6, 7, 8, 9 }, &values);
}

test "accepts a custom order" {
    var values = [_]i32{ 2, -5, 9, 0, 2 };
    anchorsort(i32, &values, descending);
    try std.testing.expectEqualSlices(i32, &.{ 9, 2, 2, 0, -5 }, &values);
}

test "handles empty and single-element slices" {
    var none = [_]i32{};
    anchorsort(i32, &none, ascending);

    var one = [_]i32{42};
    anchorsort(i32, &one, ascending);
    try std.testing.expectEqual(@as(i32, 42), one[0]);
}

const Card = struct {
    rank: u32,
    dealt: usize, // original position

    fn byRank(a: Card, b: Card) bool {
        return a.rank < b.rank;
    }
};

/// Sorted by rank, and equal ranks still in the order they were dealt.
fn expectStable(cards: []const Card) !void {
    for (1..cards.len) |i| {
        const a = cards[i - 1];
        const b = cards[i];
        try std.testing.expect(a.rank < b.rank or
            (a.rank == b.rank and a.dealt < b.dealt));
    }
}

// Lengths straddle the tier boundaries; few ranks means many ties.
test "stays stable across all three tiers" {
    var prng = std.Random.DefaultPrng.init(0x5eed);
    const random = prng.random();
    var buffer: [5000]Card = undefined;

    const lengths = [_]usize{ 16, 17, 24, 32, 128, 129, 256, 1000, 5000 };
    const rank_counts = [_]u32{ 1, 2, 10, 1000 };

    for (lengths) |len| {
        for (rank_counts) |ranks| {
            for (0..20) |_| {
                const cards = buffer[0..len];
                for (cards, 0..) |*card, i| {
                    card.* = .{ .rank = random.uintLessThan(u32, ranks), .dealt = i };
                }
                anchorsort(Card, cards, Card.byRank);
                try expectStable(cards);
            }
        }
    }
}
