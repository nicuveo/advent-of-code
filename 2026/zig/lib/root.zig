const std = @import("std");
const Io = std.Io;
const Allocator = std.mem.Allocator;
const ArrayList = std.ArrayList;

pub fn insertSorted(comptime T: type, gpa: Allocator, vec: *ArrayList(T), item: T) Allocator.Error!void {
    const len = vec.items.len;
    if (len == 0) {
        try vec.append(gpa, item);
    } else {
        var delta = len / 4;
        var index = len / 2;
        while (vec.items[index] != item and delta > 0) {
            if (vec.items[index] > item) {
                index -= delta;
            } else {
                index += delta;
            }
            delta /= 2;
        }
        while (index > 0 and vec.items[index] > item) {
            index -= 1;
        }
        while (index < len and vec.items[index] < item) {
            index += 1;
        }
        try vec.insert(gpa, index, item);
    }
}

test insertSorted {
    const gpa = std.testing.allocator;
    var vec = try ArrayList(u32).initCapacity(gpa, 10);
    defer vec.deinit(gpa);

    for (1..10) |x| {
        try insertSorted(u32, gpa, &vec, @intCast(x));
    }
    try std.testing.expectEqualSlices(
        u32,
        &[_]u32{ 1, 2, 3, 4, 5, 6, 7, 8, 9 },
        vec.items,
    );

    vec.clearRetainingCapacity();
    for (1..10) |x| {
        try insertSorted(u32, gpa, &vec, 10 - @as(u32, @intCast(x)));
    }
    try std.testing.expectEqualSlices(
        u32,
        &[_]u32{ 1, 2, 3, 4, 5, 6, 7, 8, 9 },
        vec.items,
    );

    vec.clearRetainingCapacity();
    try insertSorted(u32, gpa, &vec, @intCast(1));
    try insertSorted(u32, gpa, &vec, @intCast(8));
    try insertSorted(u32, gpa, &vec, @intCast(4));
    try insertSorted(u32, gpa, &vec, @intCast(4));
    try insertSorted(u32, gpa, &vec, @intCast(8));
    try insertSorted(u32, gpa, &vec, @intCast(1));
    try std.testing.expectEqualSlices(
        u32,
        &[_]u32{ 1, 1, 4, 4, 8, 8 },
        vec.items,
    );
}
