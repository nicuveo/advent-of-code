const std = @import("std");
const aoc = @import("aoc");
const Io = std.Io;
const Allocator = std.mem.Allocator;
const ArrayList = std.ArrayList;

pub fn run(init: std.process.Init, input: []const u8) !void {
    const gpa = init.gpa;
    std.log.info("part 1: {d}", .{try part1(gpa, input)});
}

fn part1(gpa: Allocator, input: []const u8) !usize {
    var lines = std.mem.splitSequence(u8, input, "\n");
    var values = try ArrayList(usize).initCapacity(gpa, 100);
    defer values.deinit(gpa);
    while (lines.next()) |line| {
        if (line.len > 0) {
            const value = std.fmt.parseUnsigned(usize, line, 10) catch {
                return DayError.NotANumber;
            };
            try aoc.insertSorted(usize, gpa, &values, value);
        }
    }
    var current: usize = 0;
    var amount: usize = 0;
    var commons = [_]Group{
        .{ .value = 0, .amount = 0 },
        .{ .value = 0, .amount = 0 },
        .{ .value = 0, .amount = 0 },
    };
    for (values.items) |val| {
        if (val != current) {
            if (amount > 0) {
                var candidate: Group = .{
                    .value = current,
                    .amount = amount,
                };
                check_candidate(&commons, &candidate);
            }
            current = val;
            amount = 0;
        } else {
            amount += 1;
        }
    }
    if (amount > 0) {
        var candidate: Group = .{
            .value = current,
            .amount = amount,
        };
        check_candidate(&commons, &candidate);
    }
    var result: usize = 1;
    for (commons) |c| {
        result *= c.value;
    }
    return result;
}

fn check_candidate(commons: *[3]Group, candidate: *Group) void {
    for (commons) |*c| {
        if (candidate.amount > c.amount) {
            std.mem.swap(Group, c, candidate);
        }
    }
}

const Group = struct {
    value: usize,
    amount: usize,
};

const DayError = error{
    NotANumber,
};

test "part1" {
    const example = "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76";
    try std.testing.expectEqual(186276, try part1(std.testing.allocator, example));
}
