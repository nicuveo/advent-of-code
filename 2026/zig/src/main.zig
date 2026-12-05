const std = @import("std");
const aoc = @import("aoc");
const Io = std.Io;

pub fn main(init: std.process.Init) !void {
    const arena: std.mem.Allocator = init.arena.allocator();
    const args = try init.minimal.args.toSlice(arena);

    for (args[1..]) |arg| {
        const day = std.fmt.parseUnsigned(u8, arg, 10) catch {
            return DayError.NotANumber;
        };
        switch (day) {
            1 => try run(init, day, @import("./day01.zig")),
            else => return DayError.NotAValidDay,
        }
    }
}

fn run(init: std.process.Init, day: u8, mod: type) !void {
    const dir = std.Io.Dir;
    const input_dir = try dir.cwd().openDir(init.io, "../input", .{});
    var filename: [5]u8 = undefined;
    _ = try std.mem.print(&filename, "{d:02}.in", .{day});
    const input = try input_dir.readFileAlloc(init.io, &filename, init.gpa, .unlimited);
    defer init.gpa.free(input);
    try mod.run(init, input);
}

const DayError = error{
    NotANumber,
    NotAValidDay,
};

test {
    std.testing.refAllDecls(@This());
}

// test "simple test" {
//     const gpa = std.testing.allocator;
//     var list: std.ArrayList(i32) = .empty;
//     defer list.deinit(gpa); // Try commenting this out and see if zig detects the memory leak!
//     try list.append(gpa, 42);
//     try std.testing.expectEqual(@as(i32, 42), list.pop());
// }

// test "fuzz example" {
//     try std.testing.fuzz({}, testOne, .{});
// }

// fn testOne(context: void, smith: *std.testing.Smith) !void {
//     _ = context;
//     // Try command `zig build test --fuzz -Doptimize=ReleaseFast` to see if it manages to fail this test case!
//
//     const gpa = std.testing.allocator;
//     var list: std.ArrayList(u8) = .empty;
//     defer list.deinit(gpa);
//     while (!smith.eos()) switch (smith.value(enum { add_data, dup_data })) {
//         .add_data => {
//             const slice = try list.addManyAsSlice(gpa, smith.value(u4));
//             smith.bytes(slice);
//         },
//         .dup_data => {
//             if (list.items.len == 0) continue;
//             if (list.items.len > std.math.maxInt(u32)) return error.SkipZigTest;
//             const len = smith.valueRangeAtMost(u32, 1, @min(32, list.items.len));
//             const off = smith.valueRangeAtMost(u32, 0, @intCast(list.items.len - len));
//             try list.appendSlice(gpa, list.items[off..][0..len]);
//             try std.testing.expectEqualSlices(
//                 u8,
//                 list.items[off..][0..len],
//                 list.items[list.items.len - len ..],
//             );
//         },
//     };
// }

// Stdout is for the actual output of your application, for example if you
// are implementing gzip, then only the compressed bytes should be sent to
// stdout, not any debugging messages.
// var stdout_buffer: [1024]u8 = undefined;
// var stdout_file_writer: Io.File.Writer = .init(.stdout(), io, &stdout_buffer);
// const stdout_writer = &stdout_file_writer.interface;
//
// try zig.printAnotherMessage(stdout_writer);
//
// try stdout_writer.flush(); // Don't forget to flush!
