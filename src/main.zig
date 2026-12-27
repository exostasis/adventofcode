const std = @import("std");
const Io = std.Io;

const adventofcode = @import("adventofcode");
const day2 = @import("day2.zig");

pub fn main(init: std.process.Init) !void {
    // Prints to stderr, unbuffered, ignoring potential errors.
    var distance = try day2.calculateDistance(init.io, init.gpa, "roygbv");
    std.debug.print("The distance is {d}\n", .{distance});
    distance = try day2.calculateMaximumDistance(init.io, init.gpa, "roygbv");
    std.debug.print("The maximum distance is {d}\n", .{distance});
}
