const std = @import("std");
const Io = std.Io;

const adventofcode = @import("adventofcode");
const day1 = @import("day1.zig");
const day2 = @import("day2.zig");
const day3 = @import("day3.zig");
const day4 = @import("day4.zig");
const day5 = @import("day5.zig");

pub fn main(init: std.process.Init) !void {
    // Prints to stderr, unbuffered, ignoring potential errors.
    // const top3 = try day1.find3(init.io, init.gpa, true);
    // const bottom3 = try day1.find3(init.io, init.gpa, false);
    // std.debug.print("The top3 are {any}\n", .{top3[0] * top3[1] * top3[2]});
    // std.debug.print("The bottom3 are {any}\n", .{bottom3[0] * bottom3[1] * bottom3[2]});
    //
    // var distance = try day2.calculateDistance(init.io, init.gpa, "roygbv");
    // std.debug.print("The distance is {d}\n", .{distance});
    // distance = try day2.calculateMaximumDistance(init.io, init.gpa, "roygbv");
    // std.debug.print("The maximum distance is {d}\n", .{distance});
    //
    // var treeSquares = try day3.findSquares(init.io, init.gpa, false);
    // std.debug.print("There are {d} tree squares\n", .{treeSquares});
    // treeSquares = try day3.findSquares(init.io, init.gpa, true);
    // std.debug.print("There are {d} tree squares with rotation\n", .{treeSquares});

    // var minimalInstructions = try day4.getMinimumInstructions(init.io, init.gpa, false);
    // std.debug.print("Minimal instructions are {d}\n", .{minimalInstructions});
    // minimalInstructions = try day4.getMinimumInstructions(init.io, init.gpa, true);
    // std.debug.print("Minimal instructions are {d}\n", .{minimalInstructions});

    var sum = try day5.sumPossibleValues(init.io, init.gpa, 3);
    std.debug.print("Sum of all possible values for at most 3 operations is {d}\n", .{sum});
    sum = try day5.sumPossibleValues(init.io, init.gpa, null);
    std.debug.print("Sum of all possible values is {d}\n", .{sum});
}
