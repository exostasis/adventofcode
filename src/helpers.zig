const std = @import("std");
const Io = std.Io;

pub fn pause(io: Io) !void {
    var buf: [1]u8 = undefined;
    var stdin_reader = Io.File.stdin().reader(io, &buf);
    _ = try stdin_reader.interface.takeByte();
}
