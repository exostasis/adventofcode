const std = @import("std");
const Io = std.Io;
const helpers = @import("helpers.zig");

const Output = struct {
    linesToPatterns: std.AutoHashMap(usize, []u8),
    io: Io,
    allocator: std.mem.Allocator,

    pub fn init(io: Io, allocator: std.mem.Allocator) Output {
        return.{
            .io = io,
            .allocator = allocator,
            .linesToPatterns = std.AutoHashMap(usize, []u8).init(allocator)
        };
    }

    pub fn addLine(self: *Output, line: []u8, lineNumber: usize) !void {
        const pattern = try self.generatePattern(line);
        try self.linesToPatterns.put(lineNumber, pattern);
    }

    pub fn deint(self: *Output) void {
        self.linesToPatterns.clearAndFree();
    }

    fn generatePattern(self: *const Output, line: []u8) ![]u8 {

        var patternLength: usize = 1;
        while (patternLength < line.len) {
            const pattern = line[0..patternLength];
            
            if (try self.patternMatch(pattern, line)) {
                return pattern;
            }
            patternLength += 1;
        }

        return line;
    }

    fn patternMatch(self: *const Output, pattern: []u8, line: []u8) !bool {
        var tempPattern = try self.allocator.alloc(u8, pattern.len);
        defer self.allocator.free(tempPattern);
        for (0..tempPattern.len) |i| {
            tempPattern[i] = '?';
        }
        for (0..line.len) |checkIndex| {
            if (tempPattern[checkIndex % tempPattern.len] != line[checkIndex] and line[checkIndex] != '?') {
                if (tempPattern[checkIndex % tempPattern.len] != '?') {
                    return false;
                }
                tempPattern[checkIndex % tempPattern.len] = line[checkIndex];
            }
        }

        return true;
    }

    pub fn calculateMinimumInstructions(self: *const Output) usize {

        var totalInstructions: usize = 0;
        var instructionIterator = self.linesToPatterns.valueIterator();

        while (instructionIterator.next()) |instructions| {
            totalInstructions += instructions.len;
        }

        return totalInstructions;
    }
};

fn readInput(io: Io, gpa: std.mem.Allocator, oneBarcode: bool) !Output {
    const file = try Io.Dir.cwd().openFile(io, "inputDay4.txt", .{});
    defer file.close(io);

    var buffer: [4086]u8 = undefined;
    var file_reader = file.reader(io, &buffer);
    const reader_interface = &file_reader.interface;
    var output = Output.init(io, gpa);

    var lineNumber: usize = 1;
    var arrayBuffer = std.ArrayList(u8).empty; 
    defer arrayBuffer.deinit(gpa); 
    var writer = Io.Writer.Allocating.init(gpa); 
    defer writer.deinit();

    while (try reader_interface.takeDelimiter('\n')) |line| {
        if (line.len == 0) {
            continue;
        }

        if (oneBarcode) {
            try writer.writer.print("{s}", .{line});
        } else {
            try output.addLine(line, lineNumber);
            lineNumber += 1;
        }
    }

    if (oneBarcode) {
        const finalLine = writer.written();
        try output.addLine(finalLine, 1);
    }
    return output;
}

pub fn getMinimumInstructions(io: Io, gpa: std.mem.Allocator, oneBarcode: bool) !usize {
    var output = try readInput(io, gpa, oneBarcode);
    defer output.deint();

    return output.calculateMinimumInstructions();
}
