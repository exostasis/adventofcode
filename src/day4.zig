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

        for (0..line.len) |characterIndex| {

            const pattern = line[0..characterIndex+1];
            if (try self.checkPermetations(pattern, line)) {
                std.debug.print("Found a match {s} for {s}\n", .{pattern, line});
                // try helpers.pause(self.io);
                return pattern;
            }
        }

        return "";
    }

    fn checkPermetations(self: *const Output, pattern: []u8, line: []u8) !bool {
        var tempPattern = try self.allocator.dupe(u8, pattern);
        defer self.allocator.free(tempPattern);

        const checkLine = try self.allocator.alloc(u8, line.len);
        defer self.allocator.free(checkLine);
        self.generateString(tempPattern, checkLine);
        if (self.findMatchWithReplacement(checkLine, line)) {
            return true;
        }

        const characterChoices = "roygbv";
        const firstReplaceIndex = std.mem.indexOf(u8, tempPattern, "?") orelse return false;
        for (characterChoices) |choice| {
            tempPattern[firstReplaceIndex] = choice;
            // std.debug.print("Trying {s} for {s}\n", .{tempPattern, line});
            if (try self.checkPermetations(tempPattern, line)) {
                return true;
            }
        }

        return false;
    }

    fn generateString(_: *const Output, pattern: []u8, copyBuffer: []u8) void {
        
        var currentSpot: usize = 0;
        while (currentSpot < copyBuffer.len) {
            const copyAmount = @min(copyBuffer.len-currentSpot, pattern.len);
            @memcpy(copyBuffer[currentSpot..][0..copyAmount], pattern[0..copyAmount]);
            currentSpot += pattern.len;
        }
    }

    fn findMatchWithReplacement(_: *const Output, checkLine: []u8, line: []u8) bool {
        // std.debug.print("Checking if {s} matches {s}\n", .{checkLine, line});
        for (0..line.len) |index| {
            if (checkLine[index] != line[index] and line[index] != '?') {
                return false;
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

fn readInput(io: Io, gpa: std.mem.Allocator) !Output {
    const file = try Io.Dir.cwd().openFile(io, "inputDay4.txt", .{});
    defer file.close(io);

    var buffer: [4086]u8 = undefined;
    var file_reader = file.reader(io, &buffer);
    const reader_interface = &file_reader.interface;
    var output = Output.init(io, gpa);

    var lineNumber: usize = 1;
    while (try reader_interface.takeDelimiter('\n')) |line| {
        if (line.len == 0) {
            continue;
        }

        try output.addLine(line, lineNumber);
        lineNumber += 1;
    }

    return output;
}

pub fn getMinimumInstructions(io: Io, gpa: std.mem.Allocator) !usize {
    var output = try readInput(io, gpa);
    defer output.deint();

    return output.calculateMinimumInstructions();
}
