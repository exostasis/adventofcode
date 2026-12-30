const std = @import("std");
const Io = std.Io;

const CommandType = enum { Append, Multiply, Divide, Replace, Octal, Backspace, None};

const Command = struct {
    type: CommandType,
    operand1: ?usize,
    operand2: ?usize,

    pub fn parseCommand(input: []u8) !Command {
        // std.debug.print("Parsing {s}\n", .{input});

        for (input, 0..) |character, index| {
            if (character == '[' or character == ']') {
                continue;
            }

            if (character == '*') {
                return .{
                    .type = CommandType.Multiply,
                    .operand1 = try std.fmt.parseInt(usize, input[index+1..input.len-1], 10),
                    .operand2 = null
                };
            }

            if (character == '/') {
                return .{
                    .type = CommandType.Divide,
                    .operand1 = try std.fmt.parseInt(usize, input[index+1..input.len-1], 10),
                    .operand2 = null
                };
            }

            if (std.ascii.isDigit(character)) {
                const dashIndex = std.mem.findAny(u8, input[index..], "-") orelse return .{
                        .type = CommandType.Append,
                        .operand1 = try std.fmt.parseInt(usize, input[index..input.len-1], 10),
                        .operand2 = null
                    };

                const operand1 = input[index..dashIndex+1];
                const operand2 = input[dashIndex+3..input.len-1];
                return .{
                    .type = CommandType.Replace,
                    .operand1 = try std.fmt.parseInt(usize, operand1, 10),
                    .operand2 = try std.fmt.parseInt(usize, operand2, 10)
                };
            }

            if (character == 'o') {
                return .{
                    .type = CommandType.Octal,
                    .operand1 = null,
                    .operand2 = null
                };
            }

            if (character == 'b') {
                return .{
                    .type = CommandType.Backspace,
                    .operand1 = null,
                    .operand2 = null
                };
            }
        }

        return error.InvalidCommand;
    }

    pub fn performOperation(self: *const Command, input: usize) usize {
        return switch (self.type) {
            CommandType.Append => input * 10 + self.operand1.?,
            CommandType.Divide => input / self.operand1.?,
            CommandType.Multiply => input * self.operand1.?,
            CommandType.Backspace => input / 10,
            CommandType.Replace => self.performReplace(input),
            CommandType.Octal => self.performOctal(input),
            CommandType.None => 0,
        };
    }

    fn performReplace(self: *const Command, input: usize) usize {
        var newNumber: usize = 0;

        var temp = input;
        var place: usize = 1;
        if (input == 0 and self.operand1.? == 0) { 
            return self.operand2.?;
        }

        while (temp > 0) {
            const digit = temp % 10;
            temp /= 10;
            if (digit == self.operand1.?) {
                newNumber += place * self.operand2.?;
            } else {
                newNumber += place * digit;
            }

            place *= 10;
        }

        std.debug.print("The newNumber is {d} from {d} we replaced {d} with {d}\n", .{newNumber, input, self.operand1.?, self.operand2.?});
        return newNumber;
    }

    fn performOctal(_: Command, input: usize) usize {
        var newNumber: usize = 0;

        var temp = input;
        var place: usize = 1;

        while (temp > 0) {
            const digit = temp % 8;
            temp /= 8;
            newNumber += place * digit;
            place *= 10;
        }

        std.debug.print("The newNumber is {d} from {d}\n", .{newNumber, input});
        return newNumber;
    }
};

fn readInput(io: Io, gpa: std.mem.Allocator) !std.ArrayList(Command) {
    const file = try Io.Dir.cwd().openFile(io, "inputDay5.txt", .{});
    defer file.close(io);

    var buffer: [4086]u8 = undefined;
    var file_reader = file.reader(io, &buffer);
    const reader_interface = &file_reader.interface;
    var output = std.ArrayList(Command).empty;
    
    var writer = Io.Writer.Allocating.init(gpa); 
    defer writer.deinit();
    errdefer output.clearAndFree(gpa);

    while (try reader_interface.takeDelimiter(' ')) |line| {
        if (line.len == 0) {
            continue;
        }

        try output.append(gpa, try Command.parseCommand(line));
    }

    try output.append(gpa, .{.type = CommandType.None, .operand1 = null, .operand2 = null});
    return output;
}

pub fn sumPossibleValues(io: Io, gpa: std.mem.Allocator) !usize {
    var commands: std.ArrayList(Command) = try readInput(io, gpa);
    defer commands.clearAndFree(gpa);

    var seenNumbers = std.AutoHashMap(usize, void).init(gpa);
    defer seenNumbers.clearAndFree();

    for (0..commands.items.len-1) |i| {
        for (0..commands.items.len) |j| {
            for (0..commands.items.len) |k| {
                try seenNumbers.put(commands.items[k].performOperation(commands.items[j].performOperation(commands.items[i].performOperation(0))), {});
            }
        }
    }

    var sum: usize = 0;
    var keyIterator = seenNumbers.keyIterator();
    while (keyIterator.next()) |number| {
        sum += number.*;
    }

    return sum;
}
