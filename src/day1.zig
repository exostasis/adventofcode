const std = @import("std");
const Io = std.Io;
const Map = std.AutoHashMap(i32, usize);

fn greaterThan(map: *const Map, a: i32, b: i32) std.math.Order {
    return std.math.order(map.get(a).?, map.get(b).?).invert();
}

fn lessThan(map: *const Map, a: i32, b: i32) std.math.Order {
    return std.math.order(map.get(a).?, map.get(b).?);
}

pub fn find3(io: Io, gpa: std.mem.Allocator, comptime invert: bool) ![3]i32  {
    const file = try Io.Dir.cwd().openFile(io, "inputDay1.txt", .{});
    defer file.close(io);

    var buffer: [4086]u8 = undefined;
    var file_reader = file.reader(io, &buffer);
    const reader_interface = &file_reader.interface;
    var top3: [3]i32 = .{ 0, 0, 0};

    var map = std.AutoHashMap(i32, usize).init(gpa);
    defer map.clearAndFree();
    var heap: std.PriorityQueue(i32, *const Map, if (invert) greaterThan else lessThan) = .initContext(&map);
    defer heap.clearAndFree(gpa);

    while (try reader_interface.takeDelimiter('\n')) |line| {
        if (line.len != 0) {
            const id = try std.fmt.parseInt(i32, line, 10);

            const entry = try map.getOrPut(id);
            if (!entry.found_existing) {
                entry.value_ptr.* = 0;
            }
            entry.value_ptr.* += 1;
        }
    }
   
    var iterator = map.iterator();
    while (iterator.next()) |entry| {
        try heap.push(gpa, entry.key_ptr.*);
    }

    for (0..3) |i| {
        if (heap.count() == 0) {
            break;
        }
        top3[i] = heap.pop().?;
    }

    return top3;
}
