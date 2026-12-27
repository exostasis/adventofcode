const std = @import("std");
const Io = std.Io;

const InnerDistanceMapType = std.AutoHashMapUnmanaged(u8, usize);
const DistanceMapType = std.AutoHashMap(u8, InnerDistanceMapType);
const ProgramPriorityMapType = std.AutoHashMap(u8, []const u8);

fn buildMap(pattern: []const u8, gpa: std.mem.Allocator) !DistanceMapType {
    var distanceMap = DistanceMapType.init(gpa);

    for (pattern, 0..) |marker, index| {
        const markerMapEntry = try distanceMap.getOrPut(marker);
        if (!markerMapEntry.found_existing) {
            markerMapEntry.value_ptr.* = InnerDistanceMapType.empty;
        }
        var markerMap = markerMapEntry.value_ptr;

        for (pattern[(index+1)..], (index+1)..) |next, nextIndex| {
            const distanceToNext = nextIndex - index;
            const toMarkerMapEntry = try markerMap.getOrPut(gpa, next);
            if (toMarkerMapEntry.found_existing) {
                std.debug.print("Found existing value for {c} -> {c}\n", .{marker, next});
            }
            toMarkerMapEntry.value_ptr.* = distanceToNext;

            const nextToMarkerMapEntry = try distanceMap.getOrPut(next);
            if (!nextToMarkerMapEntry.found_existing) {
                nextToMarkerMapEntry.value_ptr.* = InnerDistanceMapType.empty;
            }
            var reverseToMarkerMap = nextToMarkerMapEntry.value_ptr;
            const reverseToMarkerMapEntry = try reverseToMarkerMap.getOrPut(gpa, marker);
            if (reverseToMarkerMapEntry.found_existing) {
                std.debug.print("Found existing map for reverse {c} -> {c}\n", .{next, marker});
            }

            reverseToMarkerMapEntry.value_ptr.* = 6 - distanceToNext;
        }
    }

    return distanceMap;
}

fn readProgram(io: Io, gpa: std.mem.Allocator) ![]const u8 {

    const file = try Io.Dir.cwd().openFile(io, "inputDay2.txt", .{});
    defer file.close(io);

    var buffer: [4086]u8 = undefined;
    var file_reader = file.reader(io, &buffer);
    const reader_interface = &file_reader.interface;

    var program: ?[]u8 = null;
    while (try reader_interface.takeDelimiter('\n')) |line| {
        if (line.len == 0) {
            continue;
        }

        program = try gpa.dupe(u8, line);
    }

    return program.?;
}

pub fn calculateDistance(io: Io, gpa: std.mem.Allocator, pattern: []const u8) !usize {

    const program = try readProgram(io, gpa);
    defer gpa.free(program);
    var distanceMap = try buildMap(pattern, gpa);
    var totalDistance: usize = 0;

    const firstCharacter: u8 = 'r';
    var currentMap = distanceMap.get(firstCharacter).?;
    defer {
        var it = distanceMap.iterator();
        while (it.next()) |next| {
            next.value_ptr.deinit(gpa);
        }
        distanceMap.deinit();
    }
    
    var previousMarker = firstCharacter;
    for (program) |marker| {
        var distance: usize = 6;
        if (marker != previousMarker) {
            distance = currentMap.get(marker).?;
        }
        totalDistance += distance;
        currentMap = distanceMap.get(marker).?;
        previousMarker = marker;
    }

    return totalDistance;
}

pub fn calculateMaximumDistance(io: Io, gpa: std.mem.Allocator, pattern: []const u8) !usize {
    const program = try readProgram(io, gpa);
    defer gpa.free(program);
    var distancePriorityMap = try generateProgramPriorityMap(pattern, gpa);
    defer {
        var iterator = distancePriorityMap.iterator();
        while (iterator.next()) |priority| {
            gpa.free(priority.value_ptr.*);
        }
        distancePriorityMap.deinit();
    }
    var availableProgramCharactersMap = std.AutoHashMap(u8, usize).init(gpa);
    defer availableProgramCharactersMap.deinit();

    const firstCharacter: u8 = 'r';
 
    var previousMarker = firstCharacter;
    var newProgram: []u8 = try gpa.alloc(u8, program.len);
    defer gpa.free(newProgram);

    for (program) |marker| {
        const characterCountEntry = try availableProgramCharactersMap.getOrPut(marker);
        if (!characterCountEntry.found_existing) {
            characterCountEntry.value_ptr.* = 0;
        }

        characterCountEntry.value_ptr.* += 1;
    }

    var found = true;
    var newProgramIndex: usize = 0;
    while (found) {
        found = false;
        const nextCharacterPriorities = distancePriorityMap.get(previousMarker).?;

        for (nextCharacterPriorities) |nextCharacterChoice| {
            const characterCount = availableProgramCharactersMap.get(nextCharacterChoice);
            if (characterCount == null) {
                continue;
            }
            if (characterCount.? != 0) {
                previousMarker = nextCharacterChoice;
                newProgram[newProgramIndex] = nextCharacterChoice;
                const availableProgramCharactersMapEntry = try availableProgramCharactersMap.getOrPut(nextCharacterChoice);
                availableProgramCharactersMapEntry.value_ptr.* -= 1;
                found = true;
                newProgramIndex += 1;
                break;
            }
        }
    }

    var distanceMap = try buildMap(pattern, gpa);
    defer {
        var it = distanceMap.iterator();
        while (it.next()) |next| {
            next.value_ptr.deinit(gpa);
        }
        distanceMap.deinit();
    }

    previousMarker = firstCharacter;
    var currentMap = distanceMap.get(firstCharacter).?;
    var totalDistance: usize = 0;
    
    for (newProgram) |marker| {
        var distance: usize = 6;
        if (marker != previousMarker) {
            distance = currentMap.get(marker).?;
        }
        totalDistance += distance;
        currentMap = distanceMap.get(marker).?;
        previousMarker = marker;
    }

    return totalDistance;
}

fn generateProgramPriorityMap(pattern: []const u8, gpa: std.mem.Allocator) !ProgramPriorityMapType {
    var programPriorityMap = ProgramPriorityMapType.init(gpa);

    for (pattern, 0..) |marker, index| {
        const markerPriorityEntry = try programPriorityMap.getOrPut(marker);
        if (markerPriorityEntry.found_existing) {
            std.debug.print("Got same marker\n", .{});
        }

        var priorities = try std.mem.concat(gpa, u8, &.{pattern[index..index+1], pattern[0..index], pattern[index+1..]});
        std.mem.reverse(u8, priorities[index+1..]);
        if (index != 0) {
            std.mem.reverse(u8, priorities[1..index+1]);
        }

        markerPriorityEntry.value_ptr.* = priorities;
    }

    return programPriorityMap;
}
