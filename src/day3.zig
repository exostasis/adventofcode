const std = @import("std");
const Io = std.Io;
const CoordType = struct {
    x: usize,
    y: usize,

    pub fn adjacent(self: *const CoordType, other: CoordType) bool {
        return (self.x != other.x and self.y == other.y) or (self.x == other.x and self.y != other.y);
    }

    pub fn distance(self: *const CoordType, other: CoordType) f64 {
        return std.math.pow(f64, std.math.pow(f64, @as(f64, @floatFromInt(other.x)) - @as(f64, @floatFromInt(self.x)), 2.0) + std.math.pow(f64, @as(f64, @floatFromInt(other.y)) - @as(f64, @floatFromInt(self.y)), 2.0), 1.0 / 2.0);
    }
};
const TreeInputType = struct { Trees: std.Deque(CoordType), Map: [][]u8 };
const GraphEdge = struct { to: usize, weight: f64 };

const Square = struct {
    points: [4]usize,

    pub fn init(a: usize, b: usize, c: usize, d: usize) Square {
        var points: [4]usize = .{ a, b, c, d };
        std.mem.sort(usize, &points, {}, std.sort.asc(usize));
        return .{ .points = points };
    }
};

const Graph = struct {
    allocator: std.mem.Allocator,
    adj: std.AutoHashMap(usize, std.ArrayList(GraphEdge)),

    pub fn init(allocator: std.mem.Allocator) Graph {
        return .{ .allocator = allocator, .adj = std.AutoHashMap(usize, std.ArrayList(GraphEdge)).init(allocator) };
    }

    pub fn addEdge(self: *Graph, u: usize, v: usize, weight: f64) !void {
        if (u == v) {
            return;
        }

        const uNode = try self.adj.getOrPut(u);
        if (!uNode.found_existing) {
            uNode.value_ptr.* = .empty;
        }

        try uNode.value_ptr.append(self.allocator, .{ .to = v, .weight = weight });

        const vNode = try self.adj.getOrPut(v);
        if (!vNode.found_existing) {
            vNode.value_ptr.* = .empty;
        }

        try vNode.value_ptr.append(self.allocator, .{ .to = u, .weight = weight });
    }

    pub fn removeNode(self: *Graph, u: usize) void {
        if (self.getNeighbors(u)) |neighbors| {
            for (neighbors.items) |neighbor| {
                var neighborNeighbors = self.getNeighbors(neighbor.to).?;
                for (neighborNeighbors.items, 0..) |edge, index| {
                    if (edge.to == u) {
                        _ = neighborNeighbors.swapRemove(index);
                        break;
                    }
                }
            }
            neighbors.clearAndFree(self.allocator);
        }
    }

    pub fn deinit(self: *Graph) void {
        var interator = self.adj.valueIterator();
        while (interator.next()) |next| {
            next.deinit(self.allocator);
        }
        self.adj.deinit();
    }

    pub fn getNeighbors(self: *Graph, u: usize) ?*std.ArrayList(GraphEdge) {
        return self.adj.getPtr(u);
    }

    pub fn nodes(self: *Graph) std.AutoHashMap(usize, std.ArrayList(GraphEdge)).KeyIterator {
        return self.adj.keyIterator();
    }

    pub fn findEdge(self: *Graph, u: usize, v: usize) ?GraphEdge {
        const neighbors = self.adj.get(u) orelse return null;

        for (neighbors.items) |neighbor| {
            if (neighbor.to == v) {
                return neighbor;
            }
        }

        return null;
    }
};

fn readInput(io: Io, gpa: std.mem.Allocator, allowRotation: bool) !Graph {
    const file = try Io.Dir.cwd().openFile(io, "inputDay3.txt", .{});
    defer file.close(io);

    var buffer: [4086]u8 = undefined;
    var file_reader = file.reader(io, &buffer);
    const reader_interface = &file_reader.interface;

    var rows = std.Deque([]u8).empty;
    defer rows.deinit(gpa);
    var rowIndex: usize = 0;
    var trees = std.Deque(CoordType).empty;
    defer trees.deinit(gpa);
    while (try reader_interface.takeDelimiter('\n')) |line| {
        if (line.len == 0) {
            continue;
        }

        for (line, 0..) |spot, column| {
            if (spot == '#') {
                try trees.pushBack(gpa, .{ .x = column, .y = rowIndex });
            }
        }

        rowIndex += 1;
    }

    var id: usize = 0;
    var treesArray = try gpa.alloc(CoordType, trees.len);
    defer gpa.free(treesArray);
    var treeInput = Graph.init(gpa);
    while (trees.popFront()) |currentTree| {
        treesArray[id] = currentTree;
        id += 1;
    }

    for (0..(treesArray.len)) |currentIndex| {
        for (currentIndex + 1..(treesArray.len)) |nextIndex| {
            const currentTree = treesArray[currentIndex];
            const nextTree = treesArray[nextIndex];
            if (!allowRotation and !currentTree.adjacent(nextTree)) {
                continue;
            }
            const distance = currentTree.distance(nextTree);
            try treeInput.addEdge(currentIndex, nextIndex, distance);
        }
    }

    return treeInput;
}

pub fn findSquares(io: Io, gpa: std.mem.Allocator, allowRotation: bool) !usize {
    var treeInput = try readInput(io, gpa, allowRotation);
    defer {
        treeInput.deinit();
    }

    var squares: usize = 0;
    var nodesIterator = treeInput.nodes();
    var seen = std.AutoHashMap(Square, void).init(gpa);
    defer seen.clearAndFree();

    while (nodesIterator.next()) |currentTree| {
        const firstTreeNeighbors = treeInput.getNeighbors(currentTree.*) orelse continue;
        for (firstTreeNeighbors.items) |neighbor1| {
            const secondTreeNeighbors = treeInput.getNeighbors(neighbor1.to) orelse continue;
            for (secondTreeNeighbors.items) |neighbor2| {
                if (neighbor2.to != currentTree.* and neighbor2.weight == neighbor1.weight) {
                    const thirdTreeNeighbors = treeInput.getNeighbors(neighbor2.to) orelse continue;
                    for (thirdTreeNeighbors.items) |neighbor3| {
                        if (neighbor3.to != neighbor1.to and neighbor3.to != currentTree.* and neighbor3.weight == neighbor2.weight) {
                            const fourthNeighbors = treeInput.getNeighbors(neighbor3.to) orelse continue;
                            for (fourthNeighbors.items) |neightbor4| {
                                const square = Square.init(currentTree.*, neighbor1.to, neighbor2.to, neighbor3.to);
                                if (neightbor4.to == currentTree.* and neightbor4.weight == neighbor3.weight and !seen.contains(square)) {
                                    if (allowRotation) {
                                        const diagonal1 = treeInput.findEdge(currentTree.*, neighbor2.to) orelse continue;
                                        const diagonal2 = treeInput.findEdge(neighbor1.to, neighbor3.to) orelse continue;
                                        if (diagonal1.weight != diagonal2.weight) {
                                            continue;
                                        }
                                    }
                                    try seen.put(square, {});
                                    squares += 1;
                                }
                            }
                        }
                    }
                }
            }
        }

        treeInput.removeNode(currentTree.*);
        seen.clearRetainingCapacity();
    }

    return squares;
}
