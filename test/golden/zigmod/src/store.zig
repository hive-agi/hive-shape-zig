const std = @import("std");

pub const Order = struct {
    id: []const u8,
    total: u32,
};

/// An in-memory order store.
pub const Memory = struct {
    rows: std.StringHashMap(Order),

    pub fn init(gpa: std.mem.Allocator) Memory {
        return .{ .rows = std.StringHashMap(Order).init(gpa) };
    }

    pub fn deinit(self: *Memory) void {
        self.rows.deinit();
    }

    pub fn save(self: *Memory, order: Order) !void {
        try self.rows.put(order.id, order);
    }

    pub fn get(self: *Memory, id: []const u8) ?Order {
        return self.rows.get(id);
    }
};

/// A second store with the SAME method names as Memory. Their ids differ only
/// by container, which is what the id scheme exists to keep apart.
pub const Null = struct {
    pub fn init() Null {
        return .{};
    }

    pub fn save(self: *Null, order: Order) !void {
        _ = self;
        _ = order;
    }

    pub fn get(self: *Null, id: []const u8) ?Order {
        _ = self;
        _ = id;
        return null;
    }
};

pub fn total(order: Order) u32 {
    return order.total;
}
