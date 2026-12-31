const std = @import("std");
const store = @import("store.zig");

pub fn process(m: *store.Memory, order: store.Order) !u32 {
    try m.save(order);
    return store.total(order);
}

test "process saves and totals" {
    var m = store.Memory.init(std.testing.allocator);
    defer m.deinit();
    const got = try process(&m, .{ .id = "a", .total = 7 });
    try std.testing.expectEqual(@as(u32, 7), got);
}
