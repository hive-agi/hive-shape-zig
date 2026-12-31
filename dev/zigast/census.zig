//! Two questions about Zig's node vocabulary, and they are not the same question.
//!
//!   census -vocab          the DERIVED universe: every std.zig.Ast.Node.Tag,
//!                          obtained by REFLECTION over the toolchain's own
//!                          enum rather than by parsing Ast.zig as text. A new
//!                          Zig release therefore shows up as a new uncovered
//!                          kind on the next run, which a hand-written list
//!                          never would.
//!
//!   census <root>...       the corpus census: how often each tag actually
//!                          occurs, and in how many root declarations. This
//!                          RANKS work. It cannot scope it, because a corpus
//!                          reveals only what is used.
//!
//! Report both. The derived list scopes; the corpus prioritises.
//!
//! Output is EDN on stdout, so the Clojure side reads it without a parser.

const std = @import("std");
const builtin = @import("builtin");
const Ast = std.zig.Ast;
const Io = std.Io;

const Tag = Ast.Node.Tag;
const tag_fields = @typeInfo(Tag).@"enum".fields;

const Counts = struct {
    nodes: u64 = 0,
    decls: u64 = 0,
};

const Totals = struct {
    counts: [tag_fields.len]Counts = [_]Counts{.{}} ** tag_fields.len,
    files: u64 = 0,
    decls: u64 = 0,
    unparsed: u64 = 0,
};

fn emitVocab(out: *std.ArrayList(u8), gpa: std.mem.Allocator) !void {
    try out.print(gpa, "{{:zig-version \"{s}\"\n :count {d}\n :tags [", .{
        builtin.zig_version_string, tag_fields.len,
    });
    inline for (tag_fields, 0..) |f, i| {
        if (i != 0) try out.appendSlice(gpa, "\n        ");
        try out.print(gpa, "\"{s}\"", .{f.name});
    }
    try out.appendSlice(gpa, "]}\n");
}

/// Mark every tag whose node lies inside `node`'s token span.
///
/// Token-span containment rather than a typed child walk, deliberately: a
/// typed walk needs a per-tag case for every one of the 150-odd tags, which is
/// exactly the mapping this tool exists to inform and which therefore does not
/// exist yet. Containment needs no such knowledge and cannot go stale.
fn markSpan(tree: *const Ast, node: Ast.Node.Index, seen: *[tag_fields.len]bool) void {
    const lo = tree.firstToken(node);
    const hi = tree.lastToken(node);
    var i: u32 = 0;
    while (i < tree.nodes.len) : (i += 1) {
        const idx: Ast.Node.Index = @enumFromInt(i);
        if (tree.firstToken(idx) >= lo and tree.lastToken(idx) <= hi) {
            seen[@intFromEnum(tree.nodeTag(idx))] = true;
        }
    }
}

fn censusFile(
    gpa: std.mem.Allocator,
    io: Io,
    dir: Io.Dir,
    sub_path: []const u8,
    t: *Totals,
) !void {
    const src = dir.readFileAllocOptions(
        io,
        sub_path,
        gpa,
        .limited(1 << 28),
        .of(u8),
        0,
    ) catch {
        t.unparsed += 1;
        return;
    };
    defer gpa.free(src);

    var tree = Ast.parse(gpa, src, .zig) catch {
        t.unparsed += 1;
        return;
    };
    defer tree.deinit(gpa);

    if (tree.errors.len != 0) {
        t.unparsed += 1;
        return;
    }

    t.files += 1;
    t.decls += tree.rootDecls().len;

    // Every node in the file, by tag. The whole tree, not only root
    // declarations: a kind that appears only nested still blocks the
    // declaration containing it.
    var i: u32 = 0;
    while (i < tree.nodes.len) : (i += 1) {
        t.counts[@intFromEnum(tree.nodeTag(@enumFromInt(i)))].nodes += 1;
    }

    // Declaration attribution: how many root declarations a tag reaches. This
    // is the number that ranks, because a missing kind costs whole
    // declarations, not whole nodes.
    for (tree.rootDecls()) |decl| {
        var seen = [_]bool{false} ** tag_fields.len;
        markSpan(&tree, decl, &seen);
        for (seen, 0..) |hit, k| {
            if (hit) t.counts[k].decls += 1;
        }
    }
}

fn walkRoot(gpa: std.mem.Allocator, io: Io, root: []const u8, t: *Totals) !void {
    var dir = Io.Dir.cwd().openDir(io, root, .{ .iterate = true }) catch |e| {
        std.debug.print("cannot open {s}: {s}\n", .{ root, @errorName(e) });
        return;
    };
    defer dir.close(io);

    var it = try dir.walk(gpa);
    defer it.deinit();
    while (try it.next(io)) |entry| {
        if (entry.kind != .file) continue;
        if (!std.mem.endsWith(u8, entry.basename, ".zig")) continue;
        try censusFile(gpa, io, dir, entry.path, t);
    }
}

pub fn main(init: std.process.Init) !void {
    const gpa = init.arena.allocator();
    const io = init.io;
    const args = try init.minimal.args.toSlice(gpa);

    var out: std.ArrayList(u8) = .empty;

    if (args.len >= 2 and std.mem.eql(u8, args[1], "-vocab")) {
        try emitVocab(&out, gpa);
    } else if (args.len >= 2) {
        var t: Totals = .{};
        for (args[1..]) |root| try walkRoot(gpa, io, root, &t);

        try out.print(gpa, "{{:files {d}\n :declarations {d}\n :unparsed {d}\n :tags {{", .{
            t.files, t.decls, t.unparsed,
        });
        var first = true;
        inline for (tag_fields, 0..) |f, k| {
            if (t.counts[k].nodes != 0) {
                if (!first) try out.appendSlice(gpa, "\n         ");
                first = false;
                try out.print(gpa, "\"{s}\" {{:nodes {d} :decls {d}}}", .{
                    f.name, t.counts[k].nodes, t.counts[k].decls,
                });
            }
        }
        try out.appendSlice(gpa, "}}\n");
    } else {
        try out.appendSlice(gpa, "usage: census -vocab | census <root>...\n");
    }

    try Io.File.stdout().writeStreamingAll(io, out.items);
}
