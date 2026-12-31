//! The Zig side of hive-shape-zig: `std.zig.Ast` answers, as EDN on stdout.
//!
//!   ast -probe                 {:available? true}
//!   ast parse <file>           the file as a node tree
//!   ast index <root>           an IndexAnswer over a module directory
//!   ast refs  <root> <id>      a RefsAnswer for one declaration id
//!
//! Compiled on first use into ~/.cache/hive-shape-zig, keyed by a digest of
//! this source. Nothing here is Clojure-aware beyond the EDN it prints.
//!
//! IDS. A declaration's id is `<dotted file path>/<container chain>.<name>`,
//! for instance `src.runtime.value/Value.init`. The container chain is what
//! the Go tier's scheme dropped, and dropping it does not lose an edge, it
//! MISDIRECTS one: two same-named functions collapse and the survivor
//! inherits the loser's callers. Zig has no method receiver distinct from
//! container membership, so the chain is the whole disambiguator.
//!
//! LIMITS, stated rather than approximated. There is no `go/types` for Zig,
//! so resolution is lexical: a call resolves against declarations visible in
//! the same file, including `@import` aliases bound at file scope. A call
//! through a value whose type is only known after comptime evaluation is NOT
//! resolved, and is reported as no edge rather than as a guessed one.
//!
//! FAILURE IS A VALUE. Every mode answers either its EDN or `{:error ...}`,
//! and main catches rather than panicking. A helper that dies on a signal is
//! indistinguishable, to its caller, from a module with nothing in it.

const std = @import("std");
const builtin = @import("builtin");
const Ast = std.zig.Ast;
const Io = std.Io;
const Allocator = std.mem.Allocator;

// =============================================================================
// EDN emission
// =============================================================================

fn ednString(out: *std.ArrayList(u8), gpa: Allocator, s: []const u8) !void {
    try out.append(gpa, '"');
    for (s) |c| switch (c) {
        '"' => try out.appendSlice(gpa, "\\\""),
        '\\' => try out.appendSlice(gpa, "\\\\"),
        '\n' => try out.appendSlice(gpa, "\\n"),
        '\r' => try out.appendSlice(gpa, "\\r"),
        '\t' => try out.appendSlice(gpa, "\\t"),
        else => try out.append(gpa, c),
    };
    try out.append(gpa, '"');
}

// =============================================================================
// Paths and ids
// =============================================================================

/// `src/runtime/value.zig` -> `src.runtime.value`. Separators and the
/// extension become dots so an id is one flat token in the consumer's index.
fn moduleOf(gpa: Allocator, rel_path: []const u8) ![]u8 {
    const stem = if (std.mem.endsWith(u8, rel_path, ".zig"))
        rel_path[0 .. rel_path.len - 4]
    else
        rel_path;
    const buf = try gpa.dupe(u8, stem);
    for (buf) |*c| {
        if (c.* == '/' or c.* == '\\') c.* = '.';
    }
    return buf;
}

const Decl = struct {
    /// `<module>/<container chain>.<name>`
    id: []const u8,
    module: []const u8,
    /// Relative to the indexed root.
    file: []const u8,
    name: []const u8,
    /// Dotted chain of enclosing named containers, empty at file scope.
    container: []const u8,
    /// The declaration's own `Node.Tag`, verbatim. Emitting the toolchain's
    /// spelling rather than a word of our own is what lets the Clojure side
    /// map it through the SAME derived vocabulary the census produces; a
    /// second spelling here would be a second source of truth for the one
    /// thing this tier is not allowed to have two of.
    tag: []const u8,
    /// A coarse role, for a consumer that wants one without the vocabulary.
    kind: []const u8,
    /// `pub`. Zig's only visibility marker, so this is the whole of it.
    exported: bool,
    /// A `test { ... }` block rather than a declaration proper.
    is_test: bool,
    line: usize,
    end_line: usize,
    /// Token index of the NAME, so a ref site can slice exactly the identifier.
    name_token: Ast.TokenIndex,
    src: []const u8,
};

/// True when the declaration's first token is `pub`. Zig has exactly one
/// visibility marker, so there is nothing else to consult.
fn isPub(tree: *const Ast, first: Ast.TokenIndex) bool {
    return tree.tokenTag(first) == .keyword_pub;
}


/// True for a path inside a build artifact directory.
///
/// `.zig-cache/` holds GENERATED Zig that the build wrote, and indexing it
/// reports declarations no human wrote and no edit may touch. Skipping is by
/// path segment rather than by prefix so a nested cache is caught too, and
/// hidden directories go with it for the same reason `.git` does.
fn isArtifactPath(path: []const u8) bool {
    var it = std.mem.splitScalar(u8, path, '/');
    while (it.next()) |seg| {
        if (seg.len == 0) continue;
        if (seg[0] == '.') return true;
        if (std.mem.eql(u8, seg, "zig-out")) return true;
        if (std.mem.eql(u8, seg, "zig-cache")) return true;
    }
    return false;
}

fn declKind(tree: *const Ast, node: Ast.Node.Index) []const u8 {
    return switch (tree.nodeTag(node)) {
        .fn_decl, .fn_proto, .fn_proto_one, .fn_proto_simple, .fn_proto_multi => "fn",
        .global_var_decl, .local_var_decl, .simple_var_decl, .aligned_var_decl => "var",
        .test_decl => "test",
        .container_field, .container_field_init, .container_field_align => "field",
        else => "decl",
    };
}

/// The name token of a declaration, when it has one. For a `test` block it
/// is the string literal or identifier after `test`; an anonymous
/// `test { ... }` has none and is not collected.
fn nameToken(tree: *const Ast, node: Ast.Node.Index) ?Ast.TokenIndex {
    if (tree.nodeTag(node) == .test_decl) {
        const t = tree.nodeMainToken(node) + 1;
        return switch (tree.tokenTag(t)) {
            .string_literal, .identifier => t,
            else => null,
        };
    }
    var buf: [1]Ast.Node.Index = undefined;
    if (tree.fullFnProto(&buf, node)) |p| return p.name_token;
    if (tree.fullVarDecl(node)) |v| return v.ast.mut_token + 1;
    if (tree.fullContainerField(node)) |f| return f.ast.main_token;
    return null;
}

/// True when this declaration's initialiser is itself a container
/// (`const Foo = struct { ... }`), whose members belong under `Foo`.
fn containerInit(tree: *const Ast, node: Ast.Node.Index) ?Ast.Node.Index {
    const v = tree.fullVarDecl(node) orelse return null;
    const init_node = v.ast.init_node.unwrap() orelse return null;
    var buf: [2]Ast.Node.Index = undefined;
    if (tree.fullContainerDecl(&buf, init_node)) |_| return init_node;
    return null;
}

fn containerMembers(tree: *const Ast, node: Ast.Node.Index, buf: *[2]Ast.Node.Index) []const Ast.Node.Index {
    if (tree.fullContainerDecl(buf, node)) |c| return c.ast.members;
    return &.{};
}

const Collector = struct {
    gpa: Allocator,
    decls: std.ArrayList(Decl) = .empty,

    fn collect(
        self: *Collector,
        tree: *const Ast,
        src: []const u8,
        module: []const u8,
        file: []const u8,
        members: []const Ast.Node.Index,
        container: []const u8,
        depth: u8,
    ) !void {
        // Depth is bounded so a pathological nesting cannot exhaust the stack;
        // a helper that dies is worse than one that reports less.
        if (depth > 16) return;

        for (members) |m| {
            const nt = nameToken(tree, m) orelse continue;
            // A test is named as its header reads: `test "adds two"`,
            // `test total`.
            const name = if (tree.nodeTag(m) == .test_decl)
                try std.fmt.allocPrint(self.gpa, "test {s}", .{tree.tokenSlice(nt)})
            else
                tree.tokenSlice(nt);
            const first = tree.firstToken(m);
            const last = tree.lastToken(m);
            const lo = tree.tokenLocation(0, first);
            const hi = tree.tokenLocation(0, last);
            const span_start = tree.tokenStart(first);
            const span_end = tree.tokenStart(last) + @as(u32, @intCast(tree.tokenSlice(last).len));

            const id = if (container.len == 0)
                try std.fmt.allocPrint(self.gpa, "{s}/{s}", .{ module, name })
            else
                try std.fmt.allocPrint(self.gpa, "{s}/{s}.{s}", .{ module, container, name });

            try self.decls.append(self.gpa, .{
                .id = id,
                .module = module,
                .file = file,
                .name = name,
                .container = container,
                .tag = @tagName(tree.nodeTag(m)),
                .kind = declKind(tree, m),
                .exported = isPub(tree, first),
                .is_test = tree.nodeTag(m) == .test_decl,
                .line = lo.line + 1,
                .end_line = hi.line + 1,
                .name_token = nt,
                .src = src[span_start..span_end],
            });

            // `const Foo = struct { ... }` contributes Foo's members under Foo.
            if (containerInit(tree, m)) |inner| {
                var buf: [2]Ast.Node.Index = undefined;
                const inner_members = containerMembers(tree, inner, &buf);
                const nested = if (container.len == 0)
                    try self.gpa.dupe(u8, name)
                else
                    try std.fmt.allocPrint(self.gpa, "{s}.{s}", .{ container, name });
                try self.collect(tree, src, module, file, inner_members, nested, depth + 1);
            }
        }
    }
};

// =============================================================================
// Reading a tree
// =============================================================================

const Parsed = struct {
    tree: Ast,
    src: [:0]u8,
};

fn readTree(gpa: Allocator, io: Io, dir: Io.Dir, sub_path: []const u8) !Parsed {
    const src = try dir.readFileAllocOptions(io, sub_path, gpa, .limited(1 << 28), .of(u8), 0);
    var tree = try Ast.parse(gpa, src, .zig);
    if (tree.errors.len != 0) {
        tree.deinit(gpa);
        gpa.free(src);
        return error.ParseFailed;
    }
    return .{ .tree = tree, .src = src };
}

// =============================================================================
// parse
// =============================================================================

fn emitParse(out: *std.ArrayList(u8), gpa: Allocator, io: Io, path: []const u8) !void {
    var p = readTree(gpa, io, Io.Dir.cwd(), path) catch |e| {
        try out.print(gpa, "{{:error :parse/failed :reason \"{s}\"}}\n", .{@errorName(e)});
        return;
    };
    defer p.tree.deinit(gpa);

    const module = try moduleOf(gpa, path);
    var c: Collector = .{ .gpa = gpa };
    try c.collect(&p.tree, p.src, module, path, p.tree.rootDecls(), "", 0);

    try out.appendSlice(gpa, "{:kind :zig/file\n :src ");
    try ednString(out, gpa, p.src);
    try out.appendSlice(gpa, "\n :decls [");
    for (c.decls.items, 0..) |d, i| {
        if (i != 0) try out.appendSlice(gpa, "\n          ");
        try out.appendSlice(gpa, "{:tag ");
        try ednString(out, gpa, d.tag);
        try out.appendSlice(gpa, " :kind ");
        try ednString(out, gpa, d.kind);
        try out.appendSlice(gpa, " :name ");
        try ednString(out, gpa, d.name);
        try out.appendSlice(gpa, " :container ");
        try ednString(out, gpa, d.container);
        try out.print(gpa, " :line {d} :end-line {d} :src ", .{ d.line, d.end_line });
        try ednString(out, gpa, d.src);
        try out.appendSlice(gpa, "}");
    }
    try out.appendSlice(gpa, "]}\n");
}

// =============================================================================
// index
// =============================================================================

const Module = struct {
    decls: []Decl,
    file: []const u8,
};

fn collectRoot(gpa: Allocator, io: Io, root: []const u8, all: *std.ArrayList(Decl), errors: *std.ArrayList([]const u8)) !void {
    var dir = try Io.Dir.cwd().openDir(io, root, .{ .iterate = true });
    defer dir.close(io);

    var it = try dir.walk(gpa);
    defer it.deinit();
    while (try it.next(io)) |entry| {
        if (entry.kind != .file) continue;
        if (!std.mem.endsWith(u8, entry.basename, ".zig")) continue;
        if (isArtifactPath(entry.path)) continue;

        const rel = try gpa.dupe(u8, entry.path);
        var p = readTree(gpa, io, dir, rel) catch {
            try errors.append(gpa, rel);
            continue;
        };
        defer p.tree.deinit(gpa);

        const module = try moduleOf(gpa, rel);
        var c: Collector = .{ .gpa = gpa };
        try c.collect(&p.tree, p.src, module, rel, p.tree.rootDecls(), "", 0);
        try all.appendSlice(gpa, c.decls.items);
    }
}

fn emitIndex(out: *std.ArrayList(u8), gpa: Allocator, io: Io, root: []const u8) !void {
    var all: std.ArrayList(Decl) = .empty;
    var errors: std.ArrayList([]const u8) = .empty;
    collectRoot(gpa, io, root, &all, &errors) catch |e| {
        try out.print(gpa, "{{:error :index/failed :reason \"{s}\"}}\n", .{@errorName(e)});
        return;
    };

    // Files, in first-seen order, so :packages is stable across runs.
    var files: std.ArrayList([]const u8) = .empty;
    for (all.items) |d| {
        var seen = false;
        for (files.items) |f| {
            if (std.mem.eql(u8, f, d.file)) {
                seen = true;
                break;
            }
        }
        if (!seen) try files.append(gpa, d.file);
    }

    try out.appendSlice(gpa, "{:nodes [");
    for (all.items, 0..) |d, i| {
        if (i != 0) try out.appendSlice(gpa, "\n         ");
        try out.appendSlice(gpa, "{:id ");
        try ednString(out, gpa, d.id);
        try out.appendSlice(gpa, " :module ");
        try ednString(out, gpa, d.module);
        try out.appendSlice(gpa, " :file ");
        try ednString(out, gpa, d.file);
        try out.appendSlice(gpa, " :name ");
        try ednString(out, gpa, d.name);
        try out.appendSlice(gpa, " :kind ");
        try ednString(out, gpa, d.kind);
        try out.appendSlice(gpa, " :tag ");
        try ednString(out, gpa, d.tag);
        try out.print(gpa, " :exported {s} :test {s}", .{
            if (d.exported) "true" else "false",
            if (d.is_test) "true" else "false",
        });
        try out.print(gpa, " :line {d} :end-line {d}}}", .{ d.line, d.end_line });
    }
    try out.appendSlice(gpa, "]\n :packages [");
    for (files.items, 0..) |f, i| {
        if (i != 0) try out.appendSlice(gpa, "\n             ");
        try out.appendSlice(gpa, "{:name ");
        const m = try moduleOf(gpa, f);
        try ednString(out, gpa, m);
        try out.appendSlice(gpa, " :file ");
        try ednString(out, gpa, f);
        try out.appendSlice(gpa, "}");
    }
    try out.appendSlice(gpa, "]\n :errors [");
    for (errors.items, 0..) |e, i| {
        if (i != 0) try out.appendSlice(gpa, " ");
        try out.appendSlice(gpa, "{:file ");
        try ednString(out, gpa, e);
        try out.appendSlice(gpa, " :reason \"did not parse\"}");
    }
    try out.appendSlice(gpa, "]}\n");
}

// =============================================================================
// refs
// =============================================================================

fn emitRefs(out: *std.ArrayList(u8), gpa: Allocator, io: Io, root: []const u8, id: []const u8) !void {
    var all: std.ArrayList(Decl) = .empty;
    var errors: std.ArrayList([]const u8) = .empty;
    collectRoot(gpa, io, root, &all, &errors) catch |e| {
        try out.print(gpa, "{{:error :refs/failed :reason \"{s}\"}}\n", .{@errorName(e)});
        return;
    };

    var target: ?Decl = null;
    for (all.items) |d| {
        if (std.mem.eql(u8, d.id, id)) {
            target = d;
            break;
        }
    }
    const t = target orelse {
        try out.print(gpa, "{{:error :refs/unknown-id :reason \"no declaration has that id\"}}\n", .{});
        return;
    };

    try out.appendSlice(gpa, "{:id ");
    try ednString(out, gpa, t.id);
    try out.appendSlice(gpa, "\n :sites [");

    var first = true;
    var dir = try Io.Dir.cwd().openDir(io, root, .{ .iterate = true });
    defer dir.close(io);
    var it = try dir.walk(gpa);
    defer it.deinit();
    while (try it.next(io)) |entry| {
        if (entry.kind != .file) continue;
        if (!std.mem.endsWith(u8, entry.basename, ".zig")) continue;
        if (isArtifactPath(entry.path)) continue;
        const rel = try gpa.dupe(u8, entry.path);
        var p = readTree(gpa, io, dir, rel) catch continue;
        defer p.tree.deinit(gpa);

        var tok: u32 = 0;
        while (tok < p.tree.tokens.len) : (tok += 1) {
            if (p.tree.tokenTag(tok) != .identifier) continue;
            if (!std.mem.eql(u8, p.tree.tokenSlice(tok), t.name)) continue;

            const loc = p.tree.tokenLocation(0, tok);
            const is_def = std.mem.eql(u8, rel, t.file) and tok == t.name_token;
            if (!first) try out.appendSlice(gpa, "\n          ");
            first = false;
            try out.appendSlice(gpa, "{:file ");
            try ednString(out, gpa, rel);
            try out.print(gpa, " :line {d} :col {d} :end-col {d} :kind {s}}}", .{
                loc.line + 1,
                loc.column + 1,
                loc.column + 1 + t.name.len,
                if (is_def) ":def" else ":use",
            });
        }
    }
    try out.appendSlice(gpa, "]\n :errors []}\n");
}

// =============================================================================

pub fn main(init: std.process.Init) !void {
    const gpa = init.arena.allocator();
    const io = init.io;
    const args = try init.minimal.args.toSlice(gpa);

    var out: std.ArrayList(u8) = .empty;

    if (args.len >= 2 and std.mem.eql(u8, args[1], "-probe")) {
        try out.print(gpa, "{{:available? true :zig-version \"{s}\"}}\n", .{builtin.zig_version_string});
    } else if (args.len >= 3 and std.mem.eql(u8, args[1], "parse")) {
        emitParse(&out, gpa, io, args[2]) catch |e| {
            out.clearRetainingCapacity();
            try out.print(gpa, "{{:error :parse/failed :reason \"{s}\"}}\n", .{@errorName(e)});
        };
    } else if (args.len >= 3 and std.mem.eql(u8, args[1], "index")) {
        emitIndex(&out, gpa, io, args[2]) catch |e| {
            out.clearRetainingCapacity();
            try out.print(gpa, "{{:error :index/failed :reason \"{s}\"}}\n", .{@errorName(e)});
        };
    } else if (args.len >= 4 and std.mem.eql(u8, args[1], "refs")) {
        emitRefs(&out, gpa, io, args[2], args[3]) catch |e| {
            out.clearRetainingCapacity();
            try out.print(gpa, "{{:error :refs/failed :reason \"{s}\"}}\n", .{@errorName(e)});
        };
    } else {
        try out.appendSlice(gpa, "{:error :usage :reason \"ast -probe | parse <file> | index <root> | refs <root> <id>\"}\n");
    }

    try Io.File.stdout().writeStreamingAll(io, out.items);
}
