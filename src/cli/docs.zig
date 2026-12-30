//! `doxa docs`: the documentation this install came with, in the terminal and
//! without a network. The standard library's is read from `lib/std`, the
//! intrinsics' is the compiler's own, and the guides are the pages in
//! `lib/docs`.

const std = @import("std");
const builtin = @import("builtin");
const constants = @import("../common/constants.zig");
const install = @import("../install.zig");
const catalog = @import("../stdlib/catalog.zig");
const intrinsics = @import("../lsp/internal_methods.zig");
const reporting = @import("../utils/reporting.zig");
const guides = @import("guides.zig");
const markdown = @import("markdown.zig");
const Allocator = std.mem.Allocator;
const Writer = std.Io.Writer;

const usage = "usage: doxa docs [name] | doxa docs --search <words>";

pub fn command(init: std.process.Init, args: []const []const u8) u8 {
    const searching = args.len > 0 and std.mem.eql(u8, args[0], "--search");
    if (searching) {
        for (args[1..]) |arg| {
            if (std.mem.trim(u8, arg, " ").len > 0) break;
        } else return refuse("Error: doxa docs --search needs a word to look for ({s})\n", .{usage});
    } else if (args.len > 0 and std.mem.startsWith(u8, args[0], "-")) {
        return refuse("Error: unexpected argument '{s}' ({s})\n", .{ args[0], usage });
    } else if (args.len > 1) {
        return refuse("Error: doxa docs takes one name; use --search to look for words ({s})\n", .{usage});
    }
    const found = run(init, if (searching) null else if (args.len > 0) args[0] else "", args[@intFromBool(searching)..]) catch |err| {
        return refuse("Error: could not show the documentation: {s}\n", .{@errorName(err)});
    };
    return if (found) 0 else constants.EXIT_CODE_USAGE;
}

fn refuse(comptime fmt: []const u8, args: anytype) u8 {
    std.debug.print(fmt, args);
    return constants.EXIT_CODE_USAGE;
}

/// Shows `name`, everything there is when it is empty, or a search for `words`
/// when it is null. False when nothing was found, which has been reported.
fn run(init: std.process.Init, name: ?[]const u8, words: []const []const u8) !bool {
    const arena = init.arena.allocator();
    const io = init.io;
    const std_dir = try install.stdDir(io, arena);
    const library = catalog.load(arena, io, std_dir) catch |err| return missing(std_dir, err);
    const docs_dir = try install.docsDir(io, arena);
    const index_path = try std.fs.path.join(arena, &.{ docs_dir, "index.md" });
    const index = readPage(io, arena, index_path) catch |err| return missing(index_path, err);

    const stdout = std.Io.File.stdout();
    const terminal = stdout.isTty(io) catch false;
    if (terminal) stdout.enableAnsiEscapeCodes(io) catch {};

    var out: Writer.Allocating = .init(arena);
    var docs: Docs = .{
        .arena = arena,
        .io = io,
        .out = &out.writer,
        .page = .{ .allocator = arena, .out = &out.writer, .ansi = reporting.wantsAnsi(io, init.environ_map, stdout) },
        .library = library,
        .docs_dir = docs_dir,
        .guides = try guides.parse(arena, index),
    };
    const found = if (name) |given|
        if (given.len == 0 or std.mem.eql(u8, given, "std")) try docs.overview() else try docs.show(given)
    else
        try docs.search(words);
    if (found) try deliver(init, stdout, terminal, out.written());
    return found;
}

fn missing(path: []const u8, err: anyerror) anyerror {
    std.debug.print("Error: cannot read '{s}'; this Doxa install is incomplete\n", .{path});
    return err;
}

fn readPage(io: std.Io, arena: Allocator, path: []const u8) ![]const u8 {
    return std.Io.Dir.cwd().readFileAlloc(io, path, arena, .limited(16 * 1024 * 1024));
}

const Docs = struct {
    arena: Allocator,
    io: std.Io,
    out: *Writer,
    page: markdown.Page,
    library: catalog.Catalog,
    docs_dir: []const u8,
    guides: []const guides.Guide,

    /// Something a page or a list names.
    const Entry = struct { name: []const u8, about: []const u8 };

    fn overview(docs: *Docs) !bool {
        try docs.page.render(
            \\# Doxa documentation
            \\
            \\```
            \\doxa docs http               a module, and everything in it
            \\doxa docs http.readRequest   one function, method or type
            \\doxa docs @slice             an intrinsic
            \\doxa docs arrays             a guide
            \\doxa docs match              what the guides say about a keyword
            \\doxa docs control#defer      one section of a guide
            \\doxa docs --search timeout   everything that mentions a word
            \\```
            \\
            \\## Standard library
        );
        var names: Writer.Allocating = .init(docs.arena);
        for (docs.library.modules) |module| try names.writer.print("{s} ", .{module.name});
        try docs.page.paragraph(names.written(), "  ", "  ");
        try docs.out.writeByte('\n');
        try docs.page.heading("## Intrinsics");
        names.clearRetainingCapacity();
        for (intrinsics.all()) |info| try names.writer.print("@{s} ", .{info.name});
        try docs.page.paragraph(names.written(), "  ", "  ");
        try docs.out.writeByte('\n');
        try docs.page.heading("## Guides");
        var entries: std.ArrayList(Entry) = .empty;
        for (docs.guides) |guide| try entries.append(docs.arena, .{ .name = try docs.guideName(guide), .about = guide.summary });
        try docs.list(entries.items);
        return true;
    }

    /// A module and a guide may share a name; the guide then keeps its `.md`.
    fn guideName(docs: *Docs, guide: guides.Guide) ![]const u8 {
        if (docs.library.findModule(guide.name) == null) return guide.name;
        return std.fmt.allocPrint(docs.arena, "{s}.md", .{guide.name});
    }

    fn show(docs: *Docs, given: []const u8) !bool {
        if (given[0] == '@') {
            if (given.len == 1) {
                try docs.page.heading("# Intrinsics");
                try docs.out.writeByte('\n');
                try docs.list(try docs.intrinsicEntries());
                return true;
            }
            const info = intrinsics.find(given) orelse return unknown(given);
            return docs.showIntrinsic(info);
        }
        if (std.mem.indexOfScalar(u8, given, '#')) |hash| {
            const guide = docs.findGuide(given[0..hash]) orelse return unknown(given);
            return docs.showSection(guide, given[hash + 1 ..]);
        }
        if (std.mem.endsWith(u8, given, ".md")) {
            return docs.showGuide(docs.findGuide(given) orelse return unknown(given));
        }

        const name = if (std.mem.startsWith(u8, given, "std.")) given["std.".len..] else given;
        const dot = std.mem.indexOfScalar(u8, name, '.') orelse name.len;
        if (docs.library.findModule(name[0..dot])) |module| {
            if (dot == name.len) return docs.showModule(module);
            if (findDecl(module.decls, name[dot + 1 ..])) |decl| return docs.showDecl(module, decl);
        }
        if (docs.findGuide(name)) |guide| return docs.showGuide(guide);
        if (intrinsics.find(name)) |info| return docs.showIntrinsic(info);

        // A declaration named without its module.
        var matches: std.ArrayList(Entry) = .empty;
        var only: struct { module: *const catalog.Module, decl: *const catalog.Decl } = undefined;
        for (docs.library.modules) |*module| {
            var walk: Walk = .{ .decls = module.decls };
            while (walk.next()) |decl| {
                if (!std.mem.eql(u8, decl.name, name) and !std.mem.eql(u8, decl.short_name, name)) continue;
                only = .{ .module = module, .decl = decl };
                try matches.append(docs.arena, try docs.declEntry(module, decl));
            }
        }
        if (matches.items.len == 1) return docs.showDecl(only.module, only.decl);
        if (matches.items.len == 0) {
            // A keyword, which a guide has a section on: `match`, `defer`.
            for (docs.guides) |guide| {
                for (try markdown.sections(docs.arena, try docs.readGuide(guide))) |section| {
                    if (section.level == 1 or !headedBy(section.title, name)) continue;
                    try matches.append(docs.arena, .{ .name = try docs.sectionName(guide, section), .about = section.title });
                }
            }
            if (matches.items.len == 0) return unknown(given);
            if (matches.items.len == 1) return docs.show(matches.items[0].name);
        }
        try docs.page.heading(try std.fmt.allocPrint(docs.arena, "# {s}", .{name}));
        try docs.out.writeByte('\n');
        try docs.list(matches.items);
        return true;
    }

    fn unknown(given: []const u8) bool {
        std.debug.print(
            \\Error: nothing in the documentation is named '{s}'
            \\`doxa docs` lists what there is, and `doxa docs --search {s}` looks through all of it.
            \\
        , .{ given, std.mem.trimStart(u8, given, "@") });
        return false;
    }

    fn findGuide(docs: *Docs, given: []const u8) ?guides.Guide {
        const name = if (std.mem.endsWith(u8, given, ".md")) given[0 .. given.len - ".md".len] else given;
        for (docs.guides) |guide| if (std.ascii.eqlIgnoreCase(guide.name, name)) return guide;
        return null;
    }

    fn readGuide(docs: *Docs, guide: guides.Guide) ![]const u8 {
        const path = try std.fs.path.join(docs.arena, &.{ docs.docs_dir, guide.path });
        return readPage(docs.io, docs.arena, path) catch |err| return missing(path, err);
    }

    fn showGuide(docs: *Docs, guide: guides.Guide) !bool {
        try docs.page.render(try docs.readGuide(guide));
        return true;
    }

    /// A section with the ones below it.
    fn showSection(docs: *Docs, guide: guides.Guide, anchor: []const u8) !bool {
        const text = try docs.readGuide(guide);
        const all = try markdown.sections(docs.arena, text);
        for (all, 0..) |section, at| {
            if (!markdown.anchors(section.title, anchor)) continue;
            const end = for (all[at + 1 ..]) |later| {
                if (later.level <= section.level) break later.start;
            } else text.len;
            try docs.page.render(text[section.start..end]);
            return true;
        }
        std.debug.print("Error: the guide '{s}' has no section '{s}'. It has:\n", .{ guide.name, anchor });
        for (all) |section| std.debug.print("  {s}\n", .{try docs.sectionName(guide, section)});
        return false;
    }

    fn sectionName(docs: *Docs, guide: guides.Guide, section: markdown.Section) ![]const u8 {
        var name: Writer.Allocating = .init(docs.arena);
        try name.writer.print("{s}#", .{guide.name});
        try markdown.writeAnchor(&name.writer, section.title);
        return name.written();
    }

    fn showIntrinsic(docs: *Docs, info: anytype) !bool {
        try docs.page.render(try std.fmt.allocPrint(docs.arena, "# @{s}\n\n```\n{s}\n```\n\n{s}", .{
            info.name,
            try intrinsics.signature(docs.arena, info),
            intrinsics.documentation(info),
        }));
        try docs.alsoIn("methods", "", info.name);
        return true;
    }

    fn showModule(docs: *Docs, module: *const catalog.Module) !bool {
        try docs.page.render(try std.fmt.allocPrint(docs.arena, "# std.{s}\n\n```\nimport {s} from @std()\n```\n\n", .{ module.name, module.name }));
        try docs.out.writeByte('\n');
        var entries: std.ArrayList(Entry) = .empty;
        var walk: Walk = .{ .decls = module.decls };
        while (walk.next()) |decl| try entries.append(docs.arena, .{ .name = decl.name, .about = try docs.opening(decl.doc orelse "") });
        try docs.list(entries.items);
        try docs.alsoIn("stdlib", module.name, "");
        if (docs.findGuide(module.name)) |guide| {
            try docs.out.print("\nThere is also a guide of this name: doxa docs {s}\n", .{try docs.guideName(guide)});
        }
        return true;
    }

    /// Points to the section of `guide` headed `title`, or to the whole guide
    /// when `title` is empty and the guide mentions `@mention`.
    fn alsoIn(docs: *Docs, guide_name: []const u8, title: []const u8, mention: []const u8) !void {
        const guide = docs.findGuide(guide_name) orelse return;
        const text = try docs.readGuide(guide);
        if (title.len == 0) {
            const marked = try std.fmt.allocPrint(docs.arena, "@{s}", .{mention});
            if (std.mem.indexOf(u8, text, marked) == null) return;
            return docs.out.print("\nGuide: doxa docs {s}\n", .{try docs.guideName(guide)});
        }
        for (try markdown.sections(docs.arena, text)) |section| {
            if (!markdown.anchors(section.title, title)) continue;
            return docs.out.print("\nGuide, with examples: doxa docs {s}\n", .{try docs.sectionName(guide, section)});
        }
    }

    fn showDecl(docs: *Docs, module: *const catalog.Module, decl: *const catalog.Decl) !bool {
        const shape = switch (decl.kind) {
            .structure => try docs.publicShape(decl),
            .enumeration, .group => decl.source,
            else => decl.signature,
        };
        try docs.page.render(try std.fmt.allocPrint(docs.arena, "# std.{s}.{s}\n\n```\n{s}\n```\n\n{s}", .{
            module.name, decl.name, shape, decl.doc orelse "",
        }));
        if (decl.members.len > 0) {
            try docs.out.writeByte('\n');
            var entries: std.ArrayList(Entry) = .empty;
            for (decl.members) |*member| try entries.append(docs.arena, .{ .name = member.name, .about = try docs.opening(member.doc orelse "") });
            try docs.list(entries.items);
        }
        return true;
    }

    /// A struct's signature with the fields a program may use, and the comments
    /// above them.
    fn publicShape(docs: *Docs, decl: *const catalog.Decl) ![]const u8 {
        var fields: Writer.Allocating = .init(docs.arena);
        var lines = std.mem.splitScalar(u8, decl.source, '\n');
        var above: std.ArrayList([]const u8) = .empty;
        while (lines.next()) |line| {
            const text = std.mem.trim(u8, line, " \t");
            if (std.mem.startsWith(u8, text, "#") and !std.mem.startsWith(u8, text, "##")) {
                try above.append(docs.arena, line);
                continue;
            }
            defer above.clearRetainingCapacity();
            if (!std.mem.startsWith(u8, text, "public ")) continue;
            const rest = text["public ".len..];
            const colons = std.mem.indexOf(u8, rest, "::") orelse continue;
            if (std.mem.indexOfAny(u8, std.mem.trim(u8, rest[0..colons], " "), " (") != null) continue;
            for (above.items) |note| try fields.writer.print("{s}\n", .{note});
            try fields.writer.print("{s}\n", .{line});
        }
        if (fields.written().len == 0) return decl.signature;
        return std.fmt.allocPrint(docs.arena, "{s} {{\n{s}}}", .{ decl.signature, fields.written() });
    }

    fn intrinsicEntries(docs: *Docs) ![]const Entry {
        var entries: std.ArrayList(Entry) = .empty;
        for (intrinsics.all()) |*info| try entries.append(docs.arena, .{
            .name = try std.fmt.allocPrint(docs.arena, "@{s}", .{info.name}),
            .about = intrinsics.documentation(info),
        });
        return entries.items;
    }

    fn declEntry(docs: *Docs, module: *const catalog.Module, decl: *const catalog.Decl) !Entry {
        return .{
            .name = try std.fmt.allocPrint(docs.arena, "{s}.{s}", .{ module.name, decl.name }),
            .about = try docs.opening(decl.doc orelse ""),
        };
    }

    /// The first sentence of `text`, on one line.
    fn opening(docs: *Docs, text: []const u8) ![]const u8 {
        const paragraph = text[0 .. std.mem.indexOf(u8, text, "\n\n") orelse text.len];
        const line = try docs.arena.dupe(u8, paragraph);
        std.mem.replaceScalar(u8, line, '\n', ' ');
        const end = std.mem.indexOf(u8, line, ". ") orelse return line;
        return line[0 .. end + 1];
    }

    /// Names in one column and what they are in the next.
    fn list(docs: *Docs, entries: []const Entry) !void {
        const widest = 28;
        var column: usize = 0;
        for (entries) |entry| {
            const wide = markdown.columns(entry.name);
            if (wide <= widest) column = @max(column, wide);
        }
        const rest = try docs.arena.alloc(u8, column + 4);
        @memset(rest, ' ');
        for (entries) |entry| {
            const wide = markdown.columns(entry.name);
            if (entry.about.len == 0) {
                try docs.out.print("  {s}\n", .{entry.name});
            } else if (wide > column) {
                try docs.out.print("  {s}\n", .{entry.name});
                try docs.page.paragraph(entry.about, rest, rest);
            } else {
                const first = try std.fmt.allocPrint(docs.arena, "  {s}{s}", .{ entry.name, rest[0 .. column - wide + 2] });
                try docs.page.paragraph(entry.about, first, rest);
            }
        }
    }

    /// Everything that has all of `given`, whatever their case. What is named
    /// for one of them comes before what mentions it.
    fn search(docs: *Docs, given: []const []const u8) !bool {
        var words: std.ArrayList([]const u8) = .empty;
        for (given) |arg| {
            var split = std.mem.tokenizeScalar(u8, arg, ' ');
            while (split.next()) |word| try words.append(docs.arena, word);
        }

        var library: Matches = .{};
        for (docs.library.modules) |*module| {
            var walk: Walk = .{ .decls = module.decls };
            while (walk.next()) |decl| {
                const entry = try docs.declEntry(module, decl);
                const text = try std.mem.join(docs.arena, "\n", &.{ entry.name, decl.signature, decl.doc orelse "" });
                try library.add(docs.arena, words.items, text, entry);
            }
        }
        var built_in: Matches = .{};
        for (try docs.intrinsicEntries()) |entry| {
            try built_in.add(docs.arena, words.items, try std.mem.join(docs.arena, "\n", &.{ entry.name, entry.about }), entry);
        }
        var written: Matches = .{};
        for (docs.guides) |guide| {
            for (try markdown.sections(docs.arena, try docs.readGuide(guide))) |section| {
                try written.add(docs.arena, words.items, section.own, .{
                    .name = try docs.sectionName(guide, section),
                    .about = excerpt(section, words.items[0]),
                });
            }
        }

        var any = false;
        for (
            [_]*Matches{ &library, &built_in, &written },
            [_][]const u8{ "## Standard library", "## Intrinsics", "## Guides" },
        ) |matches, title| {
            const entries = try matches.ordered(docs.arena);
            if (entries.len == 0) continue;
            if (any) try docs.out.writeByte('\n');
            any = true;
            try docs.page.heading(title);
            try docs.list(entries);
        }
        if (!any) std.debug.print("Error: nothing in the documentation mentions '{s}'\n", .{try std.mem.join(docs.arena, " ", words.items)});
        return any;
    }

    const Matches = struct {
        named: std.ArrayList(Entry) = .empty,
        mentioned: std.ArrayList(Entry) = .empty,

        fn add(matches: *Matches, arena: Allocator, words: []const []const u8, text: []const u8, entry: Entry) !void {
            var named = false;
            for (words) |word| {
                if (std.ascii.indexOfIgnoreCase(text, word) == null) return;
                if (std.ascii.indexOfIgnoreCase(entry.name, word) != null) named = true;
            }
            try (if (named) &matches.named else &matches.mentioned).append(arena, entry);
        }

        fn ordered(matches: *Matches, arena: Allocator) ![]const Entry {
            return std.mem.concat(arena, Entry, &.{ matches.named.items, matches.mentioned.items });
        }
    };
};

/// Whether `title` is `name`, or starts with it as a word of its own.
fn headedBy(title: []const u8, name: []const u8) bool {
    const text = std.mem.trimStart(u8, title, "`");
    if (!std.ascii.startsWithIgnoreCase(text, name)) return false;
    return text.len == name.len or !(std.ascii.isAlphanumeric(text[name.len]) or text[name.len] == '_');
}

/// Part of the first line of `section` that has `word`, cut between words.
fn excerpt(section: markdown.Section, word: []const u8) []const u8 {
    const most = 90;
    const at = std.ascii.indexOfIgnoreCase(section.own, word) orelse return section.title;
    const line_start = if (std.mem.lastIndexOfScalar(u8, section.own[0..at], '\n')) |newline| newline + 1 else 0;
    if (line_start == 0) return section.title;
    const line_end = std.mem.indexOfScalarPos(u8, section.own, at, '\n') orelse section.own.len;
    var start = line_start;
    if (at - line_start > most / 2) {
        start = if (std.mem.indexOfScalarPos(u8, section.own[0..at], at - most / 2, ' ')) |space| space + 1 else at;
    }
    var end = line_end;
    if (line_end - start > most) {
        const least = at + word.len;
        end = if (std.mem.lastIndexOfScalar(u8, section.own[0..@max(least, start + most)], ' ')) |space| @max(space, least) else line_end;
    }
    return std.mem.trim(u8, section.own[start..end], " \t\r-|>");
}

/// Declarations with the members of each after it.
const Walk = struct {
    decls: []const catalog.Decl,
    at: usize = 0,
    /// 0 for the declaration itself, then one past each member's index.
    member: usize = 0,

    fn next(walk: *Walk) ?*const catalog.Decl {
        if (walk.at == walk.decls.len) return null;
        const decl = &walk.decls[walk.at];
        const found = if (walk.member == 0) decl else &decl.members[walk.member - 1];
        walk.member += 1;
        if (walk.member > decl.members.len) {
            walk.at += 1;
            walk.member = 0;
        }
        return found;
    }
};

fn findDecl(decls: []const catalog.Decl, name: []const u8) ?*const catalog.Decl {
    var walk: Walk = .{ .decls = decls };
    while (walk.next()) |decl| if (std.mem.eql(u8, decl.name, name)) return decl;
    return null;
}

/// Writes `text` to stdout, through a pager when a person is reading it there.
fn deliver(init: std.process.Init, stdout: std.Io.File, terminal: bool, text: []const u8) !void {
    if (terminal and try throughPager(init, text)) return;
    stdout.writeStreamingAll(init.io, text) catch |err| switch (err) {
        // `doxa docs http | head` has read all it wants.
        error.BrokenPipe => {},
        else => return err,
    };
}

/// `$PAGER`, or `less` without one. False when there is none to run, or it is
/// set to nothing. Windows has only `more`, which cannot go back.
fn throughPager(init: std.process.Init, text: []const u8) !bool {
    if (builtin.os.tag == .windows) return false;
    const arena = init.arena.allocator();
    const io = init.io;
    if (!(std.Io.File.stdin().isTty(io) catch false)) return false;
    const chosen = init.environ_map.get("PAGER");
    if (chosen) |pager| if (std.mem.trim(u8, pager, " ").len == 0) return false;
    var environ = try init.environ_map.clone(arena);
    // As git does: leave when it fits one screen, keep colors, leave it there.
    if (environ.get("LESS") == null) try environ.put("LESS", "FRX");
    var child = std.process.spawn(io, .{
        // A pager may be set with arguments, which the shell splits.
        .argv = if (chosen) |pager| &.{ "/bin/sh", "-c", pager } else &.{"less"},
        .environ_map = &environ,
        .stdin = .pipe,
    }) catch return false;
    // Ctrl-C is for the pager, which keeps the terminal until it ends.
    const ignore: std.posix.Sigaction = .{
        .handler = .{ .handler = std.posix.SIG.IGN },
        .mask = std.posix.sigemptyset(),
        .flags = 0,
    };
    std.posix.sigaction(.INT, &ignore, null);
    // A pager left early does not read the rest.
    child.stdin.?.writeStreamingAll(io, text) catch {};
    child.stdin.?.close(io);
    child.stdin = null;
    const term = child.wait(io) catch return true;
    // What the shell exits with when it could not run the command.
    return !(chosen != null and term == .exited and (term.exited == 126 or term.exited == 127));
}

test "a walk visits each declaration, then its members" {
    var arena_state: std.heap.ArenaAllocator = .init(std.testing.allocator);
    defer arena_state.deinit();
    const decls = try catalog.parseSource(arena_state.allocator(),
        \\public function a() {}
        \\public struct B {
        \\    public method one() {}
        \\    public method two() {}
        \\}
        \\public struct C {}
        \\public struct D {
        \\    public method three() {}
        \\}
    );
    var walk: Walk = .{ .decls = decls };
    for ([_][]const u8{ "a", "B", "B.one", "B.two", "C", "D", "D.three" }) |name| {
        try std.testing.expectEqualStrings(name, walk.next().?.name);
    }
    try std.testing.expectEqual(null, walk.next());
}
