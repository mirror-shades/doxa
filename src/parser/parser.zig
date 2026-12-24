//! Parser state, recursion limits and the entry points shared by grammar rules.

const std = @import("std");
const token = @import("../types/token.zig");
const internal_call_parser = @import("internal_call_parser.zig");
const reporting = @import("../utils/reporting.zig");
const Reporter = reporting.Reporter;
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const ErrorCode = errors.ErrorCode;

pub const max_nesting = @import("../common/constants.zig").MAX_NESTING;

/// The tallest syntax tree a file may have. A chain nests nothing as written,
/// but `a + b + c`, `x.a.b`, `m[0][1]` and `int[][]` each put one node on top
/// of the last, and every later pass recurses to the bottom. `src/main.zig`
/// sizes the compiler's stack for this.
pub const max_tree_height = 768;

pub const Parser = struct {
    tokens: []const token.Token,
    current: usize,
    io: std.Io,
    allocator: std.mem.Allocator,
    reporter: *Reporter,

    has_entry_point: bool = false,
    entry_point_location: ?token.Token = null,
    entry_point_name: ?[]const u8 = null,

    current_file: []const u8,
    current_file_uri: []const u8,

    // Match path pattern tracking
    current_path_pattern_tokens: ?[]const token.Token = null,
    current_path_pattern_is_wildcard: bool = false,
    current_path_pattern_field_names: ?[]const token.Token = null,

    /// How many expressions, blocks and type expressions enclose the one
    /// being parsed. Every later pass recurses over the tree the parser
    /// builds, so bounding it here bounds their stack too.
    nesting: u16 = 0,

    /// The height of the tallest tree finished since the innermost `beginTree`.
    height: u32 = 0,
    /// How many nodes beyond its first the rule being applied has stacked on
    /// its operand, as `index` does for `m[0][1]`.
    chained: u32 = 0,

    /// A parser is pure syntax: it turns one file's tokens into statements and
    /// knows nothing of other files. `module` and `import` statements stay in
    /// the statement list; the module loader binds them when it collects the
    /// file's declarations.
    pub fn init(io: std.Io, allocator: std.mem.Allocator, tokens: []const token.Token, current_file: []const u8, current_file_uri: []const u8, reporter: *Reporter) Parser {
        return Parser{
            .io = io,
            .allocator = allocator,
            .tokens = tokens,
            .current = 0,
            .reporter = reporter,
            .current_file = current_file,
            .current_file_uri = current_file_uri,
        };
    }

    /// Enter one level of nesting, rejecting a tree deeper than
    /// `max_nesting` (E2031) before its recursion can exhaust the stack.
    /// Pair every successful call with `leaveNesting`.
    pub fn enterNesting(self: *Parser) ErrorList!void {
        if (self.nesting == max_nesting) {
            self.reporter.reportCompileError(self.locationOf(self.peek()), ErrorCode.NESTING_TOO_DEEP, "Nesting depth exceeds {d}", .{max_nesting});
            return error.NestingTooDeep;
        }
        self.nesting += 1;
    }

    pub fn leaveNesting(self: *Parser) void {
        self.nesting -= 1;
    }

    const OuterTree = struct { height: u32, chained: u32 };

    /// Start measuring a tree of its own. Pair with `endTree`, which leaves
    /// the enclosing tree the taller of the two.
    pub fn beginTree(self: *Parser) OuterTree {
        defer {
            self.height = 0;
            self.chained = 0;
        }
        return .{ .height = self.height, .chained = self.chained };
    }

    pub fn endTree(self: *Parser, outer: OuterTree) void {
        self.height = @max(self.height, outer.height);
        self.chained = outer.chained;
    }

    /// Put `levels` nodes on top of the tree being measured, rejecting one
    /// taller than `max_tree_height` (E2031).
    pub fn growTree(self: *Parser, levels: usize) ErrorList!void {
        if (levels > max_tree_height - @min(self.height, max_tree_height)) return self.treeTooTall();
        self.height += @intCast(levels);
    }

    /// Note that a rule stacks one more node on the one it just built.
    pub fn chainNode(self: *Parser) ErrorList!void {
        if (self.chained == max_tree_height) return self.treeTooTall();
        self.chained += 1;
    }

    fn treeTooTall(self: *Parser) ErrorList {
        self.reporter.reportCompileError(self.locationOf(self.previous()), ErrorCode.NESTING_TOO_DEEP, "Chained operations exceed {d}", .{max_tree_height});
        return error.NestingTooDeep;
    }

    const cursor = @import("cursor.zig");
    pub const peek = cursor.peek;
    pub const peekAhead = cursor.peekAhead;
    pub const advance = cursor.advance;
    pub const previous = cursor.previous;
    pub const spanFrom = cursor.spanFrom;
    pub const statement_end = cursor.statement_end;
    pub const expectEnd = cursor.expectEnd;
    pub const expectProgress = cursor.expectProgress;

    const diagnostics = @import("diagnostics.zig");
    pub const locationOf = diagnostics.locationOf;
    pub const isBindableName = diagnostics.isBindableName;
    pub const bindableName = diagnostics.bindableName;
    pub const rejectPubModifier = diagnostics.rejectPubModifier;
    pub const reportParseError = diagnostics.reportParseError;

    const block_parser = @import("block_parser.zig");
    pub const block = block_parser.block;
    pub const liftBlock = block_parser.liftBlock;
    pub const BranchForm = block_parser.BranchForm;
    pub const BranchBody = block_parser.BranchBody;
    pub const branchBody = block_parser.branchBody;

    const file_parser = @import("file_parser.zig");
    pub const execute = file_parser.execute;

    const postfix_parser = @import("postfix_parser.zig");
    pub const call = postfix_parser.call;
    pub const index = postfix_parser.index;
    pub const assignment = postfix_parser.assignment;
    pub const fieldAccess = postfix_parser.fieldAccess;
    pub const print = postfix_parser.print;

    const literal_parser = @import("literal_parser.zig");
    pub const parseStructInit = literal_parser.parseStructInit;
    pub const enumMember = literal_parser.enumMember;

    pub const internalCallExpr = internal_call_parser.internalCallExpr;
};
