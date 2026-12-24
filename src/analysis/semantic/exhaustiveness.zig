//! Coverage of enum and group match arms.

const std = @import("std");
const ast = @import("../../ast/ast.zig");
const TypeRef = ast.TypeRef;
const reporting = @import("../../utils/reporting.zig");
const SemanticAnalyzer = @import("semantic.zig").SemanticAnalyzer;
const ErrorCode = @import("../../utils/errors.zig").ErrorCode;
const GroupTable = @import("../../common/group_table.zig").GroupTable;
const types_mod = @import("../../types/types.zig");
const unions = @import("types/unions.zig");

/// §4.1: a `match` on a group must cover every flattened member. An arm covers
/// a whole member when it names the member without reaching inside it — a bare
/// member pattern, a destructuring pattern, or a domain wildcard. An arm that
/// names a variant covers only that variant, so an enum member is covered once
/// every one of its variants appears. An `else` arm covers everything.
pub fn checkGroupMatchExhaustive(
    self: *SemanticAnalyzer,
    match_expr: ast.MatchExpr,
    subject_type: *const ast.TypeInfo,
    location: reporting.Location,
) !void {
    const group = matchSubjectGroup(self, subject_type) orelse return;
    const group_id = self.group_table.idOf(group) orelse return;
    const members = self.group_table.members(group_id) orelse return;
    if (members.len == 0) return;
    if (matchHasElseArm(match_expr)) return;

    const allocator = self.allocator;
    var coverage = try allocator.alloc(MemberCoverage, members.len);
    defer {
        for (coverage) |member_coverage| {
            if (member_coverage.enum_coverage) |enum_coverage| allocator.free(enum_coverage.covered);
        }
        allocator.free(coverage);
    }
    @memset(coverage, .{});

    for (members, 0..) |member, index| {
        if (member.kind != .Enum) continue;
        const enum_type = (try self.customType(member.ref)) orelse continue;
        const variants = enum_type.enum_variants orelse continue;
        const covered = try allocator.alloc(bool, variants.len);
        @memset(covered, false);
        coverage[index].enum_coverage = .{ .variants = variants, .covered = covered };
    }

    // The arms' patterns are resolved before the match is checked: the member
    // an arm names, and the variant inside it, are read off that resolution
    // (`patterns.resolveMatchPatterns`), never re-derived from the spelling.
    for (match_expr.cases) |case| {
        for (case.resolved, 0..) |resolved, i| {
            const ref = switch (resolved) {
                .type => |ref| ref,
                .token, .variant => continue,
            };
            const index = groupMemberIndexOf(members, ref) orelse continue;
            const variant = for (case.path_patterns) |path| {
                if (path.pattern == i) break path.variant;
            } else null;
            if (variant) |v| markVariantCovered(&coverage[index], v.lexeme) else coverage[index].whole = true;
        }
    }

    var uncovered = std.array_list.Managed([]const u8).init(allocator);
    defer uncovered.deinit();
    for (members, 0..) |member, index| {
        if (isMemberCovered(coverage[index])) continue;
        // A bare name two members share says which by its module.
        const shared = for (members, 0..) |other, j| {
            if (j != index and std.mem.eql(u8, other.qualifier, member.qualifier)) break true;
        } else false;
        try uncovered.append(if (shared)
            try std.fmt.allocPrint(allocator, "{s}' from '{s}", .{ member.qualifier, self.graph.moduleName(member.ref.module) })
        else
            member.qualifier);
    }
    if (uncovered.items.len == 0) return;

    const listed = try std.mem.join(allocator, "', '", uncovered.items);
    defer allocator.free(listed);
    self.reporter.reportCompileError(
        location,
        ErrorCode.NON_EXHAUSTIVE_MATCH,
        "Match on group '{s}' is not exhaustive: '{s}' not covered. Cover every member or add an 'else' arm",
        .{ group.name, listed },
    );
    self.fatal_error = true;
}

const EnumCoverage = struct {
    variants: []const types_mod.EnumVariant,
    covered: []bool,
};

const MemberCoverage = struct {
    whole: bool = false,
    /// Present only for an enum member whose declared variants were readable;
    /// a member in this state can also be covered variant by variant.
    enum_coverage: ?EnumCoverage = null,
};

/// The group a match subject's type names, when it names one.
pub fn matchSubjectGroup(self: *const SemanticAnalyzer, subject_type: *const ast.TypeInfo) ?TypeRef {
    return unions.groupOf(self, subject_type);
}

/// A match on an enum names every variant or ends in `else`
/// (`docs/control.md`): a variant it leaves out would fall off the match.
pub fn checkEnumMatchExhaustive(
    self: *SemanticAnalyzer,
    match_expr: ast.MatchExpr,
    subject_type: *const ast.TypeInfo,
    location: reporting.Location,
) !void {
    if (matchHasElseArm(match_expr)) return;
    const ref = (subject_type.custom_type orelse return).resolved();
    const enum_type = (try self.customType(ref)) orelse return;
    if (enum_type.kind != .Enum) return;

    var uncovered = std.array_list.Managed([]const u8).init(self.allocator);
    defer uncovered.deinit();
    for (enum_type.enum_variants orelse &.{}) |variant| {
        if (!matchNames(match_expr, variant.name)) try uncovered.append(variant.name);
    }
    if (uncovered.items.len == 0) return;

    const listed = try std.mem.join(self.allocator, "', '", uncovered.items);
    defer self.allocator.free(listed);
    self.reporter.reportCompileError(
        location,
        ErrorCode.NON_EXHAUSTIVE_MATCH,
        "Match on enum '{s}' is not exhaustive: '{s}' not covered. Cover every variant or add an 'else' arm",
        .{ ref.name, listed },
    );
    self.fatal_error = true;
}

/// Whether an arm of `match_expr` lists the pattern `name`: an enum arm's
/// pattern is its variant's name, written `.A` or through its enum.
fn matchNames(match_expr: ast.MatchExpr, name: []const u8) bool {
    for (match_expr.cases) |case| {
        for (case.patterns) |pattern| {
            if (std.mem.eql(u8, pattern.lexeme, name)) return true;
        }
    }
    return false;
}

pub fn matchHasElseArm(match_expr: ast.MatchExpr) bool {
    for (match_expr.cases) |case| {
        for (case.patterns) |pattern| {
            if (pattern.type == .ELSE or std.mem.eql(u8, pattern.lexeme, "else")) return true;
        }
    }
    return false;
}

fn groupMemberIndexOf(members: []const GroupTable.Member, ref: TypeRef) ?usize {
    for (members, 0..) |member, index| {
        if (member.ref.eql(ref)) return index;
    }
    return null;
}

fn markVariantCovered(member_coverage: *MemberCoverage, variant_name: []const u8) void {
    const enum_coverage = member_coverage.enum_coverage orelse return;
    for (enum_coverage.variants, 0..) |variant, index| {
        if (std.mem.eql(u8, variant.name, variant_name)) enum_coverage.covered[index] = true;
    }
}

fn isMemberCovered(member_coverage: MemberCoverage) bool {
    if (member_coverage.whole) return true;
    const enum_coverage = member_coverage.enum_coverage orelse return false;
    for (enum_coverage.covered) |covered| {
        if (!covered) return false;
    }
    return true;
}
