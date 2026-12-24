//! Register named types and flatten group declarations across module boundaries.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const TypeRef = ast.TypeRef;
const SemanticAnalyzer = @import("../semantic.zig").SemanticAnalyzer;
const ErrorCode = @import("../../../utils/errors.zig").ErrorCode;
const StructTable = @import("../../../common/struct_table.zig").StructTable;
const GroupTable = @import("../../../common/group_table.zig").GroupTable;
const types_mod = @import("../../../types/types.zig");
const StructField = types_mod.StructField;
const hir_types = @import("../../../codegen/hir/types.zig");
const StructId = hir_types.StructId;
const names = @import("../names.zig");
const equality = @import("equality.zig");

/// The kind of declaration a named type is.
fn declKind(self: *const SemanticAnalyzer, ref: TypeRef) ?types_mod.CustomTypeKind {
    const decl = self.graph.declOf(.{ .module = ref.module, .name = ref.name, .kind = .Type }) orelse return null;
    return switch (decl) {
        .@"struct" => .Struct,
        .@"enum" => .Enum,
        .group => .Group,
        else => null,
    };
}

/// The struct id of a named struct type. Ids are allocated on first sight, so
/// a struct whose module's types are not registered yet already has its final
/// id.
pub fn structIdFromTypeInfo(self: *SemanticAnalyzer, ti: *const ast.TypeInfo) !?StructId {
    if (ti.base != .Struct and ti.base != .Custom) return null;
    const ref = equality.refOf(ti) orelse return null;
    if (declKind(self, ref) != .Struct) return null;
    return try self.struct_table.idFor(ref);
}

/// Register the struct `ref` with its resolved fields: its description in
/// `custom_types` and its table entry, with each field's HIR type and nested
/// struct id (stable from first sight, so a field naming a struct of a module
/// not yet registered lowers to that struct's final id).
pub fn registerStructType(self: *SemanticAnalyzer, ref: TypeRef, fields: []const ast.StructFieldType) !void {
    const struct_fields = try self.allocator.alloc(StructField, fields.len);
    for (fields, 0..) |field, index| {
        struct_fields[index] = .{
            .name = field.name,
            .field_type_info = field.type_info,
            .index = @intCast(index),
            .is_public = field.is_public,
        };
    }
    try self.custom_types.put(ref, .{ .ref = ref, .kind = .Struct, .struct_fields = struct_fields });

    const table_inputs = try self.allocator.alloc(StructTable.FieldInput, fields.len);
    defer self.allocator.free(table_inputs);
    for (fields, 0..) |field, idx| {
        table_inputs[idx] = .{ .name = field.name, .type_info = field.type_info };
    }
    const struct_id = try self.struct_table.registerStruct(ref, table_inputs);

    for (fields, 0..) |field, i| {
        if (try structIdFromTypeInfo(self, field.type_info)) |nested_struct_id| {
            self.struct_table.setNestedStructId(struct_id, @intCast(i), nested_struct_id);
        }
    }
}

/// Lower every struct field's type for codegen. A field may name a type of a
/// record whose types register after its struct's — a group, whose members a
/// union field flattens — so this runs once every record is analyzed.
pub fn lowerStructFieldTypes(self: *SemanticAnalyzer) !void {
    for (self.struct_table.table.entries.items) |entry| {
        for (entry.fields) |*field| field.hir_type = try self.typeLowering().lower(field.type_info);
    }
}

pub fn registerEnumType(self: *SemanticAnalyzer, ref: TypeRef, variants: []const []const u8) !void {
    const enum_variants = try self.allocator.alloc(types_mod.EnumVariant, variants.len);
    for (variants, 0..) |variant_name, index| {
        enum_variants[index] = .{ .name = variant_name, .index = @intCast(index) };
    }
    try self.custom_types.put(ref, .{ .ref = ref, .kind = .Enum, .enum_variants = enum_variants });
    _ = try self.enum_table.registerEnum(ref, variants);
}

/// Declare the group `ref`: each member path resolves, against the current
/// record, to the type it names. Every group of a record is declared before
/// any is flattened (`flattenGroupType`), so a group may include one
/// declared after it.
pub fn declareGroupType(self: *SemanticAnalyzer, ref: TypeRef, name: ast.Token, members: []const ast.GroupMember) !void {
    if (members.len == 0) {
        self.reporter.reportCompileError(ast.SourceSpan.fromToken(name).location, ErrorCode.EXPECTED_EXPRESSION, "Group '{s}' must have at least one member", .{ref.name});
        self.fatal_error = true;
        return;
    }

    const sources = try self.allocator.alloc(types_mod.GroupMemberSource, members.len);
    for (members, sources) |member, *source| {
        const location = if (member.path.len > 0) ast.SourceSpan.fromToken(member.path[0]).location else null;
        const spelled = try qualifiedName(self.allocator, member.path);
        const member_ref = (try names.resolveTypeName(self, spelled, self.current_module)) orelse {
            self.reporter.reportCompileError(location, ErrorCode.UNKNOWN_TYPE, "Group member '{s}' is not a declared type", .{spelled});
            self.fatal_error = true;
            return error.UndefinedType;
        };
        source.* = .{ .qualifier = member.qualifier, .ref = member_ref, .location = location };
    }
    try self.custom_types.put(ref, .{ .ref = ref, .kind = .Group, .group_members = sources });
}

/// Register the declared group `ref` in the group table, its nested groups
/// flattened into its member list.
pub fn flattenGroupType(self: *SemanticAnalyzer, ref: TypeRef) !void {
    const sources = (self.custom_types.get(ref) orelse return).group_members orelse return;
    var flat: std.ArrayListUnmanaged(GroupTable.Member) = .empty;
    defer flat.deinit(self.allocator);
    var visited: std.ArrayListUnmanaged(TypeRef) = .empty;
    defer visited.deinit(self.allocator);
    try visited.append(self.allocator, ref);
    // Members are types: two distinct types may share a bare name
    // (`fs.File.OpenError`, `fs.Dir.OpenError`). The name is then no
    // shortcut for either (`groupMemberType`).
    try flattenGroupMembers(self, sources, &flat, &visited);
    _ = try self.group_table.registerGroup(ref, flat.items);
}

fn flattenGroupMembers(
    self: *SemanticAnalyzer,
    sources: []const types_mod.GroupMemberSource,
    flat: *std.ArrayListUnmanaged(GroupTable.Member),
    /// The groups being flattened, outermost first: a group found among
    /// them includes itself. A group reached twice by two paths (a diamond)
    /// is not a cycle.
    visited: *std.ArrayListUnmanaged(TypeRef),
) !void {
    for (sources) |source| {
        const kind = declKind(self, source.ref) orelse continue;
        const member_kind: GroupTable.MemberKind = switch (kind) {
            .Enum => .Enum,
            .Struct => .Struct,
            .Group => {
                for (visited.items) |seen| {
                    if (!seen.eql(source.ref)) continue;
                    self.reporter.reportCompileError(source.location, ErrorCode.TYPE_MISMATCH, "Cycle detected in group: '{s}' includes itself transitively", .{source.ref.name});
                    self.fatal_error = true;
                    break;
                } else {
                    const nested_members = if (try self.customType(source.ref)) |nested| nested.group_members else null;
                    const members = nested_members orelse {
                        // Its declaration already said why (empty, or an
                        // unknown member); say so here only if it did not.
                        if (!self.reporter.hasCompileErrors())
                            self.reporter.reportCompileError(source.location, ErrorCode.UNKNOWN_TYPE, "Group member '{s}' is a group with no registered members", .{source.ref.name});
                        self.fatal_error = true;
                        continue;
                    };
                    try visited.append(self.allocator, source.ref);
                    defer _ = visited.pop();
                    try flattenGroupMembers(self, members, flat, visited);
                }
                continue;
            },
        };
        const id: u32 = switch (member_kind) {
            .Enum => try self.enum_table.idFor(source.ref),
            .Struct => try self.struct_table.idFor(source.ref),
            .Group => unreachable,
        };
        for (flat.items) |existing| {
            if (existing.ref.eql(source.ref)) break;
        } else try flat.append(self.allocator, .{ .qualifier = source.qualifier, .kind = member_kind, .ref = source.ref, .id = id });
    }
}

fn qualifiedName(allocator: std.mem.Allocator, path: []const ast.Token) ![]const u8 {
    var out = std.array_list.Managed(u8).init(allocator);
    for (path, 0..) |token, i| {
        if (i > 0) try out.append('.');
        try out.appendSlice(token.lexeme);
    }
    return out.toOwnedSlice();
}
