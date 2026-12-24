//! Registration of inline `zig` and `.zig` functions in the Types stage.

const std = @import("std");
const ast = @import("../../ast/ast.zig");
const TypeInfo = ast.TypeInfo;
const TypeRef = ast.TypeRef;
const Errors = @import("../../utils/errors.zig");
const ErrorList = Errors.ErrorList;
const ErrorCode = Errors.ErrorCode;
const names = @import("names.zig");
const graph_mod = @import("../../module/graph.zig");
const ModuleRecord = graph_mod.ModuleRecord;
const resolution = @import("resolution.zig");
const Types = @import("../../types/types.zig");
const SemanticAnalyzer = @import("semantic.zig").SemanticAnalyzer;
const Location = @import("../../utils/reporting.zig").Location;
const returns = @import("returns.zig");

/// The Types stage of an inline `zig` block or a `.zig` file: resolve each
/// signature's Doxa types and bind each function in the record's module
/// scope, so `Z.fn` and an imported Zig function resolve like any other
/// module function. A block resolves `DoxaEnum_X` through its owner's
/// bindings; a `.zig` file has no Doxa bindings to resolve through.
pub fn registerZigFunctions(self: *SemanticAnalyzer, record: *ModuleRecord) ErrorList!void {
    const unit = &record.zig.?;
    const scope = self.moduleScope(record.id);
    // Fallible returns resolve to `nothing | <enum>`; the wrapper needs the
    // enum's variants to synthesize the Zig error set the body returns
    // against. Their `path` spelling is captured before resolution replaces
    // `custom_type.written` with the resolved ref.
    var error_sets = std.array_list.Managed(graph_mod.ZigErrorSet).init(self.allocator);
    defer error_sets.deinit();
    // A struct result's spelling is captured the same way, for the alias the
    // wrapper declares for its mirror.
    var structs: std.ArrayListUnmanaged(graph_mod.ZigStruct) = .empty;
    for (unit.sigs) |*sig| {
        const struct_path: ?[]const u8 = structSpelling(resultOf(&sig.return_type));
        const param_paths = try self.allocator.alloc(?[]const u8, sig.param_types.len);
        defer self.allocator.free(param_paths);
        for (sig.param_types, param_paths) |*param, *path| path.* = structSpelling(param);

        const error_path: ?[]const u8 = blk: {
            const parts = sig.return_type.zigFallible() orelse break :blk null;
            if (parts.failure.custom_type) |custom| if (custom == .written) break :blk custom.written;
            break :blk null;
        };

        for (sig.param_types) |*param| try resolveZigType(self, record, param);
        try resolveZigType(self, record, &sig.return_type);
        if (sig.return_type.zigFallible()) |parts| {
            // The signature parser types every error as an enum. Like a payload,
            // one that names a struct is `.Custom`.
            const info = (try self.customType(refOf(parts.failure).?)) orelse return error.UndefinedType;
            if (info.kind == .Struct) sig.return_type.union_type.?.types[1].base = .Custom;
        }
        for (sig.param_types) |*param| try checkZigEnums(self, record, sig, param);
        try checkZigEnums(self, record, sig, &sig.return_type);
        try checkZigStructs(self, record, sig, param_paths, struct_path, &structs);

        if (error_path) |path| {
            const resolved = try zigErrorSetVariants(self, sig.return_type);
            var already = false;
            for (error_sets.items) |seen| {
                if (std.mem.eql(u8, seen.path, path)) already = true;
            }
            if (!already) try error_sets.append(.{ .path = path, .ref = resolved.ref, .variants = resolved.variants, .keeps_name = resolved.keeps_name });
        }

        const return_type = try ast.TypeInfo.createDefault(self.allocator);
        return_type.* = sig.return_type;
        const function_type = try self.allocator.create(ast.FunctionType);
        function_type.* = .{ .params = sig.param_types, .return_type = return_type };
        // A Zig body reaches no Doxa global (`effects.call`).
        try self.effects.zig.put(self.allocator, function_type, {});
        const type_info = try ast.TypeInfo.createDefault(self.allocator);
        type_info.* = .{ .base = .Function, .function_type = function_type, .is_mutable = false };
        const variable = try scope.createValueBinding(sig.name, type_info, true);
        variable.used = true;
    }
    if (error_sets.items.len > 0) unit.error_sets = try error_sets.toOwnedSlice();
    if (structs.items.len > 0) unit.structs = try structs.toOwnedSlice(self.allocator);
}

/// Every `DoxaEnum_<path>` in a signature must name an enum, and every
/// `DoxaError_<path>` an enum or a struct that can hold an error. A payload
/// must be told apart from the error.
fn checkZigEnums(self: *SemanticAnalyzer, record: *ModuleRecord, sig: *const ast.ZigFnSig, type_info: *const ast.TypeInfo) ErrorList!void {
    switch (type_info.base) {
        .Array => try checkZigEnums(self, record, sig, type_info.array_type.?),
        .Enum => try checkZigEnum(self, record, sig, "DoxaEnum_", refOf(type_info).?),
        .Union => {
            const parts = type_info.zigFallible().?;
            try checkZigEnums(self, record, sig, parts.payload);
            const failure = refOf(parts.failure).?;
            const is_struct = parts.failure.base == .Custom;
            if (is_struct) {
                try checkErrorStruct(self, record, sig, failure);
            } else {
                try checkZigEnum(self, record, sig, "DoxaError_", failure);
            }
            if (parts.payload.custom_type != null and refOf(parts.payload).?.eql(failure)) {
                return refuseZigType(self, record, sig, "its result and its error are both {s} '{s}', so a caller could not tell them apart", .{ if (is_struct) "struct" else "enum", failure.name });
            }
        },
        else => {},
    }
}

fn checkZigEnum(self: *SemanticAnalyzer, record: *ModuleRecord, sig: *const ast.ZigFnSig, comptime prefix: []const u8, ref: TypeRef) ErrorList!void {
    const info = (try self.customType(ref)) orelse return error.UndefinedType;
    if (info.kind != .Enum) return refuseZigType(self, record, sig, "`" ++ prefix ++ "{s}` names {s}, not an enum", .{ ref.name, kindName(info.kind) });
}

const private_field = "field '{s}' of struct '{s}' is private to another file, so it cannot cross the boundary";

/// The struct a `DoxaError_<path>` names must be able to hold any Zig error,
/// and the wrapper fills it on behalf of the file declaring the block, as it
/// fills a struct result (`StructCheck.crossing`).
fn checkErrorStruct(self: *SemanticAnalyzer, record: *ModuleRecord, sig: *const ast.ZigFnSig, ref: TypeRef) ErrorList!void {
    const info = (try self.customType(ref)) orelse return error.UndefinedType;
    const kind = (try errorKind(self, info)) orelse {
        return refuseZigType(self, record, sig, "`DoxaError_{s}` names a struct, whose fields must be an enum and then a `string`", .{ref.name});
    };
    if ((try self.customType(kind)).?.enum_variants.?.len == 0) {
        return refuseZigType(self, record, sig, "enum '{s}' of struct '{s}' has no variant for an error to take", .{ kind.name, ref.name });
    }
    if (ref.module == record.owner.?) return;
    for (info.struct_fields.?) |field| {
        if (!field.is_public) return refuseZigType(self, record, sig, private_field, .{ field.name, ref.name });
    }
}

/// The enum of a struct that can hold any Zig error: the error's kind, then a
/// `string` for its name. Null for any other struct.
fn errorKind(self: *SemanticAnalyzer, info: Types.CustomTypeInfo) ErrorList!?TypeRef {
    const fields = info.struct_fields orelse return null;
    if (fields.len != 2 or fields[1].field_type_info.base != .String) return null;
    const ref = refOf(fields[0].field_type_info) orelse return null;
    const kind = (try self.customType(ref)) orelse return null;
    return if (kind.kind == .Enum) ref else null;
}

/// What a signature's result carries: the type itself, or a fallible
/// result's payload.
fn resultOf(return_type: *const ast.TypeInfo) *const ast.TypeInfo {
    return if (return_type.zigFallible()) |parts| parts.payload else return_type;
}

/// The resolved identity of the error a fallible return names, and the variant
/// names of its enum, or of the enum its struct holds, in declaration order —
/// the order a Zig error set's names must follow for the generated
/// `name -> discriminant` switch to agree with Doxa.
pub fn zigErrorSetVariants(self: *SemanticAnalyzer, return_type: ast.TypeInfo) ErrorList!struct {
    ref: ast.TypeRef,
    variants: []const []const u8,
    keeps_name: bool,
} {
    const failure = (return_type.zigFallible() orelse return error.UndefinedType).failure;

    const ref = switch (failure.custom_type orelse return error.UndefinedType) {
        .ref => |r| r,
        .written => return error.UndefinedType,
    };
    const keeps_name = failure.base == .Custom;
    var kind = ref;
    if (keeps_name) {
        const info = (try self.customType(ref)) orelse return error.UndefinedType;
        kind = (try errorKind(self, info)) orelse return error.UndefinedType;
    }
    const id = self.enum_table.idOf(kind) orelse return error.UndefinedType;
    const variants = self.enum_table.variants(id) orelse return error.UndefinedType;

    const variant_names = try self.allocator.alloc([]const u8, variants.len);
    for (variants, 0..) |variant, i| variant_names[i] = variant.name;
    return .{ .ref = ref, .variants = variant_names, .keeps_name = keeps_name };
}

/// The `DoxaStruct_<path>` spelling a type was written with, before
/// resolution replaces it with the resolved ref.
fn structSpelling(type_info: *const ast.TypeInfo) ?[]const u8 {
    if (type_info.base != .Custom) return null;
    return switch (type_info.custom_type.?) {
        .written => |written| written,
        .ref => null,
    };
}

/// The struct rules of an inline-Zig signature (`plan/inline-zig-structs.md`):
/// a `DoxaStruct_<path>`, as a parameter or a result, names a struct, and
/// that struct is plain data the wrapper can read or fill.
fn checkZigStructs(
    self: *SemanticAnalyzer,
    record: *ModuleRecord,
    sig: *const ast.ZigFnSig,
    param_spellings: []const ?[]const u8,
    result_spelling: ?[]const u8,
    structs: *std.ArrayListUnmanaged(graph_mod.ZigStruct),
) ErrorList!void {
    var check: StructCheck = .{ .self = self, .record = record, .sig = sig, .structs = structs };
    defer check.path.deinit(self.allocator);
    for (sig.param_types, param_spellings) |*param, spelling| {
        if (param.base == .Custom) try check.signatureStruct(refOf(param).?, spelling);
    }
    const result = resultOf(&sig.return_type);
    if (result.base == .Custom) try check.signatureStruct(refOf(result).?, result_spelling);
}

/// The type a resolved named type refers to.
fn refOf(type_info: *const ast.TypeInfo) ?TypeRef {
    return switch (type_info.custom_type orelse return null) {
        .ref => |r| r,
        .written => null,
    };
}

/// One signature's struct check: it refuses what cannot cross, and records
/// each struct that can, with its fields as they cross, for the wrapper.
const StructCheck = struct {
    self: *SemanticAnalyzer,
    record: *ModuleRecord,
    sig: *const ast.ZigFnSig,
    structs: *std.ArrayListUnmanaged(graph_mod.ZigStruct),
    /// The structs being checked around the current one. A struct that
    /// reaches itself by value is already E2034, so meeting one ends the walk
    /// without a second report.
    path: std.ArrayListUnmanaged(TypeRef) = .empty,

    /// A struct a parameter or result names: checked and recorded, with the
    /// spelling the signature wrote as an alias for its mirror.
    fn signatureStruct(check: *StructCheck, ref: TypeRef, spelling: ?[]const u8) ErrorList!void {
        try check.crossing(ref);
        const entry = for (check.structs.items) |*s| {
            if (s.ref.eql(ref)) break s;
        } else unreachable;
        const alias = spelling orelse return;
        for (entry.aliases) |known| {
            if (std.mem.eql(u8, known, alias)) return;
        }
        const aliases = try check.self.allocator.alloc([]const u8, entry.aliases.len + 1);
        @memcpy(aliases[0..entry.aliases.len], entry.aliases);
        aliases[entry.aliases.len] = alias;
        entry.aliases = aliases;
    }

    /// `ref` is a struct whose every field the wrapper can fill. Recorded
    /// after the structs it holds, so the wrapper declares them first.
    fn crossing(check: *StructCheck, ref: TypeRef) ErrorList!void {
        const info = (try check.self.customType(ref)) orelse return error.UndefinedType;
        if (info.kind != .Struct) {
            return check.refuse("`DoxaStruct_{s}` names {s}, not a struct", .{ ref.name, kindName(info.kind) });
        }
        for (check.path.items) |outer| {
            if (outer.eql(ref)) return;
        }
        for (check.structs.items) |known| {
            if (known.ref.eql(ref)) return;
        }
        try check.path.append(check.self.allocator, ref);
        defer _ = check.path.pop();
        // The wrapper reads and fills the struct on behalf of the file
        // declaring the block, so a private field crosses only in a struct
        // that file declares.
        const own = ref.module == check.record.owner.?;
        const declared = info.struct_fields orelse &.{};
        const fields = try check.self.allocator.alloc(graph_mod.ZigStructField, declared.len);
        for (declared, fields) |field, *out| {
            if (!field.is_public and !own) {
                return check.refuse(private_field, .{ field.name, ref.name });
            }
            const crosses = try check.fieldType(field.field_type_info) orelse {
                return check.refuse("field '{s}' of struct '{s}' has a type that cannot cross the boundary", .{ field.name, ref.name });
            };
            out.* = .{ .name = field.name, .type_info = crosses };
        }
        try check.structs.append(check.self.allocator, .{ .aliases = &.{}, .ref = ref, .fields = fields });
    }

    /// A field's type as it crosses (`ZigStructField.type_info`): a scalar,
    /// `string`, an enum, an array of those, or a struct that itself crosses
    /// (checked, and reported, recursively). Null when it cannot cross.
    fn fieldType(check: *StructCheck, t: *const ast.TypeInfo) ErrorList!?ast.TypeInfo {
        switch (t.base) {
            .Int, .Float, .Byte, .Tetra, .String, .Enum => return t.*,
            .Array => return check.arrayType(t),
            .Custom, .Struct => {
                const ref = refOf(t) orelse return null;
                const info = (try check.self.customType(ref)) orelse return null;
                switch (info.kind) {
                    .Enum => return .{ .base = .Enum, .is_mutable = false, .custom_type = .{ .ref = ref } },
                    .Group => return null,
                    .Struct => {
                        try check.crossing(ref);
                        return .{ .base = .Custom, .is_mutable = false, .custom_type = .{ .ref = ref } };
                    },
                }
            },
            else => return null,
        }
    }

    /// An array as it crosses: its elements, at any depth, are scalars,
    /// `string`s or enums. Structs do not cross inside arrays in this phase.
    fn arrayType(check: *StructCheck, array: *const ast.TypeInfo) ErrorList!?ast.TypeInfo {
        const element = array.array_type.?;
        const crossed: ast.TypeInfo = switch (element.base) {
            .Int, .Float, .Byte, .Tetra, .String, .Enum => element.*,
            .Array => try check.arrayType(element) orelse return null,
            .Custom => blk: {
                const ref = refOf(element) orelse return null;
                const info = (try check.self.customType(ref)) orelse return null;
                if (info.kind != .Enum) return null;
                break :blk .{ .base = .Enum, .is_mutable = false, .custom_type = .{ .ref = ref } };
            },
            else => return null,
        };
        const element_ptr = try check.self.allocator.create(ast.TypeInfo);
        element_ptr.* = crossed;
        return .{ .base = .Array, .is_mutable = false, .array_type = element_ptr };
    }

    fn refuse(check: *StructCheck, comptime fmt: []const u8, args: anytype) ErrorList!void {
        return refuseZigType(check.self, check.record, check.sig, fmt, args);
    }
};

fn kindName(kind: Types.CustomTypeKind) []const u8 {
    return switch (kind) {
        .Struct => "a struct",
        .Enum => "an enum",
        .Group => "a group",
    };
}

fn refuseZigType(self: *SemanticAnalyzer, record: *ModuleRecord, sig: *const ast.ZigFnSig, comptime fmt: []const u8, args: anytype) ErrorList!void {
    var message: std.Io.Writer.Allocating = .init(self.allocator);
    defer message.deinit();
    message.writer.print(fmt, args) catch return error.OutOfMemory;
    self.reporter.reportCompileError(
        unitLocation(record),
        ErrorCode.NOT_IMPLEMENTED,
        "inline zig '{s}.{s}': {s}",
        .{ record.zig.?.name, sig.name, message.written() },
    );
    self.fatal_error = true;
    return error.UnsupportedType;
}

pub fn resolveZigType(self: *SemanticAnalyzer, record: *ModuleRecord, type_info: *ast.TypeInfo) ErrorList!void {
    const owner = record.owner orelse {
        if (hasWrittenType(type_info)) {
            self.reporter.reportCompileError(
                unitLocation(record),
                ErrorCode.UNKNOWN_TYPE,
                "Zig module '{s}' names a Doxa type; a `.zig` file has no Doxa bindings, so `DoxaEnum_<Name>`, `DoxaError_<Name>` and `DoxaStruct_<Name>` are only available in an inline `zig` block",
                .{self.graph.moduleName(record.id)},
            );
            self.fatal_error = true;
            return error.UndefinedType;
        }
        return;
    };
    try names.resolveTypeInfo(self, type_info, owner, unitLocation(record));
}

/// Where a diagnostic about a Zig unit points: an inline block's statement,
/// or the start of an imported `.zig` file, which has no statement.
fn unitLocation(record: *const ModuleRecord) Location {
    const unit = record.zig.?;
    return unit.location orelse unit.origin;
}

pub fn hasWrittenType(type_info: *const ast.TypeInfo) bool {
    if (type_info.custom_type) |custom| if (custom == .written) return true;
    if (type_info.array_type) |element| return hasWrittenType(element);
    if (type_info.zigFallible()) |parts| return hasWrittenType(parts.payload) or hasWrittenType(parts.failure);
    return false;
}
