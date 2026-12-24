//! Top-level declarations, imports and entry point validation.

const std = @import("std");
const builtin = @import("builtin");
const token = @import("../types/token.zig");
const declaration_parser = @import("declaration_parser.zig");
const statement_parser = @import("statement_parser.zig");
const import_parser = @import("import_parser.zig");
const ast = @import("../ast/ast.zig");
const tree = @import("../ast/tree.zig");
const reporting = @import("../utils/reporting.zig");
const Location = reporting.Location;
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const ErrorCode = errors.ErrorCode;
const Parser = @import("parser.zig").Parser;

pub fn execute(self: *Parser) ErrorList![]ast.Stmt {
    var statements = std.array_list.Managed(ast.Stmt).init(self.allocator);
    errdefer {
        for (statements.items) |*stmt| {
            stmt.deinit(self.allocator);
        }
        statements.deinit();
    }

    // parse all statements (single pass)
    while (self.peek().type != .EOF) {
        const loop_start_pos = self.current;
        // Every top-level statement spans its own source, first token
        // (a `public` or `entry` marker included) to last.
        const start = self.peek();
        const count_before = statements.items.len;

        var is_public = false;
        var is_entry = false;

        try self.rejectPubModifier();
        if (self.peek().type == .PUBLIC) {
            is_public = true;
            self.advance();
        }
        if (self.peek().type == .ENTRY) {
            is_entry = true;
            const entry_token = self.peek();
            // A program starts in one place.
            if (self.entry_point_location) |first| {
                self.reporter.reportCompileError(self.locationOf(entry_token), ErrorCode.MULTIPLE_ENTRY_POINTS, "a program has one entry function, and line {d} already marks one", .{first.line});
                return error.MultipleEntryPoints;
            }
            self.advance();
            self.has_entry_point = true;
            self.entry_point_location = entry_token;
        }

        const stmt_token_type = self.peek().type;
        switch (stmt_token_type) {
            .ZIG => {
                if (is_entry) {
                    return error.MisplacedEntryPoint;
                }
                if (is_public) {
                    return error.MisplacedPublicModifier;
                }
                const zig_decl = try declaration_parser.parseZigDecl(self);
                try statements.append(zig_decl);
            },
            .VAR, .CONST => {
                var decl = try declaration_parser.parseVarDecl(self);
                decl.data.VarDecl.is_public = is_public;
                if (is_entry) {
                    return error.InvalidEntryPoint;
                }
                try statements.append(decl);
            },
            .FUNCTION => {
                var func = try declaration_parser.parseFunctionDecl(self);
                func.data.FunctionDecl.is_public = is_public;
                func.data.FunctionDecl.is_entry = is_entry;
                if (is_entry) {
                    self.entry_point_name = func.data.FunctionDecl.name.lexeme;
                    // The program's start calls it, with nothing to pass.
                    const params = func.data.FunctionDecl.params;
                    if (params.len > 0) {
                        self.reporter.reportCompileError(self.locationOf(params[0].name), ErrorCode.INVALID_FUNCTION_TYPE, "entry function '{s}' cannot take parameters: the program starts by calling it with no arguments", .{func.data.FunctionDecl.name.lexeme});
                    }
                }
                try statements.append(func);
            },
            .IMPORT => {
                if (is_entry) {
                    return error.MisplacedEntryPoint;
                }
                try statements.append(try import_parser.parseImportStmt(self, is_public));
            },
            .MODULE => {
                if (is_entry) {
                    return error.MisplacedEntryPoint;
                }
                try statements.append(try import_parser.parseModuleStmt(self, is_public));
            },
            .STRUCT_KEYWORD => {
                const expr = try declaration_parser.parseStructDecl(self, null, .NONE);
                if (expr) |non_null_expr| {
                    switch (non_null_expr.data) {
                        .StructDecl => |*struct_decl| struct_decl.is_public = is_public,
                        else => {},
                    }
                }
                if (is_entry) {
                    return error.InvalidEntryPoint;
                }
                if (expr) |e| {
                    try statements.append(.{
                        .base = .{
                            .id = ast.generateNodeId(),
                            .span = ast.SourceSpan.fromToken(self.peek()),
                        },
                        .data = .{ .Expression = e },
                    });
                }
            },
            .ENUM_KEYWORD => {
                var enum_decl = try declaration_parser.parseEnumDecl(self);
                enum_decl.data.EnumDecl.is_public = is_public;
                if (is_entry) {
                    return error.InvalidEntryPoint;
                }
                try statements.append(enum_decl);
            },
            .GROUP_KEYWORD => {
                var group_decl = try declaration_parser.parseGroupDecl(self);
                group_decl.data.GroupDecl.is_public = is_public;
                if (is_entry) {
                    return error.InvalidEntryPoint;
                }
                try statements.append(group_decl);
            },
            .IF, .WHILE, .RETURN, .LEFT_BRACE, .EACH, .DEFER => {
                if (is_entry) {
                    return error.MisplacedEntryPoint;
                }
                if (is_public) {
                    return error.MisplacedPublicModifier;
                }
                const parsed_stmt = try statement_parser.parseStatement(self);
                if (!(parsed_stmt.data == .Expression and parsed_stmt.data.Expression == null)) {
                    try statements.append(parsed_stmt);
                }
            },
            else => {
                if (is_entry) {
                    return error.MisplacedEntryPoint;
                }
                if (is_public) {
                    return error.MisplacedPublicModifier;
                }
                const expr_stmt = try statement_parser.parseExpressionStmt(self);
                if (!(expr_stmt.data == .Expression and expr_stmt.data.Expression == null)) {
                    try statements.append(expr_stmt);
                }
            },
        }

        if (statements.items.len > count_before) {
            statements.items[statements.items.len - 1].base.span = self.spanFrom(start);
        }

        try self.expectProgress(loop_start_pos);
    }

    if (self.has_entry_point and self.entry_point_name == null) {
        const loc = Location{
            .file = self.current_file,
            .file_uri = self.current_file_uri,
            .range = .{
                .start_line = self.entry_point_location.?.line,
                .start_col = self.entry_point_location.?.column,
                .end_line = self.entry_point_location.?.line,
                .end_col = self.entry_point_location.?.column,
            },
        };
        self.reporter.reportCompileError(loc, ErrorCode.MISSING_ENTRY_POINT_FUNCTION, "Entry point marker '->' not followed by a function declaration", .{});
        return error.MissingEntryPointFunction;
    }

    const parsed = try statements.toOwnedSlice();
    // A debug build checks that what it parsed is a tree (`ast/tree.zig`).
    if (builtin.mode == .Debug) {
        if (try tree.check(self.allocator, parsed)) |violation| {
            const at = violation.location orelse Location{ .file = self.current_file, .file_uri = null, .range = .{ .start_line = 0, .start_col = 0, .end_line = 0, .end_col = 0 } };
            std.debug.panic("the parser built a node graph that is not a tree: {s} at {s}:{d}:{d}", .{ violation.what, at.file, at.range.start_line, at.range.start_col });
        }
    }
    return parsed;
}
