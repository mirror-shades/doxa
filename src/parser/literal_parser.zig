//! Named struct initializers and enum member shorthand.

const std = @import("std");
const token = @import("../types/token.zig");
const expression_parser = @import("expression_parser.zig");
const Precedence = @import("precedence.zig").Precedence;
const ast = @import("../ast/ast.zig");
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const Parser = @import("parser.zig").Parser;

pub fn parseStructInit(self: *Parser) ErrorList!?*ast.Expr {
    if (self.peek().type != .STRUCT_INSTANCE) {
        return null;
    }

    self.advance();

    if (self.peek().type != .IDENTIFIER) {
        return error.ExpectedIdentifier;
    }

    var struct_name = self.peek();
    self.advance();

    if (self.peek().type == .DOT) {
        // A module-qualified type (`ns.Type{...}`) keeps its full spelling;
        // semantic analysis resolves it through the file's bindings.
        var builder = std.array_list.Managed(u8).init(self.allocator);
        errdefer builder.deinit();
        try builder.appendSlice(struct_name.lexeme);

        while (self.peek().type == .DOT) {
            self.advance();
            if (self.peek().type != .IDENTIFIER) {
                return error.ExpectedIdentifier;
            }
            try builder.append('.');
            try builder.appendSlice(self.peek().lexeme);
            self.advance();
        }

        const qualified_lexeme = try builder.toOwnedSlice();
        struct_name = token.Token{
            .type = .IDENTIFIER,
            .lexeme = qualified_lexeme,
            .literal = .nothing,
            .line = struct_name.line,
            .column = struct_name.column,
            .file = struct_name.file,
            .file_uri = struct_name.file_uri,
        };
    }

    if (self.peek().type != .LEFT_BRACE) {
        return error.ExpectedLeftBrace;
    }
    self.advance();

    var fields = std.array_list.Managed(*ast.StructInstanceField).init(self.allocator);
    errdefer {
        for (fields.items) |field| {
            field.deinit(self.allocator);
            self.allocator.destroy(field);
        }
        fields.deinit();
    }

    while (self.peek().type != .RIGHT_BRACE) {
        while (self.peek().type == .NEWLINE) self.advance();

        if (self.peek().type != .IDENTIFIER) {
            return error.ExpectedIdentifier;
        }
        const field_name = self.peek();
        self.advance();

        if (self.peek().type != .ASSIGN) {
            return error.ExpectedAssignmentOperator;
        }
        self.advance();

        var value: *ast.Expr = undefined;
        if (self.peek().type == .STRUCT_INSTANCE) {
            // Not through `parsePrecedence`, which counts every other value.
            try self.enterNesting();
            defer self.leaveNesting();
            const outer = self.beginTree();
            defer self.endTree(outer);
            const nested = try parseStructInit(self);
            try self.growTree(1);
            if (nested) |struct_init| {
                value = struct_init;
            } else {
                value = try expression_parser.parseExpression(self) orelse return error.ExpectedExpression;
            }
        } else {
            value = try expression_parser.parseExpression(self) orelse return error.ExpectedExpression;
        }

        const field = try self.allocator.create(ast.StructInstanceField);
        field.* = .{
            .name = field_name,
            .value = value,
        };
        try fields.append(field);

        if (self.peek().type == .COMMA) {
            self.advance();
        }
        while (self.peek().type == .NEWLINE) self.advance();
    }

    self.advance();

    const struct_init = try self.allocator.create(ast.Expr);
    struct_init.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.peek()),
        },
        .data = .{
            .StructLiteral = .{
                .name = struct_name,
                .fields = try fields.toOwnedSlice(),
            },
        },
    };
    return struct_init;
}

pub fn enumMember(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    self.advance();

    if (self.peek().type != .IDENTIFIER) {
        return error.ExpectedIdentifier;
    }

    const member = self.peek();
    self.advance();

    const enum_member = try self.allocator.create(ast.Expr);
    enum_member.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.peek()),
        },
        .data = .{
            .EnumMember = member,
        },
    };
    return enum_member;
}
