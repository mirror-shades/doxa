const std = @import("std");
const reporting = @import("../utils/reporting.zig");
const Location = reporting.Location;
const Reporter = reporting.Reporter;

const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const ErrorCode = errors.ErrorCode;

const token = @import("../types/token.zig");
const Token = token.Token;
const TokenType = token.TokenType;

const types = @import("../types/types.zig");
const Tetra = types.Tetra;
const TokenLiteral = types.TokenLiteral;
const StringSegment = types.StringSegment;

const max_nesting = @import("../common/constants.zig").MAX_NESTING;
const ident = @import("../common/ident.zig");
const isAlpha = ident.isStart;

pub const LexicalAnalyzer = struct {
    keywords: std.StringHashMap(TokenType),
    tokens: std.array_list.Managed(Token),
    source: []const u8,
    start: usize,
    current: usize,
    line: usize,
    column: usize,
    allocator: std.mem.Allocator,
    allocated_strings: std.array_list.Managed([]const u8),
    /// The segment lists of interpolated string literals, owned like
    /// `allocated_strings`.
    allocated_segments: std.array_list.Managed([]const StringSegment),
    line_start: usize,
    file_path: []const u8,
    file_uri: []const u8,
    token_line: usize,
    /// The offset of `token_line`'s first byte: a token's column is its
    /// distance from there.
    token_line_start: usize,
    /// Where `source` begins in its file, when it is a piece of one (a
    /// placeholder's text): a diagnostic's line 1, column 1 is there.
    origin: struct { line: usize = 1, column: usize = 1 } = .{},
    /// How many placeholders enclose the one being skipped.
    placeholder_nesting: u16 = 0,
    reporter: *Reporter,

    pub fn init(io: std.Io, allocator: std.mem.Allocator, source: []const u8, file_path: []const u8, reporter: *Reporter) !LexicalAnalyzer {
        const file_uri = try reporter.ensureFileUri(io, file_path);
        return .{
            .source = source,
            .start = 0,
            .current = 0,
            .line = 1,
            .column = 1,
            .line_start = 0,
            .allocator = allocator,
            .tokens = std.array_list.Managed(Token).init(allocator),
            .keywords = std.StringHashMap(TokenType).init(allocator),
            .allocated_strings = std.array_list.Managed([]const u8).init(allocator),
            .allocated_segments = std.array_list.Managed([]const StringSegment).init(allocator),
            .file_path = file_path,
            .file_uri = file_uri,
            .token_line = 1,
            .token_line_start = 0,
            .reporter = reporter,
        };
    }

    pub fn deinit(self: *LexicalAnalyzer) void {
        for (self.allocated_strings.items) |str| {
            self.allocator.free(str);
        }
        self.allocated_strings.deinit();
        for (self.allocated_segments.items) |segments| self.allocator.free(segments);
        self.allocated_segments.deinit();

        self.tokens.deinit();
        self.keywords.deinit();
    }

    /// Detach the string buffers this lexer allocated so `deinit` no longer frees
    /// them. The parser's AST borrows these buffers (string literal values and
    /// the lexemes of tokens inside format-string placeholders), so their
    /// lifetime must match the AST, not the lexer. The analysis arena reclaims
    /// them at program end.
    pub fn takeOwnershipOfStrings(self: *LexicalAnalyzer) void {
        self.allocated_strings.clearRetainingCapacity();
        self.allocated_segments.clearRetainingCapacity();
    }

    pub fn initKeywords(self: *LexicalAnalyzer) !void {
        try self.keywords.put("public", .PUBLIC);
        try self.keywords.put("zig", .ZIG);
        try self.keywords.put("true", .LOGIC);
        try self.keywords.put("false", .LOGIC);
        try self.keywords.put("both", .LOGIC);
        try self.keywords.put("neither", .LOGIC);
        try self.keywords.put("if", .IF);
        try self.keywords.put("then", .THEN);
        try self.keywords.put("else", .ELSE);
        try self.keywords.put("while", .WHILE);
        try self.keywords.put("do", .DO);
        try self.keywords.put("for", .FOR);
        try self.keywords.put("each", .EACH);
        try self.keywords.put("function", .FUNCTION);
        try self.keywords.put("method", .METHOD);
        try self.keywords.put("returns", .RETURNS);
        try self.keywords.put("return", .RETURN);
        try self.keywords.put("unreachable", .UNREACHABLE);
        try self.keywords.put("defer", .DEFER);
        try self.keywords.put("lift", .LIFT);
        try self.keywords.put("async", .RESERVED);
        try self.keywords.put("await", .RESERVED);
        try self.keywords.put("abandon", .RESERVED);
        try self.keywords.put("this", .THIS);
        try self.keywords.put("const", .CONST);
        try self.keywords.put("var", .VAR);
        try self.keywords.put("break", .BREAK);
        try self.keywords.put("continue", .CONTINUE);
        try self.keywords.put("and", .AND);
        try self.keywords.put("or", .OR);
        try self.keywords.put("nothing", .NOTHING);
        try self.keywords.put("import", .IMPORT);
        try self.keywords.put("module", .MODULE);
        try self.keywords.put("match", .MATCH);
        try self.keywords.put("entry", .ENTRY);
        try self.keywords.put("is", .ASSIGN);
        try self.keywords.put("as", .AS);
        try self.keywords.put("from", .FROM);
        try self.keywords.put("int", .INT_TYPE);
        try self.keywords.put("byte", .BYTE_TYPE);
        try self.keywords.put("float", .FLOAT_TYPE);
        try self.keywords.put("string", .STRING_TYPE);
        try self.keywords.put("tetra", .TETRA_TYPE);
        try self.keywords.put("struct", .STRUCT_KEYWORD);
        try self.keywords.put("enum", .ENUM_KEYWORD);
        try self.keywords.put("group", .GROUP_KEYWORD);
        try self.keywords.put("xor", .XOR);
        try self.keywords.put("exists", .EXISTS);
        try self.keywords.put("forall", .FORALL);
        try self.keywords.put("where", .WHERE);
        try self.keywords.put("iff", .IFF);
        try self.keywords.put("implies", .IMPLIES);
        try self.keywords.put("nand", .NAND);
        try self.keywords.put("nor", .NOR);
        try self.keywords.put("not", .NOT);
        try self.keywords.put("in", .IN);
        try self.keywords.put("at", .AT);
        try self.keywords.put("to", .RANGE);
        try self.keywords.put("∃", .EXISTS);
        try self.keywords.put("∀", .FORALL);
        try self.keywords.put("∈", .IN);
        try self.keywords.put("¬", .NOT);
        try self.keywords.put("⊕", .XOR);
        try self.keywords.put("↔", .IFF);
        try self.keywords.put("∧", .AND);
        try self.keywords.put("∨", .OR);
        try self.keywords.put("↑", .NAND);
        try self.keywords.put("↓", .NOR);
        try self.keywords.put("→", .IMPLIES);
    }

    pub fn lexTokens(self: *LexicalAnalyzer) !std.array_list.Managed(Token) {
        // A UTF-8 byte order mark at the start of a source says nothing a
        // UTF-8 source needs; editors that write one show nothing for it, so
        // columns count from after it. Anywhere else it is an error.
        const bom = "\xEF\xBB\xBF";
        if (self.current == 0 and std.mem.startsWith(u8, self.source, bom)) {
            self.current = bom.len;
            self.line_start = bom.len;
        }
        while (!self.isAtEnd()) {
            self.getNextToken() catch |err| {
                // Report a located diagnostic unless a specific site already did
                // (e.g. `=` used for assignment, or an out-of-range int literal).
                if (err != error.OutOfMemory and !self.reporter.hasCompileErrors()) {
                    self.reportLexError(err);
                }
                return err;
            };
        }

        try self.tokens.append(Token.init(.EOF, "", .nothing, self.line, self.column, self.file_path, self.file_uri));
        return self.tokens;
    }

    fn getNextToken(self: *LexicalAnalyzer) (ErrorList || std.mem.Allocator.Error)!void {
        while (!self.isAtEnd() and (self.peekAt(0) == ' ' or self.peekAt(0) == '\r' or self.peekAt(0) == '\t')) {
            self.advance();
        }

        if (self.isAtEnd()) return;

        self.beginToken(self.current, self.line, self.line_start);
        const c = self.peekAt(0);

        if (c >= 0x80) {
            const sequence_length = try std.unicode.utf8ByteSequenceLength(c);
            if (sequence_length <= self.source[self.current..].len) {
                const symbol = self.source[self.current .. self.current + sequence_length];

                if (self.keywords.get(symbol)) |keyword_type| {
                    var i: usize = 0;
                    while (i < sequence_length) : (i += 1) {
                        self.advance();
                    }
                    try self.addMinimalToken(keyword_type);
                    return;
                }
            }
            try self.identifier();
            return;
        }

        self.advance();

        switch (c) {
            '/' => {
                if (self.match('/')) {
                    if (self.match('=')) {
                        try self.addMinimalToken(.DOUBLE_SLASH_EQUAL);
                    } else {
                        try self.addMinimalToken(.DOUBLE_SLASH);
                    }
                } else if (self.peekAt(0) == '*') {
                    return error.SlashStarComment;
                } else if (self.match('=')) {
                    try self.addMinimalToken(.SLASH_EQUAL);
                } else {
                    try self.addMinimalToken(.SLASH);
                    while (!self.isAtEnd() and (self.peekAt(0) == ' ' or self.peekAt(0) == '\r' or self.peekAt(0) == '\t' or self.peekAt(0) == '\n')) {
                        self.advance();
                    }
                }
            },

            '(' => {
                try self.addMinimalToken(.LEFT_PAREN);
            },
            ':' => {
                if (self.match(':')) {
                    try self.addMinimalToken(.TYPE_SYMBOL);
                } else {
                    try self.addMinimalToken(.WHERE);
                }
            },
            ')' => try self.addMinimalToken(.RIGHT_PAREN),
            '{' => try self.addMinimalToken(.LEFT_BRACE),
            '}' => try self.addMinimalToken(.RIGHT_BRACE),
            ',' => try self.addMinimalToken(.COMMA),
            '.' => {
                if (self.peekAt(0) == '.') {
                    self.advance();
                    if (self.peekAt(0) == '.') {
                        self.advance();
                        if (self.tokens.items.len > 0 and self.tokens.items[self.tokens.items.len - 1].type == .NEWLINE) {
                            try self.removeLastToken();
                        } else {
                            return error.EllipsisWithoutNewline;
                        }
                    } else {
                        try self.addMinimalToken(.DOT_DOT);
                    }
                } else if (isDigit(self.peekAt(0))) {
                    self.current -= 1;
                    self.start = self.current;
                    try self.number();
                } else if (isAlpha(self.peekAt(0))) {
                    try self.addMinimalToken(.DOT);
                    self.start = self.current;
                    while (!self.isAtEnd() and (isAlpha(self.peekAt(0)) or isDigit(self.peekAt(0)) or self.peekAt(0) == '_')) {
                        self.advance();
                    }
                    const lexeme = self.source[self.start..self.current];
                    try self.addToken(.IDENTIFIER, .{ .string = lexeme });
                } else {
                    try self.addMinimalToken(.DOT);
                }
            },
            ';' => {
                try self.addMinimalToken(.SEMICOLON);
                try self.tokens.append(Token.init(.NEWLINE, "", .nothing, self.line, 1, self.file_path, self.file_uri));
            },
            '%' => {
                if (self.match('=')) {
                    try self.addMinimalToken(.MODULO_EQUAL);
                } else {
                    try self.addMinimalToken(.MODULO);
                }
            },
            '#' => {
                if (self.match('#')) {
                    // `## ... ##`: the next `##` closes it, so it does not nest.
                    while (!self.isAtEnd() and (self.peekAt(0) != '#' or self.peekAt(1) != '#')) {
                        self.advance();
                    }
                    if (self.isAtEnd()) return error.UnterminatedMultilineComment;
                    self.advance();
                    self.advance();
                } else if (!self.isAtEnd()) {
                    while (!self.isAtEnd() and self.peekAt(0) != '\n') {
                        self.advance();
                    }
                    if (!self.isAtEnd() and self.peekAt(0) == '\n') {
                        self.advance();
                        if (self.tokens.items.len == 0 or self.tokens.items[self.tokens.items.len - 1].type != .NEWLINE) {
                            const tok_line: usize = if (self.line > 0) self.line - 1 else 0;
                            try self.tokens.append(Token.init(.NEWLINE, "", .nothing, tok_line, 1, self.file_path, self.file_uri));
                        }
                    }
                }
            },
            '^' => try self.addMinimalToken(.CARET),
            '*' => {
                if (self.match('*')) {
                    if (self.match('=')) {
                        try self.addMinimalToken(.POWER_EQUAL);
                    } else {
                        try self.addMinimalToken(.POWER);
                    }
                } else if (self.match('=')) {
                    try self.addMinimalToken(.ASTERISK_EQUAL);
                } else if (self.match('%')) {
                    try self.addMinimalToken(if (self.match('=')) .ASTERISK_WRAP_EQUAL else .ASTERISK_WRAP);
                } else {
                    try self.addMinimalToken(.ASTERISK);
                }
            },
            '!' => {
                if (self.match('=')) {
                    try self.addMinimalToken(.BANG_EQUAL);
                } else {
                    try self.addMinimalToken(.BANG);
                }
            },
            '|' => try self.addMinimalToken(.PIPE),
            '=' => {
                if (self.match('=')) {
                    try self.addMinimalToken(.EQUALITY);
                } else if (self.match(' ')) {
                    const location = self.locate(self.line, self.column);
                    self.reporter.reportCompileError(location, ErrorCode.USE_IS_FOR_ASSIGNMENT, "equals sign '=' is not used for variable declarations, use 'is' instead", .{});
                    return error.UseIsForAssignment;
                }
            },
            '<' => {
                if (self.match('=')) {
                    try self.addMinimalToken(.LESS_EQUAL);
                } else {
                    try self.addMinimalToken(.LESS);
                }
            },
            '>' => {
                if (self.match('=')) {
                    try self.addMinimalToken(.GREATER_EQUAL);
                } else {
                    try self.addMinimalToken(.GREATER);
                }
            },
            '+' => {
                if (self.match('=')) {
                    try self.addMinimalToken(.PLUS_EQUAL);
                } else if (self.match('%')) {
                    try self.addMinimalToken(if (self.match('=')) .PLUS_WRAP_EQUAL else .PLUS_WRAP);
                } else {
                    try self.addMinimalToken(.PLUS);
                }
            },
            '-' => {
                if (self.match('=')) {
                    try self.addMinimalToken(.MINUS_EQUAL);
                } else if (self.match('%')) {
                    try self.addMinimalToken(if (self.match('=')) .MINUS_WRAP_EQUAL else .MINUS_WRAP);
                } else {
                    try self.addMinimalToken(.MINUS);
                }
            },
            '@' => {
                try self.internalMethod();
            },

            '$' => {
                try self.structInstance();
            },
            '0'...'9' => try self.number(),

            '"' => try self.string(),
            '[' => try self.addMinimalToken(.LEFT_BRACKET),
            ']' => try self.addMinimalToken(.RIGHT_BRACKET),
            ' ', '\r', '\t' => {},
            '\n' => {
                const length = self.tokens.items.len;
                var should_add_newline = false;
                if (length == 0) {
                    should_add_newline = true;
                } else if (self.tokens.items[length - 1].type != .NEWLINE) {
                    should_add_newline = true;
                } else if (length > 1) {
                    should_add_newline = self.tokens.items[length - 2].type == .SEMICOLON;
                }

                if (should_add_newline) {
                    const tok_line: usize = if (self.line > 0) self.line - 1 else 0;
                    try self.tokens.append(Token.init(.NEWLINE, "", .nothing, tok_line, 1, self.file_path, self.file_uri));
                }
            },
            else => {
                if (isAlpha(c)) {
                    try self.identifier();
                } else {
                    return error.UnexpectedCharacter;
                }
            },
            '~' => try self.addMinimalToken(.TILDE),
            '?' => try self.addMinimalToken(.PEEK),
        }
    }

    fn addMinimalToken(self: *LexicalAnalyzer, token_type: TokenType) !void {
        try self.addToken(token_type, .nothing);
    }

    fn addToken(self: *LexicalAnalyzer, token_type: TokenType, literal: TokenLiteral) !void {
        try self.addLongToken(token_type, literal, self.source[self.start..self.current]);
    }

    fn addLongToken(self: *LexicalAnalyzer, token_type: TokenType, literal: TokenLiteral, lexeme: []const u8) !void {
        var tracked_literal = literal;
        if (literal == .string) {
            const owned_str = try self.addString(literal.string);
            tracked_literal = .{ .string = owned_str };
        }

        var tracked_lexeme = lexeme;
        const lexeme_start = @intFromPtr(lexeme.ptr);
        const source_start = @intFromPtr(self.source.ptr);
        const source_end = source_start + self.source.len;

        if (lexeme_start < source_start or lexeme_start >= source_end) {
            tracked_lexeme = try self.addString(lexeme);
        }

        const token_line = self.token_line;
        const token_column = self.tokenColumn();

        try self.tokens.append(Token.init(token_type, tracked_lexeme, tracked_literal, token_line, token_column, self.file_path, self.file_uri));
    }

    /// The token being lexed starts at byte `start`, on `line`, whose first
    /// byte is `line_start`.
    fn beginToken(self: *LexicalAnalyzer, start: usize, line: usize, line_start: usize) void {
        self.start = start;
        self.token_line = line;
        self.token_line_start = line_start;
    }

    fn tokenColumn(self: *const LexicalAnalyzer) usize {
        return self.start - self.token_line_start + 1;
    }

    fn intLiteralOutOfRange(self: *LexicalAnalyzer, literal: []const u8) ErrorList {
        self.reporter.reportCompileError(self.tokenLocation(), ErrorCode.INTEGER_VALUE_OUT_OF_RANGE, "integer literal '{s}' is out of range for int (64-bit)", .{literal});
        return error.IntegerOverflow;
    }

    /// Location of the token currently being lexed (`self.start` / `self.token_line`).
    /// Used to point diagnostics at the literal that failed rather than the cursor.
    fn tokenLocation(self: *LexicalAnalyzer) Location {
        return self.locate(self.token_line, self.tokenColumn());
    }

    /// `line` and `column` of `source`, in the file.
    fn locate(self: *const LexicalAnalyzer, line: usize, column: usize) Location {
        const file_line = line + self.origin.line - 1;
        const file_column = if (line == 1) column + self.origin.column - 1 else column;
        return .{
            .file = self.file_path,
            .file_uri = self.file_uri,
            .range = .{
                .start_line = file_line,
                .start_col = file_column,
                .end_line = file_line,
                .end_col = file_column,
            },
        };
    }

    fn lexErrorMessage(err: anyerror) []const u8 {
        return switch (err) {
            error.UnterminatedString => "unterminated string literal",
            error.UnterminatedMultilineComment => "unterminated block comment; missing '##'",
            error.SlashStarComment => "a block comment is written '## ... ##'",
            error.UnterminatedZigBlock => "unterminated inline zig block; missing '}'",
            error.UnexpectedCharacter => "unexpected character",
            error.InvalidNumber => "invalid numeric literal",
            error.LeadingZeros => "numeric literal cannot have leading zeros",
            error.MultipleExponents => "numeric literal cannot have multiple exponents",
            error.InvalidExponent => "exponent has no digits",
            error.InvalidEscapeSequence => "invalid escape sequence in string literal; the escapes are \\\" \\\\ \\n \\r \\t \\{ \\} and \\u{...}",
            error.UnclosedPlaceholder => "a placeholder's '{' is never closed on its line; write \\{ for a literal brace",
            error.NestingTooDeep => std.fmt.comptimePrint("Nesting depth exceeds {d}", .{max_nesting}),
            error.InvalidUnicodeEscape => "invalid unicode escape; expected \\u{...} with 1-6 hex digits",
            error.CodepointTooLarge => "unicode escape is out of range (maximum U+10FFFF)",
            error.ByteValueTooLarge => "byte literal must be in the range 0..255 (two hex digits, e.g. 0xFF)",
            error.EllipsisWithoutNewline => "'...' continuation must follow a completed line",
            error.InvalidInternalMethod => "unknown internal method",
            else => "could not tokenize this input",
        };
    }

    fn reportLexError(self: *LexicalAnalyzer, err: anyerror) void {
        self.reporter.reportCompileError(
            self.tokenLocation(),
            if (err == error.NestingTooDeep) ErrorCode.NESTING_TOO_DEEP else ErrorCode.SYNTAX_ERROR,
            "{s}",
            .{lexErrorMessage(err)},
        );
    }

    fn peekAt(self: *LexicalAnalyzer, offset: i32) u8 {
        if (offset < 0) {
            const abs_offset = @abs(offset);
            if (abs_offset > self.current) return 0;
            return self.source[self.current - @as(usize, abs_offset)];
        }

        if (offset >= 0) {
            // Check for potential overflow before addition
            if (offset > std.math.maxInt(usize) - self.current) return 0;
            const pos = self.current + @as(usize, @intCast(offset));
            if (pos >= self.source.len) return 0;
            return self.source[pos];
        }

        return 0;
    }

    fn isAtEnd(self: *LexicalAnalyzer) bool {
        return self.current >= self.source.len;
    }

    fn advance(self: *LexicalAnalyzer) void {
        if (self.current < self.source.len) {
            if (self.source[self.current] == '\n') {
                self.line += 1;
                self.line_start = self.current + 1;
                self.column = 1;
            } else {
                self.column = self.current - self.line_start + 1;
            }
            self.current += 1;
        }
    }

    fn match(self: *LexicalAnalyzer, expected: u8) bool {
        if (self.isAtEnd()) return false;
        if (self.source[self.current] != expected) return false;
        self.advance();
        return true;
    }

    fn isDigit(c: u8) bool {
        return c >= '0' and c <= '9';
    }

    fn isWhitespace(c: u8) bool {
        return c == ' ' or c == '\r' or c == '\t' or c == '\n';
    }

    fn isHexDigit(c: u8) bool {
        return isDigit(c) or (c >= 'a' and c <= 'f') or (c >= 'A' and c <= 'F');
    }

    fn isBinaryDigit(c: u8) bool {
        return c == '0' or c == '1';
    }

    fn isOctalDigit(c: u8) bool {
        return c >= '0' and c <= '7';
    }

    fn identifier(self: *LexicalAnalyzer) !void {
        while (!self.isAtEnd()) {
            const remaining = self.source[self.current..];

            if (remaining[0] >= 0x80) {
                return error.UnexpectedCharacter;
            }

            if (isAlpha(remaining[0]) or isDigit(remaining[0]) or remaining[0] == '_') {
                self.advance();
                continue;
            }
            break;
        }

        const text = self.source[self.start..self.current];
        if (self.keywords.get(text)) |keyword_type| {
            switch (keyword_type) {
                .ZIG => {
                    // `zig <ModuleName> { ... }` is lexed as:
                    // - ZIG keyword token
                    // - IDENTIFIER token (module name)
                    // - ZIG_BLOCK token (raw zig source inside braces)
                    try self.addMinimalToken(.ZIG);
                    // Anywhere else `zig` is the bare keyword, so a name
                    // spelled `zig` reaches the parser's keyword check.
                    if (!self.zigBlockFollows()) return;

                    // Skip whitespace/newlines between `zig` and module name
                    while (!self.isAtEnd() and isWhitespace(self.peekAt(0))) {
                        self.advance();
                    }

                    // Parse module name as identifier
                    self.beginToken(self.current, self.line, self.line_start);
                    while (!self.isAtEnd() and (isAlpha(self.peekAt(0)) or isDigit(self.peekAt(0)) or self.peekAt(0) == '_')) {
                        self.advance();
                    }
                    const module_name = self.source[self.start..self.current];
                    try self.addToken(.IDENTIFIER, .{ .string = module_name });

                    // Skip whitespace/newlines between module name and '{'
                    while (!self.isAtEnd() and isWhitespace(self.peekAt(0))) {
                        self.advance();
                    }

                    // Now lex the zig block payload
                    self.beginToken(self.current, self.line, self.line_start);
                    try self.addZigBlock();
                },
                .LOGIC => {
                    if (std.mem.eql(u8, text, "true") or std.mem.eql(u8, text, "false")) {
                        const value = if (std.mem.eql(u8, text, "true"))
                            Tetra.true
                        else
                            Tetra.false;
                        try self.addToken(.LOGIC, .{ .tetra = value });
                    } else if (std.mem.eql(u8, text, "both") or std.mem.eql(u8, text, "neither")) {
                        const value: Tetra = if (std.mem.eql(u8, text, "both"))
                            .both
                        else
                            .neither;
                        try self.addToken(.LOGIC, .{ .tetra = value });
                    }
                },
                else => try self.addMinimalToken(keyword_type),
            }
        } else {
            try self.addToken(.IDENTIFIER, .{ .string = text });
        }
    }

    /// A string literal, from just past its opening quote. Its pieces are
    /// decided here, once: literal text with its escapes decoded, and each
    /// placeholder's source as written, with where it begins. A literal with
    /// no placeholder is a `.string`; one with any is a `.template`. Nothing
    /// after the lexer scans a literal again.
    fn string(self: *LexicalAnalyzer) !void {
        var segments = std.array_list.Managed(StringSegment).init(self.allocator);
        defer segments.deinit();
        var text = std.array_list.Managed(u8).init(self.allocator);
        defer text.deinit();

        while (true) {
            if (self.isAtEnd()) return error.UnterminatedString;
            const c = self.peekAt(0);
            switch (c) {
                '"' => break,
                '\\' => {
                    self.advance();
                    try self.escape(&text);
                },
                '{' => {
                    self.advance();
                    if (text.items.len > 0) {
                        try segments.append(.{ .text = try self.addString(text.items) });
                        text.clearRetainingCapacity();
                    }
                    const line = self.line;
                    const column = self.current - self.line_start + 1;
                    const begin = self.current;
                    try self.skipPlaceholder();
                    try segments.append(.{ .placeholder = .{ .source = self.source[begin..self.current], .line = line, .column = column } });
                    self.advance(); // the closing `}`
                },
                // A line break is `\n` however the file ends its lines, so a
                // checkout's line endings never change the program.
                '\n', '\r' => if (!self.continuation()) {
                    self.advance();
                    if (c == '\r' and !self.isAtEnd() and self.peekAt(0) == '\n') {
                        self.advance();
                        try text.append('\n');
                    } else try text.append(c);
                },
                else => {
                    self.advance();
                    try text.append(c);
                },
            }
        }
        self.advance(); // the closing quote

        const lexeme = self.source[self.start..self.current];
        if (segments.items.len == 0) return self.addLongToken(.STRING, .{ .string = text.items }, lexeme);
        if (text.items.len > 0) try segments.append(.{ .text = try self.addString(text.items) });
        const owned = try self.allocator.dupe(StringSegment, segments.items);
        try self.allocated_segments.append(owned);
        try self.addLongToken(.STRING, .{ .template = owned }, lexeme);
    }

    /// Decode the escape after a `\` into `text`: the one escape table.
    fn escape(self: *LexicalAnalyzer, text: *std.array_list.Managed(u8)) !void {
        if (self.isAtEnd()) return error.UnterminatedString;
        const c = self.peekAt(0);
        self.advance();
        const byte: u8 = switch (c) {
            '"' => '"',
            '\\' => '\\',
            'n' => '\n',
            'r' => '\r',
            't' => '\t',
            '{' => '{',
            '}' => '}',
            'u' => return self.unicodeEscape(text),
            else => return error.InvalidEscapeSequence,
        };
        try text.append(byte);
    }

    /// `\u{...}`, from just past the `u`: one to six hex digits naming a
    /// code point, appended as UTF-8.
    fn unicodeEscape(self: *LexicalAnalyzer, text: *std.array_list.Managed(u8)) !void {
        if (self.peekAt(0) != '{') return error.InvalidUnicodeEscape;
        self.advance();
        var codepoint: u21 = 0;
        var digit_count: u8 = 0;
        while (!self.isAtEnd() and self.peekAt(0) != '}' and digit_count < 6) {
            const digit = switch (self.peekAt(0)) {
                '0'...'9' => self.peekAt(0) - '0',
                'a'...'f' => self.peekAt(0) - 'a' + 10,
                'A'...'F' => self.peekAt(0) - 'A' + 10,
                else => return error.InvalidUnicodeEscape,
            };
            codepoint = (codepoint << 4) | digit;
            digit_count += 1;
            self.advance();
        }
        if (digit_count == 0 or self.peekAt(0) != '}') return error.InvalidUnicodeEscape;
        self.advance();
        if (codepoint > 0x10FFFF) return error.CodepointTooLarge;

        var buf: [4]u8 = undefined;
        const len = try std.unicode.utf8Encode(codepoint, &buf);
        try text.appendSlice(buf[0..len]);
    }

    /// At a line break inside a string: when the next line begins with
    /// `...`, skip the break, the indentation and the `...`, so the literal
    /// continues there. False, consuming nothing, otherwise.
    fn continuation(self: *LexicalAnalyzer) bool {
        var ahead = self.current;
        while (ahead < self.source.len and std.mem.indexOfScalar(u8, " \t\r\n", self.source[ahead]) != null) ahead += 1;
        if (!std.mem.startsWith(u8, self.source[ahead..], "...")) return false;
        // Advance, not jump: the lines stepped over still count.
        while (self.current < ahead + 3) self.advance();
        return true;
    }

    /// Past a placeholder's source, from just past its `{` to its closing
    /// `}`, which is left unconsumed. The source is lexed as code later, so
    /// here only its extent matters: nested braces, and strings nested in it,
    /// whose own escapes and placeholders are skipped whole. A line break ends
    /// it unless the next line continues it with `...`.
    fn skipPlaceholder(self: *LexicalAnalyzer) error{ UnclosedPlaceholder, NestingTooDeep }!void {
        if (self.placeholder_nesting == max_nesting) return error.NestingTooDeep;
        self.placeholder_nesting += 1;
        defer self.placeholder_nesting -= 1;
        var depth: usize = 0;
        while (!self.isAtEnd()) {
            switch (self.peekAt(0)) {
                '}' => {
                    if (depth == 0) return;
                    depth -= 1;
                },
                '{' => depth += 1,
                '"' => {
                    self.advance();
                    try self.skipNestedString();
                    continue;
                },
                '\n', '\r' => if (!self.continuation()) return error.UnclosedPlaceholder else continue,
                else => {},
            }
            self.advance();
        }
        return error.UnclosedPlaceholder;
    }

    /// Past a string nested in a placeholder, from just past its opening
    /// quote to just past its closing one. It ends on its own line.
    fn skipNestedString(self: *LexicalAnalyzer) error{ UnclosedPlaceholder, NestingTooDeep }!void {
        while (!self.isAtEnd()) {
            switch (self.peekAt(0)) {
                '"' => {
                    self.advance();
                    return;
                },
                '\\' => {
                    self.advance();
                    if (self.isAtEnd()) break;
                },
                '{' => {
                    self.advance();
                    try self.skipPlaceholder();
                },
                '\n', '\r' => return error.UnclosedPlaceholder,
                else => {},
            }
            self.advance();
        }
        return error.UnclosedPlaceholder;
    }

    /// Whether the source after a `zig` keyword has the `<ModuleName> {` shape
    /// of an inline Zig block. Looks ahead without consuming anything.
    fn zigBlockFollows(self: *LexicalAnalyzer) bool {
        var i = self.current;
        while (i < self.source.len and isWhitespace(self.source[i])) i += 1;
        if (i >= self.source.len or !isAlpha(self.source[i])) return false;
        while (i < self.source.len and (isAlpha(self.source[i]) or isDigit(self.source[i]) or self.source[i] == '_')) i += 1;
        while (i < self.source.len and isWhitespace(self.source[i])) i += 1;
        return i < self.source.len and self.source[i] == '{';
    }

    /// Lexes the braced payload of an inline Zig block; `zigBlockFollows` has
    /// already seen its opening '{'.
    fn addZigBlock(self: *LexicalAnalyzer) !void {
        const block_start = self.current; // points at '{'
        const block_line = self.line;
        const block_line_start = self.line_start;

        _ = self.match('{');
        const content_start = self.current; // first char inside the braces

        var depth: usize = 1;
        var in_string = false;
        var string_escape = false;
        var in_char = false;
        var char_escape = false;
        var line_comment = false;
        var block_comment_depth: usize = 0;

        var content_end: usize = content_start;

        while (!self.isAtEnd() and depth > 0) {
            const ch = self.peekAt(0);

            if (line_comment) {
                if (ch == '\n') {
                    line_comment = false;
                }
                self.advance();
                continue;
            }

            if (block_comment_depth > 0) {
                if (ch == '/' and self.peekAt(1) == '*') {
                    block_comment_depth += 1;
                    self.advance();
                    self.advance();
                    continue;
                }
                if (ch == '*' and self.peekAt(1) == '/') {
                    block_comment_depth -= 1;
                    self.advance();
                    self.advance();
                    continue;
                }
                self.advance();
                continue;
            }

            if (in_string) {
                if (string_escape) {
                    string_escape = false;
                    self.advance();
                    continue;
                }
                if (ch == '\\') {
                    string_escape = true;
                    self.advance();
                    continue;
                }
                if (ch == '"') {
                    in_string = false;
                    self.advance();
                    continue;
                }
                self.advance();
                continue;
            }

            if (in_char) {
                if (char_escape) {
                    char_escape = false;
                    self.advance();
                    continue;
                }
                if (ch == '\\') {
                    char_escape = true;
                    self.advance();
                    continue;
                }
                if (ch == '\'') {
                    in_char = false;
                    self.advance();
                    continue;
                }
                self.advance();
                continue;
            }

            // Not in string/comment
            if (ch == '/' and self.peekAt(1) == '/') {
                line_comment = true;
                self.advance();
                self.advance();
                continue;
            }
            if (ch == '/' and self.peekAt(1) == '*') {
                block_comment_depth = 1;
                self.advance();
                self.advance();
                continue;
            }
            if (ch == '"') {
                in_string = true;
                self.advance();
                continue;
            }
            if (ch == '\'') {
                in_char = true;
                self.advance();
                continue;
            }

            // Zig multiline string literal: `\\\\...` continues until newline.
            // Treat as an opaque region so braces inside don't affect our depth tracking.
            if (ch == '\\' and self.peekAt(1) == '\\') {
                self.advance();
                self.advance();
                while (!self.isAtEnd() and self.peekAt(0) != '\n') {
                    self.advance();
                }
                continue;
            }

            if (ch == '{') {
                depth += 1;
                self.advance();
                continue;
            }

            if (ch == '}') {
                depth -= 1;
                if (depth == 0) {
                    content_end = self.current;
                    self.advance();
                    break;
                }
                self.advance();
                continue;
            }

            self.advance();
        }

        if (depth != 0) {
            return error.UnterminatedZigBlock;
        }

        self.beginToken(block_start, block_line, block_line_start);
        const lexeme = self.source[block_start..self.current];
        const inner_source = self.source[content_start..content_end];
        try self.addLongToken(.ZIG_BLOCK, .{ .string = inner_source }, lexeme);
    }

    /// `@name`: a token that starts at the `@`, whose lexeme is the bare name
    /// every later phase looks the intrinsic up by.
    fn internalMethod(self: *LexicalAnalyzer) !void {
        const method_name = self.getMethodName();
        const tt = token.methodNameToTokenType(method_name) orelse return error.InvalidInternalMethod;
        try self.addLongToken(tt, .nothing, method_name);
    }

    fn structInstance(self: *LexicalAnalyzer) !void {
        try self.addMinimalToken(.STRUCT_INSTANCE);
    }

    fn removeLastToken(self: *LexicalAnalyzer) !void {
        if (self.tokens.items.len > 0) {
            _ = self.tokens.pop();
        }
    }

    /// The name after an `@`: the identifier characters that follow it.
    fn getMethodName(self: *LexicalAnalyzer) []const u8 {
        const name_start = self.current;
        while (!self.isAtEnd() and (isAlpha(self.peekAt(0)) or isDigit(self.peekAt(0)))) self.advance();
        return self.source[name_start..self.current];
    }

    fn number(self: *LexicalAnalyzer) !void {
        var has_digits = false;
        var has_decimal = false;
        var has_exponent = false;
        var is_negative = false;
        var has_sign = false;

        if (self.source[self.start] == '-') {
            is_negative = true;
        }
        if (self.source[self.start] == '+' or self.source[self.start] == '-') {
            has_sign = true;
            self.advance();
        }
        const first_char = if (has_sign and self.start + 1 < self.source.len)
            self.source[self.start + 1]
        else
            self.source[self.start];

        if (isDigit(first_char)) {
            has_digits = true;
        }

        if (self.current < self.source.len - 1 and
            ((has_sign and self.source[self.current] == '0') or
                self.source[self.current - 1] == '0'))
        {
            const next_char = if (has_sign) self.peekAt(1) else self.peekAt(0);
            switch (next_char) {
                'x' => {
                    try self.handleHex(is_negative);
                    return;
                },
                'b' => {
                    try self.handleBinary(is_negative);
                    return;
                },
                'o' => {
                    try self.handleOctal(is_negative);
                    return;
                },
                else => {},
            }
        }

        while (isDigit(self.peekAt(0)) or self.peekAt(0) == '_') {
            if (isDigit(self.peekAt(0))) {
                if (has_digits == false and self.peekAt(0) == '0' and
                    isDigit(self.peekAt(1)))
                {
                    return error.LeadingZeros;
                }
                has_digits = true;
            }
            self.advance();
        }

        if (self.peekAt(0) == '.') {
            has_decimal = true;
            self.advance();
            while (isDigit(self.peekAt(0)) or self.peekAt(0) == '_') {
                if (isDigit(self.peekAt(0))) has_digits = true;
                self.advance();
            }
        }

        if (self.peekAt(0) == '.') {
            has_decimal = true;
            self.advance();
            if (!isDigit(self.peekAt(0)) or self.peekAt(0) != '.') return error.InvalidNumber;

            while (isDigit(self.peekAt(0)) or self.peekAt(0) == '_') {
                if (isDigit(self.peekAt(0))) has_digits = true;
                self.advance();
            }
        }

        if (self.peekAt(0) == 'e' or self.peekAt(0) == 'E') {
            if (has_exponent) return error.MultipleExponents;
            has_exponent = true;
            has_decimal = true;
            self.advance();

            if (self.peekAt(0) == '+' or self.peekAt(0) == '-') {
                self.advance();
            }

            if (!isDigit(self.peekAt(0))) return error.InvalidExponent;

            while (isDigit(self.peekAt(0)) or self.peekAt(0) == '_') {
                self.advance();
            }
        }

        if (!has_digits) return error.InvalidNumber;

        const raw_str = self.source[self.start..self.current];
        const num_str = try self.removeUnderscores(raw_str);
        defer self.allocator.free(num_str);

        if (has_decimal) {
            const num_str_buf = try self.allocator.alloc(u8, num_str.len);
            defer self.allocator.free(num_str_buf);
            const num_str_lower = std.ascii.lowerString(num_str_buf, num_str);

            if (std.mem.eql(u8, num_str_lower, "inf") or std.mem.eql(u8, num_str_lower, "infinity")) {
                const float_val = if (is_negative) -std.math.inf(f64) else std.math.inf(f64);
                try self.addToken(.FLOAT, .{ .float = float_val });
                return;
            }
            if (std.mem.eql(u8, num_str_lower, "nan")) {
                try self.addToken(.FLOAT, .{ .float = std.math.nan(f64) });
                return;
            }

            const float_val = std.fmt.parseFloat(f64, num_str) catch {
                return error.InvalidNumber;
            };

            if (std.math.isInf(float_val) or std.math.isNan(float_val)) {
                return error.InvalidNumber;
            }

            try self.addToken(.FLOAT, .{ .float = float_val });
        } else {
            const int_val = std.fmt.parseInt(i64, num_str, 10) catch |err| switch (err) {
                error.InvalidCharacter => return error.InvalidNumber,
                error.Overflow => return self.intLiteralOutOfRange(num_str),
            };
            try self.addToken(.INT, .{ .int = int_val });
        }
    }

    fn handleHex(self: *LexicalAnalyzer, is_negative: bool) !void {
        if (is_negative) return error.InvalidNumber;

        var digits_start: usize = self.current;
        if (self.source[self.current] == 'x') {
            self.current -= 1;
        }
        self.advance();
        self.advance();

        if (!isHexDigit(self.peekAt(0))) return error.InvalidNumber;

        digits_start = self.current;

        while (isHexDigit(self.peekAt(0)) or self.peekAt(0) == '_') {
            self.advance();
        }

        const hex_digits = self.source[digits_start..self.current];

        const clean_hex = try self.removeUnderscores(hex_digits);
        defer self.allocator.free(clean_hex);

        if (clean_hex.len > 2) {
            return error.ByteValueTooLarge;
        }

        const byte_val = std.fmt.parseInt(u8, clean_hex, 16) catch |err| switch (err) {
            error.InvalidCharacter => return error.InvalidNumber,
            error.Overflow => return error.ByteValueTooLarge,
        };

        try self.addToken(.BYTE, .{ .byte = byte_val });
    }

    fn handleBinary(self: *LexicalAnalyzer, is_negative: bool) !void {
        if (self.source[self.current] == 'b') {
            self.current -= 1;
        }
        self.advance();
        self.advance();

        if (!isBinaryDigit(self.peekAt(0))) return error.InvalidNumber;

        const digits_start = self.current;

        while (isBinaryDigit(self.peekAt(0)) or self.peekAt(0) == '_') {
            self.advance();
        }

        const bin_digits = self.source[digits_start..self.current];

        const clean_bin = try self.removeUnderscores(bin_digits);
        defer self.allocator.free(clean_bin);

        var int_val = std.fmt.parseInt(i64, clean_bin, 2) catch |err| switch (err) {
            error.InvalidCharacter => return error.InvalidNumber,
            error.Overflow => return self.intLiteralOutOfRange(clean_bin),
        };

        if (is_negative) int_val = -int_val;
        try self.addToken(.INT, .{ .int = int_val });
    }

    fn handleOctal(self: *LexicalAnalyzer, is_negative: bool) !void {
        if (self.source[self.current] == 'o') {
            self.current -= 1;
        }
        self.advance();
        self.advance();

        if (!isOctalDigit(self.peekAt(0))) return error.InvalidNumber;

        const digits_start = self.current;

        while (isOctalDigit(self.peekAt(0)) or self.peekAt(0) == '_') {
            self.advance();
        }

        const oct_digits = self.source[digits_start..self.current];

        const clean_oct = try self.removeUnderscores(oct_digits);
        defer self.allocator.free(clean_oct);

        var int_val = std.fmt.parseInt(i64, clean_oct, 8) catch |err| switch (err) {
            error.InvalidCharacter => return error.InvalidNumber,
            error.Overflow => return self.intLiteralOutOfRange(clean_oct),
        };

        if (is_negative) int_val = -int_val;
        try self.addToken(.INT, .{ .int = int_val });
    }

    fn removeUnderscores(self: *LexicalAnalyzer, input: []const u8) ![]const u8 {
        var result = std.array_list.Managed(u8).init(self.allocator);
        errdefer result.deinit();

        var i: usize = 0;
        if (input.len > 0 and input[0] == '-') {
            try result.append('-');
            i = 1;
        }

        if (input.len - i >= 2 and input[i] == '0') {
            try result.append('0');
            const prefix = input[i + 1];
            if (prefix == 'x' or prefix == 'b') {
                try result.append(prefix);
                i += 2;
                while (i < input.len) : (i += 1) {
                    if (input[i] != '_') {
                        try result.append(input[i]);
                    }
                }
            } else {
                i += 1;
                while (i < input.len) : (i += 1) {
                    if (input[i] != '_') {
                        try result.append(input[i]);
                    }
                }
            }
        } else {
            while (i < input.len) : (i += 1) {
                if (input[i] != '_') {
                    try result.append(input[i]);
                }
            }
        }

        return result.toOwnedSlice();
    }

    pub fn addString(self: *LexicalAnalyzer, str: []const u8) ![]const u8 {
        const owned = try self.allocator.dupe(u8, str);
        try self.allocated_strings.append(owned);
        return owned;
    }
};
