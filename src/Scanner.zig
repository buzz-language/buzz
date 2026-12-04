const std = @import("std");
const builtin = @import("builtin");
const mem = std.mem;
const Allocator = mem.Allocator;
const Token = @import("Token.zig");
const v = @import("value.zig");
const Perf = @import("Perf.zig");

pub const SourceLocation = struct {
    start: usize,
    start_line: usize,
    start_column: usize,
    line: usize,
    column: usize,
    offset: usize,
};

const Self = @This();

allocator: Allocator,
source: []const u8,
current: SourceLocation = .{
    .start = 0,
    .start_line = 0,
    .start_column = 0,
    .line = 0,
    .column = 0,
    .offset = 0,
},
// When scanning an interpolation, we want to remember the scanned string line
line_offset: usize = 0,
column_offset: usize = 0,
script_name: []const u8,
token_index: usize = 0,
perf: ?*Perf = null,

pub fn init(allocator: Allocator, script_name: []const u8, source: []const u8) Self {
    return Self{
        .allocator = allocator,
        .source = source,
        .script_name = script_name,
    };
}

pub fn scanToken(self: *Self) Allocator.Error!Token {
    var perf_scope = Perf.start(self.perf, .scanner);
    defer perf_scope.end();

    self.skipWhitespaces();

    self.current.start = self.current.offset;
    self.current.start_line = self.current.line;
    self.current.start_column = self.current.column;

    if (self.isEOF()) {
        return self.makeToken(.Eof, Token.NoLiteral);
    }

    const char = self.advance();
    return switch (char) {
        'a'...'z', 'A'...'Z' => self.identifier(),
        '_' => self.makeToken(
            .Identifier,
            .{ .String = self.source[self.current.start..self.current.offset] },
        ),
        '0' => if (self.match('x'))
            self.hexa()
        else if (self.match('b'))
            self.binary()
        else
            self.number(),
        '1'...'9' => self.number(),

        '[' => self.makeToken(.LeftBracket, Token.NoLiteral),
        ']' => self.makeToken(.RightBracket, Token.NoLiteral),
        '(' => self.makeToken(.LeftParen, Token.NoLiteral),
        ')' => self.makeToken(.RightParen, Token.NoLiteral),
        '{' => self.makeToken(.LeftBrace, Token.NoLiteral),
        '}' => self.makeToken(.RightBrace, Token.NoLiteral),
        ',' => self.makeToken(.Comma, Token.NoLiteral),
        ';' => self.makeToken(.Semicolon, Token.NoLiteral),
        '.' => if (self.match('.'))
            self.makeToken(.Spread, Token.NoLiteral)
        else
            self.makeToken(.Dot, Token.NoLiteral),
        '>' => if (self.match('>'))
            if (self.match('='))
                self.makeToken(.ShiftRightEqual, Token.NoLiteral)
            else
                self.makeToken(.ShiftRight, Token.NoLiteral)
        else if (self.match('='))
            self.makeToken(.GreaterEqual, Token.NoLiteral)
        else
            self.makeToken(.Greater, Token.NoLiteral),
        '<' => if (self.match('<'))
            if (self.match('='))
                self.makeToken(.ShiftLeftEqual, Token.NoLiteral)
            else
                self.makeToken(.ShiftLeft, Token.NoLiteral)
        else if (self.match('='))
            self.makeToken(.LessEqual, Token.NoLiteral)
        else
            self.makeToken(.Less, Token.NoLiteral),
        '~' => if (self.match('='))
            self.makeToken(.BnotEqual, Token.NoLiteral)
        else
            self.makeToken(.Bnot, Token.NoLiteral),
        '^' => if (self.match('='))
            self.makeToken(.XorEqual, Token.NoLiteral)
        else
            self.makeToken(.Xor, Token.NoLiteral),
        '|' => if (self.match('='))
            self.makeToken(.BorEqual, Token.NoLiteral)
        else
            self.makeToken(.Bor, Token.NoLiteral),
        '+' => if (self.match('='))
            self.makeToken(.PlusEqual, Token.NoLiteral)
        else
            self.makeToken(.Plus, Token.NoLiteral),
        '-' => if (self.match('='))
            self.makeToken(.MinusEqual, Token.NoLiteral)
        else if (self.match('>'))
            self.makeToken(.Arrow, Token.NoLiteral)
        else
            self.makeToken(.Minus, Token.NoLiteral),
        '&' => if (self.match('='))
            self.makeToken(.AmpersandEqual, Token.NoLiteral)
        else
            self.makeToken(.Ampersand, Token.NoLiteral),
        '*' => if (self.match('='))
            self.makeToken(.StarEqual, Token.NoLiteral)
        else
            self.makeToken(.Star, Token.NoLiteral),
        '/' => if (self.match('='))
            self.makeToken(.SlashEqual, Token.NoLiteral)
        else if (self.match('/'))
            try self.docblock()
        else
            self.makeToken(.Slash, Token.NoLiteral),
        '%' => if (self.match('='))
            self.makeToken(.PercentEqual, Token.NoLiteral)
        else
            self.makeToken(.Percent, Token.NoLiteral),
        '?' => self.makeToken(if (self.match('?')) .QuestionQuestion else .Question, Token.NoLiteral),
        '!' => if (self.match('='))
            self.makeToken(.BangEqual, Token.NoLiteral)
        else if (self.match('>'))
            self.makeToken(.BangGreater, Token.NoLiteral)
        else
            self.makeToken(.Bang, Token.NoLiteral),
        ':' => if (self.match(':'))
            self.makeToken(.DoubleColon, Token.NoLiteral)
        else
            self.makeToken(.Colon, Token.NoLiteral),
        '=' => if (self.match('>'))
            self.makeToken(.DoubleArrow, Token.NoLiteral)
        else
            self.makeToken(if (self.match('=')) .EqualEqual else .Equal, Token.NoLiteral),
        '"' => self.string(false),
        '`' => self.string(true),
        '\'' => self.byte(),
        '@' => self.atIdentifier(),
        '$' => self.pattern(),
        '\\' => self.makeToken(.AntiSlash, Token.NoLiteral),

        else => self.makeToken(.Error, .{ .String = "Unexpected character." }),
    };
}

fn skipWhitespaces(self: *Self) void {
    while (true) {
        self.simdHorizontalSkipWhitespaces();

        const char = self.peek();

        switch (char) {
            ' ', '\r', '\t' => _ = self.advance(),
            '\n' => {
                self.current.line += 1;
                self.current.column = 0;
                _ = self.advance();
            },
            '#' => { // Shebang
                if (self.token_index == 0 and self.peekNext() == '!') {
                    while (self.peek() != '\n' and !self.isEOF()) {
                        _ = self.advance();
                    }
                } else {
                    return;
                }
            },
            '/' => {
                // It's a / operator
                if (self.peekNext() != '/') {
                    return;
                }

                // It's a docblock
                if (self.peekNextNext() == '/') {
                    return;
                }

                while (self.peek() != '\n' and !self.isEOF()) {
                    _ = self.advance();
                }
            },
            else => return,
        }
    }
}

fn simdHorizontalSkipWhitespaces(self: *Self) void {
    if (std.simd.suggestVectorLength(u8)) |lanes| {
        const V = @Vector(lanes, u8);

        while (self.source[self.current.offset..].len >= lanes) {
            const chunk: V = @bitCast(self.source[self.current.offset..][0..lanes].*);
            const one: @Vector(lanes, u1) = @splat(1);
            const zero: @Vector(lanes, u1) = @splat(0);

            const is_space = @select(u1, chunk == @as(V, @splat(' ')), one, zero);
            const is_cr = @select(u1, chunk == @as(V, @splat('\r')), one, zero);
            const is_tab = @select(u1, chunk == @as(V, @splat('\t')), one, zero);
            const horizontal = is_space | is_cr | is_tab;

            if (std.simd.firstIndexOfValue(horizontal, 0)) |first_non_horizontal| {
                self.current.offset += first_non_horizontal;
                self.current.column += first_non_horizontal;
                return;
            }

            self.current.offset += lanes;
            self.current.column += lanes;
        }
    }
}

fn isNumber(char: u8) bool {
    return char >= '0' and char <= '9';
}

fn isLetter(char: u8) bool {
    return (char >= 'a' and char <= 'z') or (char >= 'A' and char <= 'Z');
}

fn docblock(self: *Self) !Token {
    _ = self.advance(); // Skip third `/`

    var block = std.ArrayList(u8).empty;
    defer block.deinit(self.allocator);

    while (!self.isEOF()) {
        while (!self.isEOF()) {
            const char: u8 = self.peek();

            if (char == '\n') {
                self.current.line += 1;
                self.current.column = 0;
                _ = self.advance();

                try block.append(self.allocator, '\n');
                break;
            } else {
                try block.append(self.allocator, char);
            }

            _ = self.advance();
        }

        self.skipWhitespaces();

        if (self.peek() != '/' or self.peekNext() != '/' or self.peekNextNext() != '/') {
            break;
        } else {
            _ = self.advance();
            _ = self.advance();
            _ = self.advance();
        }
    }

    const trimmed = std.mem.trim(u8, block.items, " ");
    const result = try self.allocator.alloc(u8, trimmed.len);
    std.mem.copyForwards(u8, result, trimmed);

    return self.makeToken(
        .Docblock,
        .{
            .String = result,
        },
    );
}

fn atIdentifier(self: *Self) Token {
    self.current.start = self.current.offset;
    self.current.start_line = self.current.line;
    self.current.start_column = self.current.column;

    if (self.current.offset >= self.source.len or self.advance() != '"') {
        return self.makeToken(
            .Error,
            .{
                .String = "Unterminated identifier.",
            },
        );
    }

    const string_token = self.string(false);
    if (string_token.tag == .Error) {
        return string_token;
    }

    self.token_index += 1;
    return .{
        .tag = .Identifier,
        .lexeme = string_token.literal.String,
        .literal = string_token.literal,
        .offset = self.current.start - 1,
        .line = self.line_offset + self.current.start_line,
        .column = self.column_offset + self.current.start_column,
        .source = self.source,
        .script_name = self.script_name,
    };
}

fn simdPlainIdentifier(self: *Self) void {
    if (std.simd.suggestVectorLength(u8)) |lanes| {
        const V = @Vector(lanes, u8);

        while (self.source[self.current.offset..].len >= lanes) {
            const chunk: V = @bitCast(self.source[self.current.offset..][0..lanes].*);
            const one: @Vector(lanes, u1) = @splat(1);
            const zero: @Vector(lanes, u1) = @splat(0);
            const lowercased: V = chunk | @as(V, @splat(0x20));

            const is_alpha = @select(
                u1,
                (lowercased -% @as(V, @splat('a'))) <= @as(V, @splat('z' - 'a')),
                one,
                zero,
            );
            const is_digit = @select(
                u1,
                (chunk -% @as(V, @splat('0'))) <= @as(V, @splat(9)),
                one,
                zero,
            );
            const is_underscore = @select(
                u1,
                chunk == @as(V, @splat('_')),
                one,
                zero,
            );

            const is_plain_identifier = is_alpha | is_digit | is_underscore;

            if (std.simd.firstIndexOfValue(is_plain_identifier, 0)) |first_non_identifier_char| {
                self.current.offset += first_non_identifier_char;
                self.current.column += first_non_identifier_char;
                return;
            }

            self.current.offset += lanes;
            self.current.column += lanes;
        }
    }
}

fn identifier(self: *Self) Token {
    self.simdPlainIdentifier();

    while (isLetter(self.peek()) or isNumber(self.peek()) or self.peek() == '_') {
        _ = self.advance();
    }

    const literal = self.source[self.current.start..self.current.offset];
    const keywordOpt = Token.keywords.get(literal);

    if (keywordOpt) |keyword| {
        if (keyword == .As) {
            if (self.match('?')) {
                return self.makeToken(.AsQuestion, Token.NoLiteral);
            }

            if (self.match('!')) {
                return self.makeToken(.AsBang, Token.NoLiteral);
            }
        }

        return self.makeToken(keyword, .{ .String = literal });
    } else {
        return self.makeToken(.Identifier, .{ .String = literal });
    }
}

fn simdNumber(self: *Self) void {
    if (std.simd.suggestVectorLength(u8)) |lanes| {
        const V = @Vector(lanes, u8);

        while (self.source[self.current.offset..].len >= lanes) {
            const chunk: V = @bitCast(self.source[self.current.offset..][0..lanes].*);
            const one: @Vector(lanes, u1) = @splat(1);
            const zero: @Vector(lanes, u1) = @splat(0);

            const is_digit = @select(
                u1,
                (chunk -% @as(V, @splat('0'))) <= @as(V, @splat(9)),
                one,
                zero,
            );
            const is_underscore = @select(
                u1,
                chunk == @as(V, @splat('_')),
                one,
                zero,
            );

            const is_number = is_digit | is_underscore;

            if (std.simd.firstIndexOfValue(is_number, 0)) |first_non_number_char| {
                self.current.offset += first_non_number_char;
                self.current.column += first_non_number_char;
                return;
            }

            self.current.offset += lanes;
            self.current.column += lanes;
        }
    }
}

fn number(self: *Self) Token {
    self.simdNumber();

    while (isNumber(self.peek()) or self.peek() == '_')
        _ = self.advance();

    if (self.source[self.current.offset - 1] == '_') {
        return self.makeToken(.Error, .{ .String = "'_' must be between digits" });
    }

    var is_double = false;
    if (self.peek() == '.' and isNumber(self.peekNext())) {
        is_double = true;
        _ = self.advance(); // Consume .

        self.simdNumber();

        while (isNumber(self.peek()) or self.peek() == '_')
            _ = self.advance();
    }

    if (self.source[self.current.offset - 1] == '_') {
        return self.makeToken(.Error, .{ .String = "'_' must be between digits" });
    }

    const double = if (is_double)
        std.fmt.parseFloat(v.Double, self.source[self.current.start..self.current.offset]) catch {
            return self.makeToken(.Error, .{ .String = "double overflow" });
        }
    else
        null;

    const int = if (!is_double)
        std.fmt.parseInt(i64, self.source[self.current.start..self.current.offset], 10) catch {
            return self.makeToken(.Error, .{ .String = "int overflow" });
        }
    else
        null;

    return if (is_double)
        self.makeToken(.DoubleValue, .{ .Double = double.? })
    else if (int.? < 0)
        self.makeToken(.IntegerValue, .{ .Integer = @intCast(int.?) })
    else
        self.makeToken(.UnsignedIntegerValue, .{ .UnsignedInteger = @intCast(int.?) });
}

fn byte(self: *Self) Token {
    const is_escape_sequence = self.match('\\');
    const literal_integer: ?u8 = if (!self.isEOF()) literal: {
        const char = self.advance();

        if (!is_escape_sequence) {
            break :literal char;
        }

        break :literal switch (char) {
            '0' => 0,
            'a' => 0x07,
            'b' => 0x08,
            'f' => 0x0c,
            'n' => '\n',
            'r' => '\r',
            't' => '\t',
            'v' => 0x0b,
            '\\' => '\\',
            '\'' => '\'',
            '"' => '"',
            else => return self.makeToken(.Error, .{ .String = "Invalid escape sequence in char literal." }),
        };
    } else null;

    // Skip closing
    if (self.isEOF() or self.peek() != '\'') {
        return self.makeToken(.Error, .{ .String = "Unterminated char literal." });
    } else {
        _ = self.advance();
    }

    return self.makeToken(.IntegerValue, .{ .Integer = @intCast(literal_integer.?) });
}

fn binary(self: *Self) Token {
    var peeked: u8 = self.peek();
    if (peeked == '_') {
        return self.makeToken(.Error, .{ .String = "'_' must be between digits" });
    }

    while (peeked == '0' or peeked == '1' or peeked == '_') {
        _ = self.advance();

        peeked = self.peek();
    }

    if (self.source[self.current.offset - 1] == '_') {
        return self.makeToken(.Error, .{ .String = "'_' must be between digits" });
    }

    return self.makeToken(
        .UnsignedIntegerValue,
        .{
            .UnsignedInteger = std.fmt.parseInt(
                v.UnsignedInteger,
                self.source[self.current.start + 2 .. self.current.offset],
                2,
            ) catch {
                return self.makeToken(.Error, .{ .String = "int overflow" });
            },
        },
    );
}

fn hexa(self: *Self) Token {
    if (self.peek() == '_') {
        return self.makeToken(.Error, .{ .String = "'_' must be between digits" });
    }

    if (self.isEOF()) {
        return self.makeToken(.Error, .{ .String = "Unterminated hexa literal" });
    }

    _ = self.advance(); // Consume 'x'
    var peeked: u8 = self.peek();
    var digits: usize = 0;
    while (!self.isEOF() and (isNumber(peeked) or (peeked >= 'A' and peeked <= 'F') or (peeked >= 'a' and peeked <= 'f') or peeked == '_')) {
        _ = self.advance();

        peeked = self.peek();
        digits += 1;
    }

    if (self.isEOF() or digits == 0) {
        return self.makeToken(.Error, .{ .String = "Unterminated hexa literal" });
    }

    if (self.source[self.current.offset - 1] == '_') {
        return self.makeToken(.Error, .{ .String = "'_' must be between digits" });
    }

    return self.makeToken(
        .UnsignedIntegerValue,
        .{
            .UnsignedInteger = std.fmt.parseInt(
                v.UnsignedInteger,
                self.source[self.current.start + 2 .. self.current.offset],
                16,
            ) catch {
                return self.makeToken(.Error, .{ .String = "int overflow" });
            },
        },
    );
}

fn pattern(self: *Self) Token {
    if (self.isEOF() or self.advance() != '"') {
        return self.makeToken(.Error, .{ .String = "Unterminated pattern." });
    }

    while ((self.peek() != '"' or self.peekNext() == '"') and !self.isEOF()) {
        if (self.peek() == '\n') {
            return self.makeToken(.Error, .{ .String = "Unterminated pattern." });
        } else if (self.peek() == '\\' and self.peekNext() == '"') {
            // Escaped pattern delimiter, go past it
            _ = self.advance();
        }

        _ = self.advance();
    }

    if (self.isEOF()) {
        return self.makeToken(.Error, .{ .String = "Unterminated pattern." });
    } else {
        _ = self.advance();
    }

    return self.makeToken(
        .Pattern,
        if (self.current.offset - self.current.start > 0)
            .{ .String = self.source[(self.current.start + 2)..(self.current.offset - 1)] }
        else
            Token.NoLiteral,
    );
}

fn string(self: *Self, multiline: bool) Token {
    const delimiter: u8 = if (multiline) '`' else '"';
    while (self.peek() != delimiter and !self.isEOF()) {
        if (self.peek() == '\n' and !multiline) {
            return self.makeToken(.Error, .{ .String = "Unterminated string." });
        } else if (self.peek() == '\\' and self.peekNext() == delimiter) {
            // Escaped string delimiter, go past it
            _ = self.advance();
        } else if (self.peek() == '\\' and self.peekNext() == '{') {
            // Escaped interpolation delimiter, go past it
            _ = self.advance();
        } else if (self.peek() == '\\' and self.peekNext() == '\\') {
            // Escaped backslash, go past it
            _ = self.advance();
        } else if (self.peek() == '{') {
            if (!self.scanInterpolation(multiline)) {
                return self.makeToken(.Error, .{ .String = "Unterminated string." });
            }

            continue;
        } else if (self.peek() == '\n') {
            self.current.line += 1;
        }

        _ = self.advance();
    }

    if (self.isEOF()) {
        return self.makeToken(.Error, .{ .String = "Unterminated string." });
    } else {
        _ = self.advance();
    }

    return self.makeToken(
        .String,
        if (self.current.offset - self.current.start > 0)
            .{ .String = self.source[(self.current.start + 1)..(self.current.offset - 1)] }
        else
            Token.NoLiteral,
    );
}

/// Scans interpolation as buzz tokens so nested strings, blocks, and comments delimit correctly.
fn scanInterpolation(self: *Self, multiline: bool) bool {
    var interpolation_scanner = Self.init(
        self.allocator,
        self.script_name,
        self.source[self.current.offset + 1 ..],
    );
    var brace_depth: usize = 0;

    while (true) {
        const previous_offset = interpolation_scanner.current.offset;
        const token = interpolation_scanner.scanToken() catch return false;

        switch (token.tag) {
            .LeftBrace => brace_depth += 1,
            .RightBrace => {
                if (brace_depth == 0) {
                    return self.consumeStringBytes(interpolation_scanner.current.offset + 1, multiline);
                }

                brace_depth -= 1;
            },
            .Eof => return false,
            .Error => if (interpolation_scanner.current.offset <= previous_offset) {
                return false;
            },
            else => {},
        }
    }
}

/// Advances bytes that belong to a string while preserving the scanner's multiline rules.
fn consumeStringBytes(self: *Self, len: usize, multiline: bool) bool {
    for (0..len) |_| {
        if (self.peek() == '\n') {
            if (!multiline) {
                return false;
            }

            self.current.line += 1;
        }

        _ = self.advance();
    }

    return true;
}

fn isEOF(self: *Self) bool {
    return self.current.offset >= self.source.len or self.source[self.current.offset] == 0;
}

fn peek(self: *Self) u8 {
    if (self.isEOF()) {
        return '\x00';
    }

    return self.source[self.current.offset];
}

fn peekNext(self: *Self) u8 {
    if (self.current.offset + 1 >= self.source.len) {
        return '\x00';
    }

    return self.source[self.current.offset + 1];
}

fn peekNextNext(self: *Self) u8 {
    if (self.current.offset + 2 >= self.source.len) {
        return '\x00';
    }

    return self.source[self.current.offset + 2];
}

fn advance(self: *Self) u8 {
    const char = self.source[self.current.offset];

    self.current.offset += 1;
    self.current.column += 1;

    return char;
}

fn match(self: *Self, expected: u8) bool {
    if (self.isEOF()) {
        return false;
    }

    if (self.source[self.current.offset] != expected) {
        return false;
    }

    self.current.offset += 1;
    return true;
}

fn makeToken(self: *Self, tag: Token.Tag, literal: Token.Literal) Token {
    self.token_index += 1;
    return Token{
        .tag = tag,
        .lexeme = self.source[self.current.start..self.current.offset],
        .literal = literal,
        .offset = self.current.start,
        .line = self.line_offset + self.current.start_line,
        .column = self.column_offset + self.current.start_column,
        .source = self.source,
        .script_name = self.script_name,
    };
}

pub fn highlight(self: *Self, out: *std.Io.Writer, true_color: bool) void {
    var previous_offset: usize = 0;
    var token = self.scanToken() catch unreachable;
    while (token.tag != .Eof and token.tag != .Error) {
        const token_end = self.current.offset;
        const source_lexeme = self.source[token.offset..token_end];

        // If there some whitespace or comments between tokens?
        // In gray because either whitespace or comment
        if (token.offset > previous_offset) {
            if (true_color) {
                out.print(
                    "{s}{s}{s}",
                    .{
                        Color.comment,
                        self.source[previous_offset..token.offset],
                        Color.reset,
                    },
                ) catch unreachable;
            } else {
                out.print(
                    "{s}{s}{s}{s}",
                    .{
                        if (builtin.os.tag == .windows) Color.bright_black else Color.dim,
                        if (builtin.os.tag == .windows) "" else Color.black,
                        self.source[previous_offset..token.offset],
                        Color.reset,
                    },
                ) catch unreachable;
            }
        }

        out.print(
            "{s}{s}{s}",
            .{
                switch (token.tag) {
                    // Operators
                    .Greater,
                    .Less,
                    .Plus,
                    .Minus,
                    .Star,
                    .Slash,
                    .AntiSlash,
                    .Percent,
                    .Equal,
                    .EqualEqual,
                    .BangEqual,
                    .BangGreater,
                    .GreaterEqual,
                    .LessEqual,
                    .QuestionQuestion,
                    .ShiftLeft,
                    .ShiftRight,
                    .Xor,
                    .Bor,
                    .Bnot,
                    .Ud,
                    .Void,
                    .True,
                    .False,
                    .Null,
                    .Or,
                    .And,
                    .As,
                    .Return,
                    .If,
                    .Else,
                    .While,
                    .For,
                    .ForEach,
                    .Break,
                    .Continue,
                    .Final,
                    .Fun,
                    .In,
                    .Str,
                    .Int,
                    .UInt,
                    .Double,
                    .Bool,
                    .Pat,
                    .Do,
                    .Until,
                    .Is,
                    .Object,
                    .Obj,
                    .Static,
                    .Protocol,
                    .Enum,
                    .Throw,
                    .Catch,
                    .Try,
                    .Test,
                    .Function,
                    .Import,
                    .Export,
                    .Extern,
                    .From,
                    .Fib,
                    .Resume,
                    .Resolve,
                    .Yield,
                    .Any,
                    .Zdef,
                    .Type,
                    .TypeOf,
                    .Var,
                    .Question,
                    .AsQuestion,
                    .AsBang,
                    .Out,
                    .Namespace,
                    .Range,
                    .Mut,
                    .PlusEqual,
                    .MinusEqual,
                    .StarEqual,
                    .SlashEqual,
                    .ShiftRightEqual,
                    .ShiftLeftEqual,
                    .XorEqual,
                    .BorEqual,
                    .BnotEqual,
                    .PercentEqual,
                    .AmpersandEqual,
                    .Match,
                    => if (true_color)
                        Color.keyword
                    else if (builtin.os.tag == .windows)
                        Color.bright_magenta
                    else
                        Color.magenta,
                    // Punctuation
                    .LeftBracket,
                    .RightBracket,
                    .LeftParen,
                    .RightParen,
                    .LeftBrace,
                    .RightBrace,
                    .Dot,
                    .Comma,
                    .Semicolon,
                    .Bang,
                    .Colon,
                    .DoubleColon,
                    .Arrow,
                    .DoubleArrow,
                    .Ampersand,
                    .Spread,
                    => if (true_color) Color.punctuation else Color.bright_white,
                    .IntegerValue,
                    .UnsignedIntegerValue,
                    .DoubleValue,
                    => if (true_color) Color.number else Color.yellow,
                    .String, .Pattern => if (true_color) Color.string else Color.green,
                    .Identifier => "",
                    .Docblock => if (true_color)
                        Color.comment
                    else if (builtin.os.tag == .windows)
                        Color.bright_black
                    else
                        Color.dim,
                    .Eof, .Error => unreachable,
                },
                source_lexeme,
                Color.reset,
            },
        ) catch unreachable;

        previous_offset = token_end;

        token = self.scanToken() catch unreachable;
    }

    if (previous_offset < self.source.len) {
        out.writeAll(self.source[previous_offset..]) catch unreachable;
    }
}

test "highlight preserves free identifier source spelling" {
    var out = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer out.deinit();

    var scanner = Self.init(std.testing.allocator, "test", "@\"hello\"");
    scanner.highlight(&out.writer, false);

    try std.testing.expectEqualStrings("@\"hello\"\x1b[0m", out.written());
}

test "highlight preserves unterminated free identifier source" {
    var out = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer out.deinit();

    var scanner = Self.init(std.testing.allocator, "test", "@\"hello");
    scanner.highlight(&out.writer, false);

    try std.testing.expectEqualStrings("@\"hello", out.written());
}

pub const Color = struct {
    pub const black = "\x1b[30m";
    pub const red = "\x1b[31m";
    pub const green = "\x1b[32m";
    pub const yellow = "\x1b[33m";
    pub const blue = "\x1b[34m";
    pub const magenta = "\x1b[35m";
    pub const cyan = "\x1b[36m";
    pub const white = "\x1b[37m";
    pub const bright_black = "\x1b[90m";
    pub const bright_red = "\x1b[91m";
    pub const bright_green = "\x1b[92m";
    pub const bright_yellow = "\x1b[93m";
    pub const bright_blue = "\x1b[94m";
    pub const bright_magenta = "\x1b[95m";
    pub const bright_cyan = "\x1b[96m";
    pub const bright_white = "\x1b[97m";
    pub const dim = "\x1b[1m";
    pub const bold = "\x1b[2m";
    pub const reset = "\x1b[0m";

    pub const comment = "\x1b[38;2;99;106;114m";
    pub const keyword = "\x1b[38;2;249;140;63m";
    pub const punctuation = "\x1b[38;2;255;215;0m";
    pub const number = "\x1b[38;2;249;175;79m";
    pub const string = "\x1b[38;2;127;217;98m";
};
