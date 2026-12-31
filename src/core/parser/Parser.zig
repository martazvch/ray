const std = @import("std");
const ArenaAllocator = std.heap.ArenaAllocator;
const Allocator = std.mem.Allocator;
const ArrayList = std.ArrayList;
const MultiArrayList = std.MultiArrayList;
const FieldEnum = std.meta.FieldEnum;

const GenReport = @import("misc").reporter.GenReport;
const Ast = @import("Ast.zig");
const Expr = Ast.Expr;
const Node = Ast.Node;
const TokenIndex = Ast.TokenIndex;
const ParserMsg = @import("parser_msg.zig").ParserMsg;
const Span = @import("Lexer.zig").Span;
const Token = @import("Lexer.zig").Token;
const oom = @import("misc").oom;

source: []const u8,
errs: ArrayList(ParserReport),
allocator: Allocator,
token_tags: []const Token.Tag,
token_spans: []const Span,
token_idx: usize,
nodes: ArrayList(Node),
ctx: Context,

const Self = @This();
pub const ParserReport = GenReport(ParserMsg);
const Context = struct {
    panic_mode: bool,
    in_cond: bool,
    in_group: bool,
    in_trait: bool,
    label: ?TokenIndex,
    extern_label: ?TokenIndex,

    pub const empty: Context = .{
        .panic_mode = false,
        .in_cond = false,
        .in_group = false,
        .in_trait = false,
        .label = null,
        .extern_label = null,
    };

    pub fn setAndGetPrevious(self: *Context, comptime f: FieldEnum(Context), value: @FieldType(Context, @tagName(f))) @TypeOf(value) {
        const val = @field(self, @tagName(f));
        @field(self, @tagName(f)) = value;

        return val;
    }

    pub fn isExtern(self: Context) bool {
        return self.extern_label != null;
    }
};

const Error = error{Err};

pub fn init(allocator: Allocator) Self {
    return .{
        .allocator = allocator,
        .source = undefined,
        .errs = .empty,
        .nodes = .empty,
        .token_idx = 0,
        .token_spans = undefined,
        .token_tags = undefined,
        .ctx = .empty,
    };
}

/// Parses the token stream
pub fn parse(self: *Self, source: [:0]const u8, token_tags: []const Token.Tag, token_spans: []const Span) Ast {
    self.source = source;
    self.token_tags = token_tags;
    self.token_spans = token_spans;

    self.skipNewLines();

    while (!self.match(.eof)) {
        const stmt = self.declaration() catch {
            self.synchronize();
            continue;
        };
        self.nodes.append(self.allocator, stmt) catch oom();

        // If EOF, exit
        if (self.match(.eof)) break;

        // After each nodes we expect a new line
        if (!self.check(.new_line) and self.prev(.tag) != .new_line) {
            const start = self.prev(.span).end;
            self.errAtSpan(.{ .start = start, .end = start + 1 }, .expect_new_line) catch {};
            self.synchronize();
        }

        self.skipNewLines();
    }

    return .{
        .source = source,
        .token_tags = token_tags,
        .token_spans = token_spans,
        .nodes = self.nodes.toOwnedSlice(self.allocator) catch oom(),
    };
}

fn TokenFieldType(kind: anytype) type {
    return switch (kind) {
        .span => Span,
        .tag => Token.Tag,
        else => @compileError("Parser's 'next' function can accept only '.tag' and '.span' literal"),
    };
}

/// `kind` should be `.tag` or `.span`
fn prev(self: *const Self, kind: anytype) TokenFieldType(kind) {
    return self.getTkField(kind, self.token_idx - 1);
}

/// `kind` should be `.tag` or `.span`
fn current(self: *const Self, kind: anytype) TokenFieldType(kind) {
    return self.getTkField(kind, self.token_idx);
}

/// `kind` should be `.tag` or `.span`
fn getTkField(self: *const Self, kind: anytype, idx: usize) TokenFieldType(kind) {
    return switch (kind) {
        .span => self.token_spans[idx],
        .tag => self.token_tags[idx],
        else => @compileError("Parser's 'next' function can accept only '.tag' and '.span' literal"),
    };
}

fn getTag(self: *const Self, index: usize) Token.Tag {
    return self.token_tags[index];
}

fn advance(self: *Self) void {
    self.token_idx += 1;
}

/// Returns *true* if the current token is of the asked type and
/// advance the `current` field to next one. Otherwise, returns *false*
fn match(self: *Self, kind: Token.Tag) bool {
    if (!self.check(kind)) {
        return false;
    }

    self.advance();
    return true;
}

fn matchAndSkip(self: *Self, kind: Token.Tag) bool {
    const res = self.match(kind);
    self.skipNewLines();
    return res;
}

/// Checks if we currently are at a token
fn check(self: *const Self, kind: Token.Tag) bool {
    return self.token_tags[self.token_idx] == kind;
}

/// Checks token tag at index from current token index
fn checkRelative(self: *const Self, kind: Token.Tag, index: usize) bool {
    return self.token_tags[self.token_idx + index] == kind;
}

fn skipNewLines(self: *Self) void {
    while (self.check(.new_line)) {
        self.advance();
    }
}

/// Expect a specific type, otherwise it's an error and we enter
/// *panic* mode
fn expect(self: *Self, kind: Token.Tag, error_kind: ParserMsg) !void {
    if (self.match(kind)) {
        return;
    }

    return self.errAtCurrent(error_kind);
}

/// Expect a specific type, otherwise it's an error and we enter
/// *panic* mode. Error will mark the previous token
fn expectOrErrAtPrev(self: *Self, kind: Token.Tag, error_kind: ParserMsg) !void {
    return self.expectOrErrAtToken(kind, error_kind, self.token_idx - 1);
}

/// Expect a specific token tag, otherwise it's an error and we enter
/// *panic* mode. Allow to pass a token to be marked as initial error
/// (usefull for example when unclosed parenthesis, we give the first)
fn expectOrErrAtToken(self: *Self, kind: Token.Tag, error_kind: ParserMsg, tk: TokenIndex) !void {
    if (self.match(kind)) return;

    return self.errAt(tk, error_kind);
}

fn errAtCurrent(self: *Self, error_kind: ParserMsg) Error {
    return self.errAt(self.token_idx, error_kind);
}

fn errAtPrev(self: *Self, error_kind: ParserMsg) Error {
    return self.errAt(self.token_idx - 1, error_kind);
}

/// If error already encountered and in the same statement parsing,
/// we exit, let synchronize and resume. It is likely that if we
/// are already in panic mode, the following errors are just
/// consequencies of actual bad statement
fn errAt(self: *Self, token: TokenIndex, error_kind: ParserMsg) Error {
    if (self.ctx.panic_mode) return error.Err;

    self.ctx.panic_mode = true;

    const span = self.token_spans[token];
    const report = ParserReport.err(error_kind, span.start, span.end);
    self.errs.append(self.allocator, report) catch oom();

    return error.Err;
}

/// If error already encountered and in the same statement parsing,
/// we exit, let synchronize and resume. It is likely that if we
/// are already in panic mode, the following errors are just
/// consequencies of actual bad statement
fn errAtSpan(self: *Self, span: Span, error_kind: ParserMsg) Error {
    if (self.ctx.panic_mode) return error.Err;

    self.ctx.panic_mode = true;

    const report = ParserReport.err(error_kind, span.start, span.end);
    self.errs.append(self.allocator, report) catch oom();

    return error.Err;
}

fn toSource(self: *const Self, token: TokenIndex) []const u8 {
    return self.getTkField(.span, token).text(self.source);
}

fn synchronize(self: *Self) void {
    self.ctx.panic_mode = false;

    while (!self.check(.eof)) {
        if (self.isAtVarDecl(true)) return;

        switch (self.token_tags[self.token_idx]) {
            .@"enum",
            .@"extern",
            .@"fn",
            .@"for",
            .@"if",
            .left_brace,
            .match,
            .@"return",
            .@"struct",
            .trait,
            .@"union",
            .use,
            .@"while",
            => return,
            else => self.advance(),
        }
    }
}

fn declaration(self: *Self) Error!Node {
    const decl = try self.declarationNode();
    return decl orelse self.statement();
}

fn declarationNode(self: *Self) Error!?Node {
    return if (self.isAtVarDecl(true))
        try self.varDecl()
    else if (self.match(.@"fn"))
        try self.fnDecl()
    else if (self.match(.@"struct"))
        try self.structDecl()
    else if (self.match(.trait))
        try self.traitDecl()
    else if (self.match(.@"enum"))
        try self.enumDecl()
    else if (self.match(.@"union"))
        try self.unionDecl(false)
    else if (self.match(.@"error"))
        try self.unionDecl(true)
    else if (self.match(.use))
        try self.use()
    else if (self.match(.@"extern")) {
        if (self.ctx.extern_label != null) {
            return self.errAtPrev(.already_in_extern);
        }

        if (self.match(.string)) {
            const extern_label = self.token_idx - 1;
            self.ctx.extern_label = extern_label;
            defer self.ctx.extern_label = null;
            self.skipNewLines();

            if (self.match(.@"fn")) {
                return try self.fnDecl();
            }
            if (self.matchAndSkip(.left_brace)) {
                return try self.externBlockDecl(extern_label);
            }

            return self.errAtPrev(.invalid_extern);
        }

        // Placeholder to trigger `isExtern` method on context
        self.ctx.extern_label = 0;
        defer self.ctx.extern_label = null;
        return try self.externDecl();
    } else null;
}

fn externDecl(self: *Self) Error!Node {
    if (self.match(.@"struct")) {
        return self.structDecl();
    }
    if (self.match(.@"enum")) {
        return self.enumDecl();
    }

    if (self.match(.@"fn") or self.match(.left_brace)) {
        return self.errAtPrev(.expect_extern_lib_name);
    }

    return self.errAtPrev(.invalid_extern);
}

fn externBlockDecl(self: *Self, extern_label: TokenIndex) Error!Node {
    var decls: ArrayList(Node) = .empty;

    while (!self.match(.eof) and !self.match(.right_brace)) {
        const decl = try self.declarationNode() orelse return self.errAtPrev(.invalid_extern);
        decls.append(self.allocator, decl) catch oom();
        self.skipNewLines();
    }

    return .{ .extern_block = .{
        .name = extern_label,
        .decls = decls.toOwnedSlice(self.allocator) catch oom(),
    } };
}

/// Peeks past 'ident (',' ident)*' to see if a declaration colon follows
/// Does not consume any tokens
fn isAtVarDecl(self: *const Self, allow_multiple: bool) bool {
    if (!self.check(.identifier)) return false;

    var i = self.token_idx + 1;

    if (allow_multiple) {
        while (self.getTag(i) == .comma) : (i += 2) {
            if (self.getTag(i + 1) != .identifier) return false;
        }
    }

    if (self.getTag(i) != .colon) return false;

    return !isLabelTarget(self.getTag(i + 1));
}

/// Whether `tag` is something a label can point at: `for`, `while`, `if` or block
fn isLabelTarget(tag: Token.Tag) bool {
    return switch (tag) {
        .@"for", .@"while", .@"if", .left_brace => true,
        else => false,
    };
}

fn enumDecl(self: *Self) Error!Node {
    const tk = self.token_idx - 1;
    try self.expect(.identifier, .expectName("enum"));
    const name = self.token_idx - 1;
    const is_extern = self.ctx.setAndGetPrevious(.extern_label, null) != null;

    try self.expect(.left_brace, .expectBraceBefore("enum"));
    self.skipNewLines();

    var tags: ArrayList(Ast.EnumDecl.Tag) = .empty;
    while (!self.check(.@"fn") and !self.check(.impl) and !self.check(.right_brace) and !self.check(.eof)) {
        const tag = try self.enumTag();
        tags.append(self.allocator, tag) catch oom();
        if (!self.matchAndSkip(.comma)) break;
    }

    const functions, const traits = try self.containerFnDecls("enum");

    if (is_extern) {
        try self.checkExternDecl(name, .@"enum", functions.len, traits.len);
    }

    return .{ .enum_decl = .{
        .tk = tk,
        .name = name,
        .tags = tags.toOwnedSlice(self.allocator) catch oom(),
        .functions = functions,
        .traits = traits,
        .is_extern = is_extern,
    } };
}

fn enumTag(self: *Self) Error!Ast.EnumDecl.Tag {
    try self.expect(.identifier, .non_ident_tag_name);
    const name = self.token_idx - 1;
    self.skipNewLines();

    const value = if (self.check(.comma) or self.check(.@"fn") or self.check(.right_brace) or self.check(.impl))
        null
    else value: {
        try self.expect(.equal, .expect_equal_enum_discr);
        const value = try self.parsePrecedenceExpr(0);
        self.skipNewLines();
        break :value value;
    };

    return .{ .name = name, .value = value };
}

fn fnDecl(self: *Self) Error!Node {
    const name = try self.expectFnName();
    const is_extern = self.ctx.isExtern();

    try self.expect(.left_paren, .expect_paren_after_fn_name);
    self.skipNewLines();
    const params_res = try self.fnParams(false);
    try self.expect(.right_paren, .expect_paren_after_fn_params);

    const return_type = try self.fnReturnType();
    self.skipNewLines();

    if (return_type) |ret| if (ret.* == .parametric) {
        return self.errAtPrev(.parapoly_parametric_return);
    };

    const body: ?Ast.Block, const has_callable = body: {
        if (!self.match(.left_brace)) {
            if (self.ctx.in_trait or is_extern) {
                break :body .{ null, false };
            } else {
                return self.errAtPrev(.expectBraceBefore("function"));
            }
        }

        if (is_extern) {
            return self.errAtPrev(.extern_fn_has_body);
        }

        const block_expr, const has_callable = try self.block();
        break :body .{ block_expr.block, has_callable };
    };

    if (is_extern and params_res.is_parapoly) {
        return self.errAt(name, .parapoly_extern_fn);
    }

    return .{ .fn_decl = .{
        .name = name,
        .params = params_res.decls,
        .body = body,
        .return_type = return_type,
        .has_callable = has_callable,
        .is_closure = false,
        .extern_lib = self.ctx.extern_label,
        .is_parapoly = params_res.is_parapoly,
    } };
}

fn expectFnName(self: *Self) Error!TokenIndex {
    if (self.match(.identifier) or
        self.match(.minus) or
        self.match(.plus) or
        self.match(.star) or
        self.match(.slash))
    {
        return self.token_idx - 1;
    }

    return self.errAtCurrent(.expect_fn_name);
}

const ParamsRes = struct {
    decls: []Ast.VarDecl,
    is_parapoly: bool,
};
fn fnParams(self: *Self, is_closure: bool) Error!ParamsRes {
    const closing_token: Token.Tag = if (is_closure) .pipe else .right_paren;
    var params: ArrayList(Ast.VarDecl) = .empty;
    var param_names: ArrayList(TokenIndex) = .empty;
    var named_started = false;
    var is_parapoly = false;

    while (!self.check(closing_token)) {
        defer param_names.clearRetainingCapacity();

        if (self.check(.eof)) {
            return self.errAtPrev(.expect_paren_after_fn_params);
        }

        if (params.items.len == 255) return self.errAtCurrent(
            .{ .too_many_fn_args = .{ .what = "parameter" } },
        );

        self: {
            if (params.items.len > 0) {
                if (self.match(.self)) {
                    return self.errAtPrev(.self_as_non_first_param);
                }
                break :self;
            }
            if (is_closure) break :self;

            var name_idx = self.token_idx;
            const ty = self.allocator.create(Ast.Type) catch oom();

            // Copy self
            if (self.match(.self)) {
                ty.* = .{ .self = name_idx };
            }
            // Mutable pointer *self
            else if (self.match(.star)) {
                try self.selfPointer(ty, false);
                name_idx += 1;
            }
            // Constant pointer &self
            else if (self.match(.ampersand)) {
                try self.selfPointer(ty, true);
                name_idx += 1;
            }
            // No self parameter
            else {
                break :self;
            }

            if (self.match(.colon)) {
                return self.errAtCurrent(.typed_self);
            }

            if (self.match(.equal)) {
                return self.errAtCurrent(.default_value_self);
            }

            // Potential other argument following self
            _ = self.match(.comma);

            params.append(self.allocator, .{
                .name = name_idx,
                .typ = ty,
                .value = null,
                .is_const = true,
            }) catch oom();
            continue;
        }

        while (self.match(.identifier)) {
            param_names.append(self.allocator, self.token_idx - 1) catch oom();
            if (!self.match(.comma)) break;
        }

        if (param_names.items.len == 0) {
            try self.expect(.identifier, .expectName("parameter"));
        }

        const typ = if (self.match(.colon) and !self.check(.equal)) try self.parseType() else null;
        if (typ) |t| {
            is_parapoly = is_parapoly or t.* == .parametric;
        }

        const value = if (self.match(.equal)) b: {
            named_started = true;
            break :b try self.parsePrecedenceExpr(0);
        } else if (named_started)
            return self.errAtCurrent(.positional_after_default_param)
        else
            null;

        if (typ == null and value == null) {
            //  TODO: change error for ':' or '='
            try self.expect(.colon, .missing_fn_param_type);
        }

        for (param_names.items) |p| {
            params.append(self.allocator, .{
                .name = p,
                .typ = typ,
                .value = value,
                .is_const = true,
            }) catch oom();
        }

        self.skipNewLines();
        if (!self.match(.comma)) break;
        self.skipNewLines();
    }

    return .{
        .decls = params.toOwnedSlice(self.allocator) catch oom(),
        .is_parapoly = is_parapoly,
    };
}

fn selfPointer(self: *Self, ty: *Ast.Type, is_const: bool) Error!void {
    // TODO: error
    try self.expect(.self, undefined);
    const child = self.allocator.create(Ast.Type) catch oom();
    child.* = .{ .self = self.token_idx - 1 };
    ty.* = .{ .pointer = .{
        .token = self.token_idx - 2,
        .child = child,
        .is_const = is_const,
    } };
}

fn fnReturnType(self: *Self) Error!?*Ast.Type {
    return if (self.match(.arrow_small))
        self.parseType()
    else if (self.check(.identifier))
        self.errAtCurrent(.expect_arrow_before_fn_type)
    else
        null;
}

fn structDecl(self: *Self) !Node {
    try self.expect(.identifier, .expectName("structure"));
    const name = self.token_idx - 1;
    const is_extern = self.ctx.setAndGetPrevious(.extern_label, null) != null;
    self.skipNewLines();
    try self.expectOrErrAtPrev(.left_brace, .expectBraceBefore("structure"));
    self.skipNewLines();

    var fields: ArrayList(Ast.VarDecl) = .empty;
    var field_names: ArrayList(TokenIndex) = .empty;
    defer field_names.deinit(self.allocator);

    // If at least one field
    while (!self.check(.@"fn") and !self.check(.impl) and !self.check(.right_brace) and !self.check(.eof)) {
        defer field_names.clearRetainingCapacity();

        if (!self.check(.identifier)) {
            return self.errAtCurrent(.expectName("field"));
        }

        // Support sharing type across fields
        while (self.match(.identifier)) {
            field_names.append(self.allocator, self.token_idx - 1) catch oom();

            if (self.match(.comma)) continue;
        }

        const typ = if (self.match(.colon) and !self.check(.equal)) try self.parseType() else null;
        const value = if (self.match(.equal)) try self.parsePrecedenceExpr(0) else null;

        if (typ == null and value == null) {
            return self.errAtCurrent(.expect_field_type_or_default);
        }

        for (field_names.items) |field_name| {
            fields.append(self.allocator, .{
                .name = field_name,
                .typ = typ,
                .value = value,
                .is_const = true,
            }) catch oom();
        }

        self.skipNewLines();
        if (!self.match(.comma)) break;
        self.skipNewLines();
    }

    // If we are at an identifier, might be a missing comma between fields
    if (self.check(.identifier)) {
        return self.errAtPrev(.missing_comma_after_field);
    }

    const functions, const traits = try self.containerFnDecls("structure");

    if (is_extern) {
        try self.checkExternDecl(name, .@"struct", functions.len, traits.len);
    }

    return .{ .struct_decl = .{
        .name = name,
        .fields = fields.toOwnedSlice(self.allocator) catch oom(),
        .functions = functions,
        .traits = traits,
        .is_extern = is_extern,
    } };
}

fn checkExternDecl(
    self: *Self,
    name: TokenIndex,
    kind: enum { @"enum", @"struct" },
    fn_len: usize,
    trait_len: usize,
) Error!void {
    if (fn_len > 0) {
        return self.errAt(name, .{ .extern_sym_has_decl = .{
            .name = self.toSource(name),
            .sym = if (kind == .@"enum") .@"enum" else .structure,
            .decl = .functions,
        } });
    }
    if (trait_len > 0) {
        return self.errAt(name, .{ .extern_sym_has_decl = .{
            .name = self.toSource(name),
            .sym = if (kind == .@"enum") .@"enum" else .structure,
            .decl = .traits,
        } });
    }
}

fn containerFnDecls(self: *Self, kind: []const u8) Error!struct { []Ast.FnDecl, []Ast.TraitDecl } {
    var functions: ArrayList(Ast.FnDecl) = .empty;
    var traits: ArrayList(Ast.TraitDecl) = .empty;

    while (!self.check(.right_brace) and !self.check(.eof)) {
        if (self.match(.@"fn")) {
            functions.append(self.allocator, (try self.fnDecl()).fn_decl) catch oom();
        } else if (self.match(.impl)) {
            traits.append(self.allocator, (try self.traitDecl()).trait_decl) catch oom();
        } else {
            return self.errAtCurrent(.{ .expect_fn_end_container = .{ .kind = kind } });
        }

        self.skipNewLines();
    }

    try self.expectOrErrAtPrev(.right_brace, .{ .expect_brace_end_container = .{ .kind = kind } });

    return .{
        functions.toOwnedSlice(self.allocator) catch oom(),
        traits.toOwnedSlice(self.allocator) catch oom(),
    };
}

fn traitDecl(self: *Self) !Node {
    try self.expect(.identifier, .expectName("trait"));
    const name = self.token_idx - 1;
    self.skipNewLines();
    try self.expectOrErrAtPrev(.left_brace, .expectBraceBefore("trait"));
    self.skipNewLines();

    self.ctx.in_trait = true;
    defer self.ctx.in_trait = false;
    const functions, const traits = try self.containerFnDecls("trait");

    if (traits.len > 0) {
        return self.errAt(traits[0].name, .trait_impl_trait);
    }

    return .{ .trait_decl = .{
        .name = name,
        .functions = functions,
    } };
}

fn unionDecl(self: *Self, is_err: bool) Error!Node {
    const tk = self.token_idx - 1;
    const name = if (self.matchAndSkip(.identifier)) self.token_idx - 1 else null;
    try self.expect(.left_brace, .expectBraceBefore("union"));
    self.skipNewLines();

    var tags: ArrayList(Ast.UnionDecl.Tag) = .empty;
    while (!self.check(.@"fn") and !self.check(.impl) and !self.check(.right_brace) and !self.check(.eof)) {
        const tag = try self.unionTag();
        tags.append(self.allocator, tag) catch oom();
        if (!self.matchAndSkip(.comma)) break;
    }

    if (is_err and tags.items.len == 0) {
        return self.errAt(name orelse tk, .empty_error_set);
    }

    const functions, const traits = try self.containerFnDecls("union");

    return .{ .union_decl = .{
        .tk = tk,
        .name = name,
        .is_err = is_err,
        .tags = tags.toOwnedSlice(self.allocator) catch oom(),
        .functions = functions,
        .traits = traits,
    } };
}

fn unionTag(self: *Self) Error!Ast.UnionDecl.Tag {
    try self.expect(.identifier, .non_ident_tag_name);
    const name = self.token_idx - 1;
    const payload = if (self.match(.colon)) try self.parseType() else null;

    return .{ .name = name, .payload = payload };
}

fn varDecl(self: *Self) Error!Node {
    const name = self.token_idx;
    self.advance();

    if (self.check(.comma)) {
        return self.multiVarDecl(name);
    }

    const typ = try self.expectTypeOrEmpty();
    const is_const, const value = try self.parseDeclEnd();

    return .{ .var_decl = .{
        .name = name,
        .typ = typ,
        .value = value,
        .is_const = is_const,
    } };
}

fn multiVarDecl(self: *Self, first_name: usize) Error!Node {
    var decls: ArrayList(Ast.VarDecl) = .empty;
    var variables: ArrayList(usize) = .empty;

    while (self.match(.comma)) {
        try self.expect(.identifier, .expectName("variable"));
        variables.append(self.allocator, self.token_idx - 1) catch oom();
    }

    decls.ensureTotalCapacity(self.allocator, variables.items.len) catch oom();

    const typ = try self.expectTypeOrEmpty();
    const is_const, const first_value = try self.parseDeclEnd();

    // First declaration
    decls.appendAssumeCapacity(.{ .name = first_name, .typ = typ, .value = first_value, .is_const = is_const });

    var count: usize = 1;
    // If only one value
    if (!self.check(.comma)) {
        for (variables.items) |var_idx| {
            decls.appendAssumeCapacity(.{ .name = var_idx, .typ = typ, .value = first_value, .is_const = is_const });
        }
    } else while (self.match(.comma)) : (count += 1) {
        if (count > variables.items.len) {
            count -= 1;
            break;
        }

        decls.appendAssumeCapacity(.{
            .name = variables.items[count - 1],
            .typ = typ,
            .value = try self.parsePrecedenceExpr(0),
            .is_const = is_const,
        });
    }

    if (count > 1 and count != variables.items.len + 1) {
        return self.errAt(variables.items[count - 1], .{ .wrong_value_count_var_decl = .{
            .expect = variables.items.len + 1,
        } });
    }

    return .{ .multi_var_decl = .{ .decls = decls.toOwnedSlice(self.allocator) catch oom() } };
}

fn parseDeclEnd(self: *Self) Error!struct { bool, ?*Expr } {
    if (self.match(.equal)) {
        return .{ false, try self.parsePrecedenceExpr(0) };
    }
    if (self.match(.colon)) {
        return .{ true, try self.parsePrecedenceExpr(0) };
    }
    return .{ false, null };
}

fn expectTypeOrEmpty(self: *Self) Error!?*Ast.Type {
    // Called in variable declaration context, knows that there is a ':'
    self.advance();

    // 'name := value' or 'name :: value'
    if (self.check(.equal) or self.check(.colon)) return null;

    return try self.parseType();
}

/// Parses a type. It assumes you know that a type is expected at this place
fn parseType(self: *Self) Error!*Ast.Type {
    const ty = try self.parseUnionType();
    if (!self.match(.bang)) return ty;

    return self.parseErrorType(ty);
}

fn parseUnionType(self: *Self) Error!*Ast.Type {
    const ty = try self.parseScalarType();
    if (!self.check(.pipe)) return ty;

    var types: ArrayList(*Ast.Type) = .empty;
    types.append(self.allocator, ty) catch oom();

    while (self.match(.pipe)) {
        types.append(self.allocator, try self.parseType()) catch oom();
    }

    const u = self.allocator.create(Ast.Type) catch oom();
    u.* = .{ .@"union" = types.toOwnedSlice(self.allocator) catch oom() };
    return u;
}

fn parseScalarType(self: *Self) Error!*Ast.Type {
    const ty = self.allocator.create(Ast.Type) catch oom();

    if (self.match(.identifier)) {
        // Namespaced type
        if (self.check(.dot)) {
            var tokens: ArrayList(TokenIndex) = .empty;
            tokens.append(self.allocator, self.token_idx - 1) catch oom();

            while (self.match(.dot)) {
                try self.expect(.identifier, .non_ident_in_type);
                tokens.append(self.allocator, self.token_idx - 1) catch oom();
            }

            // If there is a number in the chain ike: foo.1.bar, it will be considered
            // as a float by the Lexer
            if (self.check(.float)) return self.errAtCurrent(.non_ident_in_type);

            ty.* = .{ .fields = tokens.toOwnedSlice(self.allocator) catch oom() };
        }
        // Regular type
        else {
            ty.* = .{ .scalar = self.token_idx - 1 };
        }
    }
    // Array
    else if (self.match(.left_bracket)) {
        const openning = self.token_idx - 1;

        var kind: Ast.Type.ArrayKind = .array;

        if (self.match(.identifier)) {
            if (std.mem.eql(u8, self.toSource(self.token_idx - 1), "c")) {
                kind = .c_array;
            } else return self.errAtPrev(
                .{ .array_type_not_c_ident = .{ .found = self.toSource(self.token_idx - 1) } },
            );
        } else if (self.match(.star)) {
            kind = .slice;
        } else if (self.match(.ampersand)) {
            kind = .const_slice;
        }

        try self.expect(.right_bracket, .missing_bracket_array_type);

        if (self.match(.left_paren)) {
            ty.* = .{ .array = .{
                .openning = openning,
                .child = try self.parseType(),
                .kind = kind,
            } };
            try self.expect(.right_paren, .missing_paren_array_type);
        } else {
            ty.* = .{ .array = .{
                .openning = openning,
                .child = try self.parseScalarType(),
                .kind = kind,
            } };
        }
    }
    // Function
    else if (self.match(.@"fn")) {
        var span: Span = .{ .start = self.token_idx - 1, .end = undefined };

        var params: ArrayList(*Ast.Type) = .empty;
        try self.expect(.left_paren, .expect_paren_after_fn_name);

        while (!self.check(.right_paren) and !self.check(.eof)) {
            params.append(self.allocator, try self.parseType()) catch oom();
            if (!self.match(.comma)) break;
        }

        try self.expect(.right_paren, .expect_paren_after_fn_params);

        const return_type = if (self.match(.arrow_small))
            try self.parseType()
        else if (self.match(.identifier))
            return self.errAtCurrent(.expect_arrow_before_fn_type)
        else
            null;

        span.end = self.token_idx - 1;

        ty.* = .{ .function = .{
            .params = params.toOwnedSlice(self.allocator) catch oom(),
            .return_type = return_type,
            .span = span,
        } };
    }
    // Optional
    else if (self.match(.question_mark)) {
        ty.* = .{ .optional = .{
            .token = self.token_idx - 1,
            .child = try self.parseType(),
        } };
    }
    // Pointer
    else if (self.match(.star)) {
        ty.* = .{ .pointer = .{
            .token = self.token_idx - 1,
            .child = try self.parseType(),
            .is_const = false,
        } };
    }
    // Parametric type
    else if (self.match(.dollar)) {
        ty.* = .{
            .parametric = try self.parseType(),
        };
    }
    // Const pointer
    else if (self.match(.ampersand)) {
        ty.* = .{ .pointer = .{
            .token = self.token_idx - 1,
            .child = try self.parseType(),
            .is_const = true,
        } };
    }
    // Unknown
    else {
        return self.errAtCurrent(.expectName("type"));
    }

    return ty;
}

fn parseErrorType(self: *Self, ty: *Ast.Type) Error!*Ast.Type {
    var errs: ArrayList(TokenIndex) = .empty;

    try self.expect(.identifier, .err_type_not_ident);
    errs.append(self.allocator, self.token_idx - 1) catch oom();

    while (self.match(.pipe)) {
        try self.expect(.identifier, .err_type_not_ident);
        errs.append(self.allocator, self.token_idx - 1) catch oom();
    }

    const err_union = self.allocator.create(Ast.Type) catch oom();
    err_union.* = .{ .error_union = .{
        .ok = ty,
        .errs = errs.toOwnedSlice(self.allocator) catch oom(),
    } };

    return err_union;
}

fn use(self: *Self) Error!Node {
    var names: ArrayList(usize) = .empty;

    if (self.match(.dot)) {
        names.append(self.allocator, self.token_idx - 1) catch oom();
    }

    if (!self.check(.identifier) and !self.check(.hat)) {
        return self.errAtCurrent(.invalid_module_path);
    }

    while ((self.match(.identifier) or self.match(.hat)) and
        !self.check(.eof))
    {
        names.append(self.allocator, self.token_idx - 1) catch oom();
        if (self.match(.dot)) continue;
        break;
    }

    const items = if (self.match(.left_brace)) b: {
        var items: ArrayList(Ast.Use.ItemAndAlias) = .empty;

        while (self.match(.identifier)) {
            items.append(
                self.allocator,
                .{ .item = self.token_idx - 1, .alias = try self.getAlias(.as) },
            ) catch oom();

            if (self.match(.comma)) continue;
            // In case of trailing comma
            if (self.check(.identifier)) break;
        }
        try self.expect(.right_brace, .missing_brace_items_import);

        break :b items.toOwnedSlice(self.allocator) catch oom();
    } else null;

    const alias = try self.getAlias(.as);

    if (alias != null and items != null) {
        return self.errAtPrev(.import_alias_with_items);
    }

    return .{ .use = .{
        .names = names.toOwnedSlice(self.allocator) catch oom(),
        .items = items,
        .alias = alias,
    } };
}

fn getAlias(self: *Self, token: Token.Tag) Error!?TokenIndex {
    if (self.match(token)) {
        try self.expect(.identifier, .non_ident_alias);
        return self.token_idx - 1;
    }

    return null;
}

fn statement(self: *Self) Error!Node {
    return if (self.match(.@"continue"))
        self.continueStmt()
    else if (self.match(.@"defer"))
        self.deferStmt()
    else
        self.deferableStmt();
}

fn deferableStmt(self: *Self) Error!Node {
    self.ctx.label = self.openningLabel();

    return if (self.match(.@"for"))
        self.forLoop()
    else if (self.match(.@"while"))
        self.whileStmt()
    else if (self.match(.underscore))
        self.discard()
    else {
        const assigne = try self.parsePrecedenceExpr(0);

        return if (self.match(.equal))
            self.assignment(assigne)
        else if (self.match(.plus_equal) or
            self.match(.minus_equal) or
            self.match(.star_equal) or
            self.match(.slash_equal) or
            self.match(.modulo_equal) or
            self.match(.ampersand_equal) or
            self.match(.pipe_equal) or
            self.match(.hat_equal) or
            self.match(.less_less_equal) or
            self.match(.greater_greater_equal))
            self.compoundAssignment(assigne)
        else
            .{ .expr = assigne };
    };
}

fn assignment(self: *Self, assigne: *Expr) Error!Node {
    return .{ .assignment = .{
        .assigne = assigne,
        .value = try self.parsePrecedenceExpr(0),
    } };
}

fn compoundAssignment(self: *Self, assigne: *Expr) Error!Node {
    const op = self.prev(.tag);
    const value = try self.parsePrecedenceExpr(0);
    const binop = self.allocator.create(Expr) catch oom();

    binop.* = .{ .binop = .{
        .lhs = assigne,
        .op = switch (op) {
            .plus_equal => .plus,
            .minus_equal => .minus,
            .modulo_equal => .modulo,
            .star_equal => .star,
            .slash_equal => .slash,
            .ampersand_equal => .ampersand,
            .pipe_equal => .pipe,
            .hat_equal => .hat,
            .greater_greater_equal => .greater_greater,
            .less_less_equal => .less_less,
            else => unreachable,
        },
        .rhs = value,
    } };

    return .{ .assignment = .{ .assigne = assigne, .value = binop } };
}

fn continueStmt(self: *Self) Error!Node {
    return .{ .@"continue" = .{
        .tk = self.token_idx - 1,
        .label = try self.closingLabel(),
    } };
}

fn deferStmt(self: *Self) Error!Node {
    const heap_node = self.allocator.create(Node) catch oom();
    heap_node.* = try self.deferableStmt();

    return .{ .@"defer" = heap_node };
}

fn discard(self: *Self) Error!Node {
    try self.expect(.equal, .invalid_discard);

    return .{
        .discard = try self.parsePrecedenceExpr(0),
    };
}

fn forLoop(self: *Self) Error!Node {
    const for_tk = self.token_idx - 1;
    const label = self.ctx.setAndGetPrevious(.label, null);

    const binding_kind: Ast.For.BindingKind = if (self.match(.star))
        .ptr
    else if (self.match(.ampersand))
        .ptr_const
    else
        .normal;

    try self.expect(.identifier, .expect_identifier_for_binding);
    const binding_token = self.token_idx - 1;
    var index_token: ?TokenIndex = null;

    if (self.match(.comma)) {
        try self.expect(.identifier, .expect_identifier_for_binding);
        index_token = self.token_idx - 1;
    }

    try self.expect(.in, .expect_in);
    const save_cond = self.ctx.setAndGetPrevious(.in_cond, true);
    const expr = try self.parsePrecedenceExpr(0);
    self.ctx.in_cond = save_cond;

    try self.expect(.left_brace, .expectBraceBefore("for"));
    const body = try self.blockExpr(label);

    return .{ .for_loop = .{
        .for_tk = for_tk,
        .binding = binding_token,
        .binding_kind = binding_kind,
        .index_binding = index_token,
        .expr = expr,
        .body = body.block,
    } };
}

fn whileStmt(self: *Self) Error!Node {
    const label = self.ctx.setAndGetPrevious(.label, null);
    const cond = cond: {
        const save_in_cond = self.ctx.setAndGetPrevious(.in_cond, true);
        defer {
            self.ctx.in_cond = save_in_cond;
        }
        break :cond try self.pattern();
    };

    const body = if (self.match(.left_brace))
        try self.blockExpr(label)
    else
        return self.errAtCurrent(.expectBraceAfter("while's condition", .openning));

    return .{ .@"while" = .{
        .pattern = cond,
        .body = body.block,
    } };
}

fn pattern(self: *Self) Error!Ast.Pattern {
    // Any structural pattern like:
    //  if [x, y] := value {}
    //  if Point{x, ..} := value {}
    //  if nonNull := nullableValue {}
    if (self.check(.identifier)) {
        if (self.checkRelative(.colon, 1) and self.checkRelative(.equal, 2)) {
            self.token_idx += 3;
            return self.nullablePattern(self.token_idx - 3);
        }
    }

    // Basic pattern meaning just an expression and maybe an alias
    const expr = try self.parsePrecedenceExpr(0);
    const alias = try self.getAlias(.at);
    return .{ .value = .{ .expr = expr, .alias = alias } };
}

fn nullablePattern(self: *Self, binding: TokenIndex) Error!Ast.Pattern {
    return .{
        .nullable = .{
            .binding = binding,
            .expr = try self.parsePrecedenceExpr(0),
        },
    };
}

const Assoc = enum { left, none };
const Rule = struct { prec: i8, assoc: Assoc = .left };

const dot_dot_prec = 50;
const rules = std.enums.directEnumArrayDefault(Token.Tag, Rule, .{ .prec = -1 }, 0, .{
    .question_mark = .{ .prec = 10 },

    .bang_bang = .{ .prec = 15, .assoc = .none },
    .question_mark_question_mark = .{ .prec = 15, .assoc = .none },

    .@"and" = .{ .prec = 20 },
    .@"or" = .{ .prec = 20 },

    .in = .{ .prec = 25 },

    .equal_equal = .{ .prec = 30 },
    .bang_equal = .{ .prec = 30 },

    .pipe = .{ .prec = 35 },
    .hat = .{ .prec = 35 },
    .ampersand = .{ .prec = 35 },

    .greater = .{ .prec = 40, .assoc = .none },
    .greater_equal = .{ .prec = 40, .assoc = .none },
    .less = .{ .prec = 40, .assoc = .none },
    .less_equal = .{ .prec = 40, .assoc = .none },

    .dot_dot = .{ .prec = dot_dot_prec },
    .less_less = .{ .prec = 50 },
    .greater_greater = .{ .prec = 50 },

    .minus = .{ .prec = 60 },
    .plus = .{ .prec = 60 },

    .modulo = .{ .prec = 70 },
    .slash = .{ .prec = 70 },
    .star = .{ .prec = 70 },
});

fn parsePrecedenceExpr(self: *Self, prec_min: i8) Error!*Expr {
    if (self.ctx.label == null) {
        self.ctx.label = self.openningLabel();
    }

    self.advance();
    var banned_prec: i8 = -1;

    // for '..end' and '..'
    var left = if (self.prev(.tag) == .dot_dot) b: {
        banned_prec = dot_dot_prec;
        break :b try self.endRange(null);
    } else try self.parseExpr();

    while (true) {
        // We check the current before consuming it
        const next_rule = rules[@as(usize, @backingInt(self.token_tags[self.token_idx]))];

        if (next_rule.prec < prec_min) break;

        if (next_rule.prec == banned_prec) {
            return self.errAtCurrent(.cant_chain_op);
        }

        self.advance();
        const op = self.prev(.tag);

        const expr = switch (op) {
            // TODO: handle question mark on next line
            .question_mark => try self.ternary(left),
            .dot_dot => try self.endRange(left),
            else => b: {
                const expr = self.allocator.create(Expr) catch oom();
                expr.* = .{ .binop = .{
                    .lhs = left,
                    .rhs = try self.parsePrecedenceExpr(next_rule.prec + 1),
                    .op = op,
                } };

                break :b expr;
            },
        };

        left = expr;

        if (next_rule.assoc == .none) banned_prec = next_rule.prec;
    }

    return left;
}

/// Parses expressions (prefix + sufix)
fn parseExpr(self: *Self) Error!*Expr {
    const expr = try switch (self.prev(.tag)) {
        .@"break" => self.breakExpr(),
        .dot => self.implicitSelector(),
        .fail => self.fail(),
        .false => self.literal(.bool),
        .float => self.literal(.float),
        .@"if" => self.ifExpr(),
        .identifier => self.literal(.identifier),
        .int => self.literal(.int),
        .left_brace => (try self.block()).@"0",
        .left_bracket => self.array(),
        .left_paren => self.leftParenExprStart(),
        .match => self.matchExpr(),
        .ampersand, .star, .minus, .not, .tilde => self.unary(),
        .null => self.literal(.null),
        .pipe => self.closure(),
        .@"return" => self.returnExpr(),
        .self => self.literal(.self),
        .string => self.string(),
        .string_start => self.stringInterp(),
        .true => self.literal(.bool),
        else => return self.errAtPrev(.{ .expect_expr = .{ .found = self.toSource(self.token_idx - 1) } }),
    };

    return self.postfix(expr);
}

fn array(self: *Self) Error!*Expr {
    const start = self.token_idx - 1;
    const expr = self.allocator.create(Expr) catch oom();
    var values: ArrayList(*Expr) = .empty;

    self.skipNewLines();
    while (!self.check(.eof) and !self.match(.right_bracket)) {
        const value_token = self.token_idx;
        values.append(self.allocator, try self.parsePrecedenceExpr(0)) catch oom();
        self.skipNewLines();
        if (self.matchAndSkip(.comma)) continue;
        if (self.match(.right_bracket)) break;

        return if (self.check(.eof))
            self.errAt(value_token, .missing_array_close_bracket)
        else
            self.errAtCurrent(.expect_comma_array_values);
    }

    const end = self.token_idx - 1;
    expr.* = .{ .array = .{
        .values = values.toOwnedSlice(self.allocator) catch oom(),
        .span = .{ .start = start, .end = end },
    } };

    return expr;
}

/// Parses either a labelled or not block
fn blockExpr(self: *Self, label: ?TokenIndex) Error!*Expr {
    var body, _ = try self.block();
    body.block.label = label;

    return body;
}

/// Returns the block expression and a flag to indicate if a function or closure was
/// defined in it
fn block(self: *Self) Error!struct { *Expr, bool } {
    const label = self.ctx.setAndGetPrevious(.label, null);
    const openning_brace = self.token_idx - 1;
    const expr = self.allocator.create(Expr) catch oom();
    var exprs: ArrayList(Node) = .empty;
    var has_callable = false;

    self.skipNewLines();

    while (!self.check(.right_brace) and !self.check(.eof)) {
        const node = try self.declaration();

        switch (node) {
            .fn_decl => has_callable = true,
            .var_decl => |v| if (v.value) |val| {
                if (val.* == .closure) has_callable = true;
            }
            // If no value was provided, we expect a new line
            else if (!self.check(.right_brace)) {
                try self.expect(.new_line, .expect_new_line);
            },
            else => {},
        }

        exprs.append(self.allocator, node) catch oom();
        if (self.prev(.tag) != .new_line and !self.check(.new_line) and !self.check(.right_brace)) {
            return self.errAtPrev(.expect_new_line);
        }
        self.skipNewLines();
    }

    try self.expectOrErrAtToken(.right_brace, .unclosed_brace, openning_brace);
    expr.* = .{ .block = .{
        .label = label,
        .nodes = exprs.toOwnedSlice(self.allocator) catch oom(),
        .span = .{ .start = self.token_spans[openning_brace].start, .end = self.prev(.span).start },
    } };

    return .{ expr, has_callable };
}

fn breakExpr(self: *Self) Error!*Expr {
    const kw = self.token_idx - 1;
    const label = try self.closingLabel();
    const expr = self.allocator.create(Expr) catch oom();

    expr.* = .{ .@"break" = .{
        .kw = kw,
        .label = label,
        .expr = if (self.check(.new_line) or self.check(.right_brace) or self.check(.@"else"))
            null
        else
            try self.parsePrecedenceExpr(0),
    } };

    return expr;
}

/// Parses an openning label `label:` if possible and advances if so, otherwise returns `null`
fn openningLabel(self: *Self) ?TokenIndex {
    if (!self.check(.identifier)) return null;
    if (self.token_idx + 2 >= self.token_tags.len) return null;
    if (!self.checkRelative(.colon, 1)) return null;
    if (!isLabelTarget(self.getTag(self.token_idx + 2))) return null;
    self.token_idx += 2;

    return self.token_idx - 2;
}

/// Parses a closing label `:label` if possible and advances if so, otherwise returns `null`
fn closingLabel(self: *Self) Error!?TokenIndex {
    if (self.match(.colon)) {
        if (!self.match(.identifier)) return self.errAtCurrent(.non_ident_label);
        return self.token_idx - 1;
    }

    return null;
}

fn closure(self: *Self) Error!*Expr {
    const opening = self.token_idx - 1;
    const expr = self.allocator.create(Expr) catch oom();
    const args_res = try self.fnParams(true);
    try self.expect(.pipe, .expect_closing_pipe);

    const return_type = try self.fnReturnType();
    self.skipNewLines();
    try self.expect(.left_brace, .expectBraceBefore("function"));

    const body, _ = try self.block();

    expr.* = .{ .closure = .{
        .name = opening,
        .params = args_res.decls,
        .body = body.block,
        .return_type = return_type,
        .has_callable = false,
        .is_closure = true,
        .extern_lib = null,
        .is_parapoly = args_res.is_parapoly,
    } };

    return expr;
}

fn fail(self: *Self) Error!*Expr {
    const kw = self.token_idx - 1;
    const expr = self.allocator.create(Expr) catch oom();
    expr.* = .{ .fail = .{
        .expr = try self.parsePrecedenceExpr(0),
        .kw = kw,
    } };

    return expr;
}

fn ifExpr(self: *Self) Error!*Expr {
    const tk = self.token_idx - 1;
    const label = self.ctx.setAndGetPrevious(.label, null);

    const pat = pat: {
        const save_cond = self.ctx.setAndGetPrevious(.in_cond, true);
        defer self.ctx.in_cond = save_cond;
        break :pat try self.pattern();
    };

    self.skipNewLines();

    // TODO: Warning for unnecessary 'do' if there is a block after
    self.ctx.label = self.openningLabel();
    const then: Node = if (self.match(.left_brace))
        .{ .expr = try self.blockExpr(label) }
    else if (self.matchAndSkip(.do))
        try self.statement()
    else
        return self.errAtPrev(.{ .expect_block_or_do = .{ .what = "if" } });

    self.skipNewLines();

    // If we dosen't match an else, we go back one token to be able
    // to match the rule "after each statement there is a new line"
    // tested in the main caller
    const else_body: ?Node = if (self.matchAndSkip(.@"else"))
        if (self.matchAndSkip(.left_brace))
            .{ .expr = try self.blockExpr(label) }
        else
            try self.statement()
    else blk: {
        self.token_idx -= 1;
        break :blk null;
    };

    const expr = self.allocator.create(Expr) catch oom();
    expr.* = .{ .@"if" = .{
        .pattern = pat,
        .then = then,
        .@"else" = else_body,
        .if_token = tk,
    } };

    return expr;
}

fn implicitSelector(self: *Self) Error!*Expr {
    const expr = self.allocator.create(Expr) catch oom();

    if (self.match(.left_brace)) {
        return self.structLiteral(.{ .dot = self.token_idx - 1 });
    }

    try self.expect(.identifier, .implicit_select_non_ident);
    expr.* = .{ .implicit_selector = self.token_idx - 1 };
    return expr;
}

fn leftParenExprStart(self: *Self) Error!*Expr {
    const start = self.token_idx - 1;
    const opening = self.prev(.span).start;
    self.skipNewLines();

    const save = self.ctx.in_group;
    defer self.ctx.in_group = save;
    self.ctx.in_group = true;

    const expr = self.allocator.create(Expr) catch oom();
    const value = try self.parsePrecedenceExpr(0);

    if (self.match(.right_paren)) {
        expr.* = .{ .grouping = .{
            .expr = value,
            .span = .{
                .start = opening,
                .end = self.current(.span).start,
            },
        } };
    }
    // Tuple
    else if (self.match(.comma)) {
        @panic("Not yet implemented");
    } else return self.errAt(start, .unclosed_paren);

    return expr;
}

fn literal(self: *Self, comptime tag: @typeInfo(Ast.Expr).@"union".tag_type.?) Error!*Expr {
    const expr = self.allocator.create(Expr) catch oom();
    expr.* = @unionInit(Ast.Expr, @tagName(tag), self.token_idx - 1);

    return expr;
}

fn string(self: *Self) Error!*Expr {
    const expr = self.allocator.create(Expr) catch oom();
    expr.* = .{ .string = .{
        .text = try self.resolveStringEscape(self.token_idx - 1, .both),
        .span = self.prev(.span),
    } };

    return expr;
}

fn resolveStringEscape(self: *Self, token: TokenIndex, quotes: enum { start, end, both, none }) Error![]const u8 {
    const text = self.toSource(token);

    const no_quotes = switch (quotes) {
        .start => text[1..text.len],
        .end => text[0 .. text.len - 1],
        .both => text[1 .. text.len - 1],
        .none => text,
    };
    var final: ArrayList(u8) = .empty;
    var i: usize = 0;

    while (i < no_quotes.len) : (i += 1) {
        const c = no_quotes[i];

        if (c == '\\') {
            i += 1;

            // Safe access here because lexer checked if the string and termianted
            switch (no_quotes[i]) {
                'n' => final.append(self.allocator, '\n') catch oom(),
                't' => final.append(self.allocator, '\t') catch oom(),
                '"' => final.append(self.allocator, '"') catch oom(),
                'r' => final.append(self.allocator, '\r') catch oom(),
                '\\' => final.append(self.allocator, '\\') catch oom(),
                '{' => final.append(self.allocator, '{') catch oom(),
                else => return self.errAtPrev(
                    .{ .unknow_char_escape = .{ .found = no_quotes[i .. i + 1] } },
                ),
            }
        } else final.append(self.allocator, c) catch oom();
    }

    return final.toOwnedSlice(self.allocator) catch oom();
}

fn stringInterp(self: *Self) Error!*Expr {
    const start = self.prev(.span).start;
    const expr = self.allocator.create(Expr) catch oom();

    var exprs: ArrayList(*Expr) = .empty;
    var literals: ArrayList([]const u8) = .empty;

    // We expect: (string_part, expr)* string_end
    literals.append(self.allocator, try self.resolveStringEscape(self.token_idx - 1, .start)) catch oom();
    var interp_start = self.token_spans[self.token_idx - 1].end;

    while (!self.check(.eof)) {
        if (self.match(.string_end)) {
            return self.errAtSpan(.{ .start = interp_start, .end = interp_start + 1 }, .empty_string_interp);
        }

        exprs.append(self.allocator, try self.parsePrecedenceExpr(0)) catch oom();

        if (self.match(.string_end)) {
            literals.append(self.allocator, try self.resolveStringEscape(self.token_idx - 1, .end)) catch oom();
            break;
        }

        self.advance();
        literals.append(self.allocator, try self.resolveStringEscape(self.token_idx - 1, .none)) catch oom();
        interp_start = self.token_spans[self.token_idx - 1].end;
    }

    // We should always have [literal, expr, literal, *] even if literals are empty string
    std.debug.assert(literals.items.len == exprs.items.len + 1);

    expr.* = .{ .string_interp = .{
        .exprs = exprs.toOwnedSlice(self.allocator) catch oom(),
        .literals = literals.toOwnedSlice(self.allocator) catch oom(),
        .span = .{ .start = start, .end = start },
    } };

    return expr;
}

fn matchExpr(self: *Self) Error!*Expr {
    const kw = self.token_idx - 1;

    const value = value: {
        const save_cond = self.ctx.setAndGetPrevious(.in_cond, true);
        defer self.ctx.in_cond = save_cond;
        break :value try self.parsePrecedenceExpr(0);
    };
    const alias = try self.getAlias(.at);
    const match_type = self.match(.is);

    self.skipNewLines();
    try self.expectOrErrAtPrev(.left_brace, .expectBraceBefore("match"));
    const opening_brace = self.token_idx - 1;
    self.skipNewLines();

    const body = if (match_type) try self.matchType() else try self.matchValue();

    try self.expectOrErrAtToken(.right_brace, .unclosed_brace, opening_brace);

    const expr = self.allocator.create(Expr) catch oom();
    expr.* = .{ .match = .{
        .kw = kw,
        .expr = value,
        .body = body,
        .alias = alias,
    } };

    return expr;
}

fn matchValue(self: *Self) Error!Ast.Match.Kind {
    const arms, const wildcard = try self.matchArm(Ast.Match.ValueArm, matchValueArm);

    return .{ .value = .{
        .arms = arms,
        .wildcard = wildcard,
    } };
}

fn matchValueArm(self: *Self) Error!Ast.Match.ValueArm {
    const expr = try self.parsePrecedenceExpr(0);
    try self.expect(.arrow_big, .expect_arrow_before_arm_body);

    return .{
        .expr = expr,
        .body = try self.statement(),
    };
}

fn matchWildcard(self: *Self) Error!Ast.Match.Wildcard {
    const token = self.token_idx - 1;
    try self.expect(.arrow_big, .expect_arrow_before_arm_body);

    return .{
        .token = token,
        .body = try self.statement(),
    };
}

fn matchArm(self: *Self, Arm: type, parseArmFn: *const fn (*Self) Error!Arm) Error!struct { []Arm, ?Ast.Match.Wildcard } {
    var arms: ArrayList(Arm) = .empty;
    var wildcard: ?Ast.Match.Wildcard = null;

    while (!self.check(.eof) and !self.check(.right_brace)) {
        arm: {
            if (self.match(.@"else")) {
                if (wildcard != null) {
                    return self.errAtCurrent(.match_duplicate_wildcard);
                }

                wildcard = try self.matchWildcard();
                break :arm;
            } else if (wildcard != null) {
                return self.errAtCurrent(.match_wildcard_not_last);
            }

            arms.append(self.allocator, try parseArmFn(self)) catch oom();
        }

        try self.expect(.new_line, .expect_new_line_pm_arm);
        self.skipNewLines();
    }

    return .{ arms.toOwnedSlice(self.allocator) catch oom(), wildcard };
}

fn matchType(self: *Self) Error!Ast.Match.Kind {
    const arms, const wildcard = try self.matchArm(Ast.Match.TypeArm, matchTypeArm);
    return .{ .type = .{ .arms = arms, .wildcard = wildcard } };
}

fn matchTypeArm(self: *Self) Error!Ast.Match.TypeArm {
    const ty = try self.parseType();

    const body: Ast.Match.TypeArm.BodyKind = if (self.match(.arrow_big))
        .{ .value = try self.statement() }
    else if (self.match(.left_brace))
        try self.matchTypeSubMatch()
    else
        return self.errAtCurrent(.expect_arrow_or_brace_before_arm_body);

    return .{ .type = ty, .body = body };
}

fn matchTypeSubMatch(self: *Self) Error!Ast.Match.TypeArm.BodyKind {
    self.skipNewLines();

    const arms = try self.matchValue();
    try self.expect(.right_brace, .expectBraceAfter("arm's body", .closing));

    return .{ .patmat = arms.value };
}

fn returnExpr(self: *Self) Error!*Expr {
    const kw = self.token_idx - 1;
    const expr = self.allocator.create(Expr) catch oom();
    // The check on 'else' allow syntax like: var a = if true do return else 4
    expr.* = .{ .@"return" = .{
        .expr = if (self.check(.new_line) or self.check(.right_brace) or self.check(.@"else"))
            null
        else
            try self.parsePrecedenceExpr(0),
        .kw = kw,
    } };

    return expr;
}

fn unary(self: *Self) Error!*Expr {
    const expr = self.allocator.create(Expr) catch oom();
    self.advance();

    const op = self.token_idx - 2;
    const rhs = try self.parseExpr();
    expr.* = .{ .unary = .{ .op = op, .expr = rhs } };

    return expr;
}

// Parses postfix expressions: calls, member access
fn postfix(self: *Self, prefixExpr: *Expr) Error!*Expr {
    var expr = prefixExpr;

    while (true) {
        // Field
        if (self.match(.dot)) {
            expr = try self.field(expr);
        }
        // Call
        else if (self.match(.left_paren)) {
            expr = try self.finishCall(expr);
        }
        // Array access
        else if (self.match(.left_bracket)) {
            expr = try self.indexing(expr);
        }
        // Structure literal
        else if (self.check(.left_brace)) {
            if (self.ctx.in_cond and !self.ctx.in_group) {
                return expr;
            }

            self.token_idx += 1;
            expr = try self.structLiteral(.{ .expr = expr });
        }
        // Deref
        else if (self.match(.dot_star)) {
            const deref = self.allocator.create(Expr) catch oom();
            deref.* = .{ .deref = .{ .expr = expr } };
            expr = deref;
        }
        // Trap
        else if (self.match(.trap)) {
            return self.trap(expr);
        } else break;
    }

    return expr;
}

fn endRange(self: *Self, start: ?*Expr) Error!*Expr {
    const token = self.token_idx - 1;

    const end = if (self.startsExpr())
        try self.parsePrecedenceExpr(dot_dot_prec + 1)
    else
        null;

    if (start == null and end == null) {
        return self.errAtPrev(.range_both_null);
    }

    const range = self.allocator.create(Expr) catch oom();
    range.* = .{ .range = .{
        .start = start,
        .end = end,
        .token = token,
    } };

    return range;
}

fn startsExpr(self: *const Self) bool {
    return switch (self.current(.tag)) {
        // `for i in 0.. {`
        .left_brace => !self.ctx.in_cond or self.ctx.in_group,
        .int,
        .float,
        .identifier,
        .self,
        .string,
        .string_part,
        .true,
        .false,
        .null,
        .left_paren,
        .left_bracket,
        .minus,
        .star,
        .ampersand,
        .not,
        .tilde,
        .dot,
        .@"if",
        .match,
        => true,
        else => false,
    };
}

fn field(self: *Self, expr: *Expr) Error!*Expr {
    try self.expect(.identifier, .expect_name_after_dot);

    const field_access = self.allocator.create(Expr) catch oom();
    field_access.* = .{ .field = .{
        .structure = expr,
        .field = self.token_idx - 1,
    } };

    return field_access;
}

// Takes the callee expression as input and output the full function call expression
fn finishCall(self: *Self, expr: *Expr) Error!*Expr {
    const call_expr = self.allocator.create(Expr) catch oom();

    var args: ArrayList(Ast.FnCall.Arg) = .empty;
    args.ensureTotalCapacity(self.allocator, 256) catch oom();
    var named_started = false;

    // All the skip_lines cover the different syntaxes
    while (!self.check(.right_paren)) {
        self.skipNewLines();
        if (self.check(.eof)) return self.errAtPrev(.expect_paren_after_fn_args);

        if (args.items.len == 255) {
            return self.errAtCurrent(.{ .too_many_fn_args = .{ .what = "argument" } });
        }

        const param_name, const param_expr = b: {
            if (self.check(.identifier) and self.token_tags[self.token_idx + 1] == .equal) {
                named_started = true;
                self.token_idx += 2;
                break :b .{ self.token_idx - 2, try self.parsePrecedenceExpr(0) };
            } else {
                if (named_started) return self.errAtCurrent(.positional_after_default_param);
                break :b .{ null, try self.parsePrecedenceExpr(0) };
            }
        };

        args.appendAssumeCapacity(.{ .name = param_name, .value = param_expr });

        self.skipNewLines();
        if (!self.match(.comma)) break;
        self.skipNewLines();
    }

    call_expr.* = .{ .fn_call = .{
        .callee = expr,
        .args = args.toOwnedSlice(self.allocator) catch oom(),
    } };

    try self.expect(.right_paren, .expect_paren_after_fn_args);

    return call_expr;
}

fn indexing(self: *Self, expr: *Expr) Error!*Expr {
    const indexing_expr = self.allocator.create(Expr) catch oom();
    const index = try self.parsePrecedenceExpr(0);
    try self.expect(.right_bracket, .missing_array_access_close_bracket);

    indexing_expr.* = .{ .indexing = .{
        .expr = expr,
        .index = index,
        .end = self.token_idx - 1,
    } };

    return indexing_expr;
}

fn structLiteral(self: *Self, expr: Ast.StructLiteral.Kind) Error!*Expr {
    self.skipNewLines();
    const struct_lit = self.allocator.create(Expr) catch oom();
    var fields_values: ArrayList(Ast.FieldAndValue) = .empty;

    check: {
        switch (expr) {
            .expr => |e| {
                if (e.* == .identifier) break :check;
                if (e.* == .field) break :check;

                return self.errAtPrev(.invalid_struct_literal);
            },
            else => {},
        }
    }

    // All the skip_lines cover the different syntaxes
    while (!self.check(.eof) and !self.check(.right_brace)) {
        if (!self.match(.identifier)) {
            return self.errAtCurrent(.struct_lit_non_ident_field);
        }
        const ident = self.token_idx - 1;
        self.skipNewLines();

        if (!self.check(.equal) and !self.check(.comma) and !self.check(.right_brace)) {
            return self.errAt(ident, .expect_equal_struct_lit);
        }

        // Either: { x: 3 }  or { x }
        fields_values.append(self.allocator, .{
            .name = self.token_idx - 1,
            .value = if (self.match(.equal)) try self.parsePrecedenceExpr(0) else null,
        }) catch oom();

        self.skipNewLines();
        if (!self.match(.comma)) break;
        self.skipNewLines();
    }
    try self.expect(.right_brace, .expectBraceAfter("structure literal values", .closing));

    struct_lit.* = .{ .struct_literal = .{
        .structure = expr,
        .fields = fields_values.toOwnedSlice(self.allocator) catch oom(),
    } };

    return struct_lit;
}

fn ternary(self: *Self, expr: *Expr) Error!*Expr {
    const then = try self.parsePrecedenceExpr(0);
    try self.expect(.colon, .expect_ternary_colon);
    const @"else" = try self.parsePrecedenceExpr(0);

    const ternary_expr = self.allocator.create(Expr) catch oom();
    ternary_expr.* = .{ .ternary = .{
        .condition = expr,
        .then = then,
        .@"else" = @"else",
    } };

    return ternary_expr;
}

fn trap(self: *Self, expr: *Expr) Error!*Expr {
    const trap_expr = self.allocator.create(Expr) catch oom();

    const rhs: Ast.Trap.Kind = switch (self.current(.tag)) {
        .match => rhs: {
            self.advance();
            break :rhs .{ .match = try self.matchExpr() };
        },
        .identifier, .underscore => rhs: {
            self.advance();
            const token = if (self.match(.underscore)) null else self.token_idx - 1;
            const label = self.openningLabel();
            try self.expect(.left_brace, .trap_no_block_after_binding);

            break :rhs .{ .binding = .{
                .token = token,
                .body = try self.blockExpr(label),
            } };
        },
        else => {
            return self.errAtCurrent(.trap_no_ident_or_match);
        },
    };

    trap_expr.* = .{ .trap = .{
        .lhs = expr,
        .rhs = rhs,
    } };

    return trap_expr;
}
