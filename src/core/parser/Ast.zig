const std = @import("std");
const AutoArrayHashMapUnmanaged = std.AutoArrayHashMapUnmanaged;

const Span = @import("../parser/Lexer.zig").Span;
const Token = @import("../parser/Lexer.zig").Token;
const InternerIndex = @import("misc").Interner.Index;

source: [:0]const u8,
token_tags: []const Token.Tag,
token_spans: []const Span,
nodes: []Node,

pub const TokenIndex = usize;

pub const Node = union(enum) {
    assignment: Assignment,
    @"continue": Continue,
    @"defer": *Node,
    discard: *Expr,
    enum_decl: EnumDecl,
    extern_block: ExternBlock,
    fn_decl: FnDecl,
    for_loop: For,
    multi_var_decl: MultiVarDecl,
    struct_decl: StructDecl,
    trait_decl: TraitDecl,
    union_decl: UnionDecl,
    use: Use,
    var_decl: VarDecl,
    @"while": While,
    expr: *Expr,
};

pub const Assignment = struct {
    assigne: *Expr,
    value: *Expr,
};

pub const Continue = struct {
    tk: TokenIndex,
    label: ?TokenIndex,
};

pub const EnumDecl = struct {
    tk: TokenIndex,
    name: ?TokenIndex,
    tags: []const Tag,
    functions: []FnDecl,
    traits: []TraitDecl,
    is_extern: bool,

    pub const Tag = struct {
        name: TokenIndex,
        value: ?*Expr,
    };
};

pub const ExternBlock = struct {
    name: TokenIndex,
    decls: []Node,
};

pub const FnDecl = struct {
    name: TokenIndex,
    params: []VarDecl,
    body: ?Block,
    return_type: ?*Type,
    has_callable: bool,
    is_closure: bool,
    extern_lib: ?TokenIndex,
    is_parapoly: bool,

    /// Meta data gathered by the Ast walker
    meta: Meta = .empty,

    pub const Meta = struct {
        captures: Captures = .empty,
        is_closure: bool,

        pub const empty: Meta = .{ .captures = .empty, .is_closure = false };
        pub const Captures = AutoArrayHashMapUnmanaged(InternerIndex, Capture);
        pub const Capture = struct { index: usize, is_local: bool };
    };
};

pub const For = struct {
    for_tk: TokenIndex,
    index_binding: ?TokenIndex,
    binding: TokenIndex,
    binding_kind: BindingKind,
    expr: *Expr,
    body: Block,

    pub const BindingKind = enum { normal, ptr, ptr_const };
};

pub const MultiVarDecl = struct {
    decls: []VarDecl,
};

pub const Type = union(enum) {
    array: struct {
        openning: TokenIndex,
        child: *Type,
        kind: ArrayKind,
    },
    function: Fn,
    fields: []TokenIndex,
    error_union: struct { ok: *Type, errs: []const TokenIndex },
    optional: struct { token: TokenIndex, child: *Type },
    pointer: struct {
        token: TokenIndex,
        child: *Type,
        is_const: bool,
    },
    scalar: TokenIndex,
    @"union": []const *Type,
    self: TokenIndex,
    parametric: *Type,

    pub const ArrayKind = enum { array, c_array, slice, const_slice };
    pub const Fn = struct {
        params: []*Type,
        return_type: ?*Type,
        span: Span,
    };
};

pub const StructDecl = struct {
    name: TokenIndex,
    fields: []VarDecl,
    functions: []FnDecl,
    traits: []TraitDecl,
    is_extern: bool,
};

pub const TraitDecl = struct {
    name: TokenIndex,
    functions: []FnDecl,
};

pub const UnionDecl = struct {
    tk: TokenIndex,
    name: ?TokenIndex,
    tags: []const Tag,
    is_err: bool,
    functions: []FnDecl,
    traits: []TraitDecl,

    pub const Tag = struct {
        name: TokenIndex,
        payload: ?*Type,
    };
};

pub const Use = struct {
    names: []const TokenIndex,
    items: ?[]const ItemAndAlias,
    alias: ?TokenIndex,

    pub const ItemAndAlias = struct {
        item: TokenIndex,
        alias: ?TokenIndex,
    };
};

pub const VarDecl = struct {
    name: TokenIndex,
    typ: ?*Type,
    value: ?*Expr,
    is_const: bool,

    meta: Meta = .{},

    pub const Meta = struct {
        captured: bool = false,
    };
};

pub const While = struct {
    pattern: Pattern,
    body: Block,
};

pub const Expr = union(enum) {
    array: Array,
    block: Block,
    binop: Binop,
    bool: Bool,
    @"break": Break,
    closure: FnDecl,
    deref: Deref,
    fail: Fail,
    field: Field,
    float: Float,
    fn_call: FnCall,
    grouping: Grouping,
    identifier: Identifier,
    @"if": If,
    implicit_selector: TokenIndex,
    indexing: Indexing,
    int: Int,
    null: Null,
    match: Match,
    pattern: Pattern,
    range: Range,
    @"return": Return,
    self: Self,
    string: String,
    string_interp: StringInterp,
    struct_literal: StructLiteral,
    ternary: Ternary,
    trap: Trap,
    unary: Unary,
};

pub const Array = struct {
    values: []*Expr,
    span: Span,
};

pub const Block = struct {
    label: ?TokenIndex,
    nodes: []Node,
    span: Span,
};

pub const Binop = struct {
    lhs: *Expr,
    rhs: *Expr,
    op: Token.Tag,
};

pub const Break = struct {
    kw: TokenIndex,
    label: ?TokenIndex,
    expr: ?*Expr,
};

pub const Deref = struct {
    expr: *Expr,
};

pub const Fail = struct {
    expr: *Expr,
    kw: TokenIndex,
};

pub const Field = struct {
    structure: *Expr,
    field: TokenIndex,
};

pub const FnCall = struct {
    callee: *Expr,
    args: []const Arg,

    pub const Arg = struct {
        name: ?TokenIndex,
        value: *Expr,
    };
};

pub const Grouping = struct {
    expr: *Expr,
    span: Span,
};

pub const If = struct {
    pattern: Pattern,
    then: Node,
    @"else": ?Node,
    if_token: TokenIndex,
};

pub const Indexing = struct {
    expr: *Expr,
    index: *Expr,
    end: TokenIndex,
};

pub const Bool = TokenIndex;
pub const Float = TokenIndex;
pub const Identifier = TokenIndex;
pub const Int = TokenIndex;
pub const Null = TokenIndex;
pub const Self = TokenIndex;
pub const String = struct {
    text: []const u8,
    span: Span,
};
pub const StringInterp = struct {
    exprs: []*Expr,
    literals: []const []const u8,
    span: Span,
};

pub const Return = struct {
    expr: ?*Expr,
    kw: TokenIndex,
};

pub const StructLiteral = struct {
    structure: Kind,
    fields: []FieldAndValue,

    pub const Kind = union(enum) {
        dot: TokenIndex,
        expr: *Expr,
    };
};

pub const FieldAndValue = struct {
    name: TokenIndex,
    value: ?*Expr,
};

pub const Match = struct {
    kw: TokenIndex,
    expr: *Expr,
    body: Kind,
    alias: ?TokenIndex,

    pub const Kind = union(enum) {
        value: ValueMatch,
        type: TypeMatch,
    };

    pub const ValueMatch = struct {
        arms: []ValueArm,
        wildcard: ?Wildcard,
    };

    pub const ValueArm = struct {
        expr: *Expr,
        body: Node,
    };

    pub const TypeMatch = struct {
        arms: []TypeArm,
        wildcard: ?Wildcard,
    };

    pub const TypeArm = struct {
        type: *Type,
        body: BodyKind,

        pub const BodyKind = union(enum) {
            value: Node,
            patmat: ValueMatch,
        };
    };

    pub const Wildcard = struct {
        token: TokenIndex,
        body: Node,
    };
};

pub const Pattern = union(enum) {
    value: Value,
    nullable: Nullable,

    pub const Value = struct {
        expr: *Expr,
        alias: ?TokenIndex,
    };

    pub const Nullable = struct {
        binding: TokenIndex,
        expr: *Expr,
    };
};

pub const Range = struct {
    start: ?*Expr,
    end: ?*Expr,
    token: TokenIndex,
};

pub const Ternary = struct {
    condition: *Expr,
    then: *Expr,
    @"else": *Expr,
};

pub const Trap = struct {
    lhs: *Expr,
    rhs: Kind,

    pub const Kind = union(enum) {
        match: *Expr,
        binding: Binding,
    };

    pub const Binding = struct {
        token: ?TokenIndex,
        body: *Expr,
    };
};

pub const Unary = struct {
    op: TokenIndex,
    expr: *Expr,
};

/// Can be used with any `*Node`, `*Expr` or a `token index`
pub fn toSource(self: *const @This(), node: anytype) []const u8 {
    const span = switch (@TypeOf(node)) {
        usize => self.token_spans[node],
        Span => node,
        StructLiteral.Kind => switch (node) {
            .dot => |tk| self.token_spans[tk],
            .expr => |e| self.getSpan(e),
        },
        else => self.getSpan(node),
    };

    return self.source[span.start..span.end];
}

/// Should be either a token index or a Node
pub fn getSpan(self: *const @This(), anynode: anytype) Span {
    const NodeType, const node = switch (@typeInfo(@TypeOf(anynode))) {
        .pointer => |ptr| .{ ptr.child, anynode.* },
        else => .{ @TypeOf(anynode), anynode },
    };

    return switch (NodeType) {
        usize => self.token_spans[anynode],
        Node => switch (node) {
            inline else => |*n| self.getSpan(n.*),
        },
        Assignment => .{
            .start = self.getSpan(node.assigne.*).start,
            .end = self.getSpan(node.value.*).end,
        },
        Continue => .{
            .start = self.getSpan(node.tk).start,
            .end = self.getSpan(node.label orelse node.tk).end,
        },
        EnumDecl => if (node.name) |name|
            self.token_spans[name]
        else
            self.token_spans[node.tk],
        EnumDecl.Tag => self.getSpan(node.name),
        ExternBlock => self.token_spans[node.name],
        For => .{
            .start = self.token_spans[node.for_tk].start,
            .end = self.getSpan(node.body).end,
        },
        FnDecl, StructDecl, TraitDecl, VarDecl => self.token_spans[node.name],
        MultiVarDecl => .{
            .start = self.getSpan(node.decls[0]).start,
            .end = self.getSpan(node.decls[node.decls.len - 1]).end,
        },
        Type => switch (node) {
            .array => |t| .{
                .start = self.token_spans[t.openning].start,
                .end = self.getSpan(t.child).end,
            },
            .error_union => |t| .{
                .start = self.getSpan(t.ok).start,
                .end = self.token_spans[t.errs[t.errs.len - 1]].end,
            },
            .fields => |t| .{
                .start = self.token_spans[t[0]].start,
                .end = self.token_spans[t[t.len - 1]].end,
            },
            .function => |t| t.span,
            .optional => |t| .{
                .start = t.token,
                .end = self.getSpan(t.child).end,
            },
            .parametric => |t| {
                var span = self.getSpan(t);
                span.start -= 1;
                return span;
            },
            .pointer => |t| .{
                .start = t.token,
                .end = self.getSpan(t.child).end,
            },
            .scalar, .self => |t| self.token_spans[t],
            .@"union" => |u| .{
                .start = self.getSpan(u[0]).start,
                .end = self.getSpan(u[u.len - 1]).end,
            },
        },
        UnionDecl => if (node.name) |name|
            self.token_spans[name]
        else
            self.token_spans[node.tk],
        Use => .{
            .start = self.token_spans[node.names[0]].start,
            .end = self.token_spans[node.names[node.names.len - 1]].end,
        },
        While => self.getSpan(node.pattern),
        Expr => switch (node) {
            inline else => |*e| self.getSpan(e.*),
        },
        Array => .{
            .start = self.token_spans[node.span.start].start,
            .end = self.token_spans[node.span.end].end,
        },
        Block => node.span,
        Binop => .{
            .start = self.getSpan(node.lhs.*).start,
            .end = self.getSpan(node.rhs.*).end,
        },
        Break => if (node.expr) |e| .{
            .start = self.token_spans[node.kw].start,
            .end = self.getSpan(e).end,
        } else self.token_spans[node.kw],
        Deref => self.getSpan(node.expr),
        Fail => .{
            .start = self.token_spans[node.kw].start,
            .end = self.getSpan(node.expr).end,
        },
        Field => .{
            .start = self.getSpan(node.structure.*).start,
            .end = self.token_spans[node.field].end,
        },
        FnCall => self.getSpan(node.callee),
        Grouping => node.span,
        If => self.getSpan(node.if_token),
        Indexing => .{
            .start = self.getSpan(node.expr).start,
            .end = self.token_spans[node.end].end,
        },
        Match => .{
            .start = self.token_spans[node.kw].start,
            .end = self.getSpan(node.expr).end,
        },
        Match.ValueArm => self.getSpan(node.expr),
        Match.TypeArm => self.getSpan(node.type),
        Match.Wildcard => .{
            .start = self.getSpan(node.token).start,
            .end = self.getSpan(node.body).end,
        },
        Pattern => switch (node) {
            .value => |e| if (e.alias) |alias|
                .{
                    .start = self.getSpan(e.expr).start,
                    .end = self.token_spans[alias].end,
                }
            else
                self.getSpan(e.expr),
            .nullable => |e| .{
                .start = self.token_spans[e.binding].start,
                .end = self.getSpan(e.expr).end,
            },
        },
        Range => if (node.start) |start| {
            if (node.end) |end| {
                return .{
                    .start = self.getSpan(start).start,
                    .end = self.getSpan(end).end,
                };
            }
            return .{
                .start = self.getSpan(start).start,
                .end = self.token_spans[node.token].end,
            };
        } else {
            return .{
                .start = self.token_spans[node.token].start,
                .end = self.getSpan(node.end.?).end,
            };
        },
        Return => self.token_spans[node.kw],
        String, StringInterp => node.span,
        StructLiteral => self.getSpan(node.structure),
        StructLiteral.Kind => switch (node) {
            .dot => |d| self.token_spans[d],
            .expr => |e| self.getSpan(e),
        },
        Ternary => .{
            .start = self.getSpan(node.condition).start,
            .end = self.getSpan(node.@"else").end,
        },
        Trap => .{
            .start = self.getSpan(node.lhs).start,
            .end = switch (node.rhs) {
                .match => |m| self.getSpan(m).end,
                .binding => |b| self.getSpan(b.body).end,
            },
        },
        Unary => .{
            .start = self.token_spans[node.op].start,
            .end = self.getSpan(node.expr).end,
        },
        else => @compileError(
            "Trying to get span on a non Node object and not usize: " ++ @typeName(NodeType),
        ),
    };
}
