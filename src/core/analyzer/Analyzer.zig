const std = @import("std");
const builtin = @import("builtin");
const Allocator = std.mem.Allocator;
const ArrayList = std.ArrayList;
const MultiArrayList = std.MultiArrayList;
const AutoArrayHashMapUnmanaged = std.AutoArrayHashMapUnmanaged;
const AutoHashMapUnmanaged = std.AutoHashMapUnmanaged;
const FieldEnum = std.meta.FieldEnum;

const AnalyzerMsg = @import("analyzer_msg.zig").AnalyzerMsg;
const Ast = @import("../parser/Ast.zig");
const Node = Ast.Node;
const Expr = Ast.Expr;
const Importer = @import("Importer.zig");
const IrBuilder = @import("IrBuilder.zig");
const LexScope = @import("LexicalScope.zig");
const ParapolySym = LexScope.ParapolySym;
const ir = @import("ir.zig");
const InstrIndex = ir.Index;
const Instr = ir.Instruction;
const Span = @import("../parser/Lexer.zig").Span;
const TokenTag = @import("../parser/Lexer.zig").Token.Tag;
const ConstIdx = @import("ConstantInterner.zig").ConstIdx;
const Constant = @import("ConstantInterner.zig").Constant;
const Pipeline = @import("../pipeline/pipeline.zig");
const State = @import("../pipeline/State.zig");
const ModIndex = @import("../pipeline/ModuleManager.zig").Index;
const ffi = @import("ffi");
const NativeLib = @import("NativeLib.zig");

const type_mod = @import("types.zig");
const Type = type_mod.Type;
const TypeInterner = type_mod.TypeInterner;
const TypeIds = type_mod.TypeIds;

const Matcher = @import("Matcher.zig");
const matchers = @import("matchers.zig");

const misc = @import("misc");
const Interner = misc.Interner;
const InternerIdx = Interner.Index;
const GenReport = misc.reporter.GenReport;
const Sb = misc.StringBuilder;
const Set = misc.AutoSet;
const oom = misc.oom;

pub const Context = struct {
    decl_type: ?*const Type,
    fn_type: ?*const Type,
    self_type: ?*const Type,
    in_assign: bool,
    in_call: bool,
    in_for: bool,
    in_trap: bool,
    in_trait: bool,
    /// To know if we're in an equality, used for implicit selector on unions
    in_eq: bool,
    in_indexing: bool,

    pub const empty: Context = .{
        .decl_type = null,
        .fn_type = null,
        .self_type = null,
        .in_assign = false,
        .in_call = false,
        .in_for = false,
        .in_trap = false,
        .in_trait = false,
        .in_eq = false,
        .in_indexing = false,
    };

    pub fn setAndGetPrevious(self: *Context, comptime f: FieldEnum(Context), value: @FieldType(Context, @tagName(f))) @TypeOf(value) {
        const prev = @field(self, @tagName(f));
        @field(self, @tagName(f)) = value;

        return prev;
    }

    pub fn reset(self: *Context) void {
        self.* = .empty;
    }
};

const Self = @This();
pub const Error = error{ Err, NotSymbol };
const StmtResult = Error!InstrIndex;

const TypeInfos = struct {
    heap: bool = false,
    is_sym: bool = false,
    comp_time: bool = false,
    /// External module index where the symbol comes from
    ext_mod: ?ModIndex = null,
    parapoly: ?*ParapolySym = null,
};
pub const InstrInfos = struct {
    type: *const Type,
    ti: TypeInfos = .{},
    cf: ControlFlow = .none,
    instr: InstrIndex,

    pub const ControlFlow = enum {
        @"break",
        @"return",
        none,

        pub fn exitScope(self: ControlFlow) bool {
            return self != .none;
        }
    };
};

const Result = Error!InstrInfos;
pub const AnalyzerReport = GenReport(AnalyzerMsg);

io: std.Io,
alloc: Allocator,
state: *State,
interner: *Interner,
containers: Sb,
scope: *LexScope,

errs: ArrayList(AnalyzerReport),
warns: ArrayList(AnalyzerReport),
ast: *const Ast,
ti: *TypeInterner,
irb: IrBuilder,
main: ?usize,

mod_name: InternerIdx,
mod_index: ModIndex,
cached_names: struct {
    empty: usize,
    main: usize,
    std: usize,
    self: usize,
    Self: usize,
    init: usize,
    IsEnum: usize,
    minus: usize,
    plus: usize,
    star: usize,
    slash: usize,
    minus_unary: usize,
},

pub fn init(io: std.Io, alloc: Allocator, state: *State) Self {
    return .{
        .io = io,
        .alloc = alloc,
        .state = state,
        .interner = &state.interner,
        .containers = .empty,
        .scope = &state.lex_scope,
        .ti = &state.type_interner,
        .ast = undefined,
        .errs = .empty,
        .warns = .empty,
        .irb = .init(alloc),
        .main = null,

        .mod_name = undefined,
        .mod_index = undefined,
        // TODO: do this with reflection
        .cached_names = .{
            .empty = state.interner.intern(""),
            .main = state.interner.intern("main"),
            .std = state.interner.intern("std"),
            .self = state.interner.intern("self"),
            .Self = state.interner.intern("Self"),
            .init = state.interner.intern("init"),
            .IsEnum = state.interner.intern("IsEnum"),
            .minus = state.interner.intern("-"),
            .plus = state.interner.intern("+"),
            .star = state.interner.intern("*"),
            .slash = state.interner.intern("/"),
            .minus_unary = state.interner.intern("-."),
        },
    };
}

pub fn err(self: *Self, kind: AnalyzerMsg, span: Span) Error {
    self.errs.append(self.alloc, AnalyzerReport.err(kind, span.start, span.end)) catch oom();
    return error.Err;
}

pub fn warn(self: *Self, kind: AnalyzerMsg, span: Span) void {
    self.warns.append(self.alloc, AnalyzerReport.warn(kind, span.start, span.end)) catch oom();
}

pub fn analyze(self: *Self, ast: *const Ast, mod_name: []const u8, mod_index: ModIndex, expect_main: bool) void {
    self.ast = ast;
    var ctx: Context = .empty;

    self.mod_index = mod_index;
    self.mod_name = self.interner.intern(mod_name);
    self.containers.append(self.alloc, mod_name);

    for (ast.nodes) |*node| {
        // If we don't expect a main, we're either embedded or in REPL, we can execute
        // any code at global scope
        const res = self.analyzeNode(node, if (expect_main) .none else .maybe, &ctx) catch continue;
        self.irb.addRootInstr(res.instr);
    }

    if (expect_main and self.main == null) {
        self.err(.no_main, .{ .start = 0, .end = 0 }) catch {};
    }
}

pub fn analyzeNode(self: *Self, node: *const Node, expect: ExprResKind, ctx: *Context) Result {
    const instr = switch (node.*) {
        .assignment => |*n| try self.assignment(n, ctx),
        .@"continue" => |n| try self.continueStmt(n, ctx),
        .@"defer" => |n| try self.deferStmt(n, ctx),
        .discard => |n| try self.discard(n, ctx),
        .enum_decl => |*n| try self.enumDecl(n, ctx),
        .extern_block => |n| try self.externBlock(n, ctx),
        .fn_decl => |*n| (try self.fnDeclaration(n, ctx)).instr,
        .for_loop => |*n| try self.forLoop(n, ctx),
        .multi_var_decl => |*n| try self.multiVarDecl(n, ctx),
        .struct_decl => |*n| try self.structDecl(n, ctx),
        .trait_decl => |*n| try self.traitDecl(n, ctx),
        .union_decl => |*n| try self.unionDecl(n, ctx),
        .use => |*n| try self.use(n),
        .var_decl => |*n| try self.varDecl(n, ctx),
        .@"while" => |*n| try self.whileStmt(n, ctx),
        .expr => |n| return try self.analyzeExpr(n, expect, ctx),
    };

    return .{ .type = self.ti.getCached(.void), .instr = instr };
}

fn assignment(self: *Self, node: *const Ast.Assignment, ctx: *Context) StmtResult {
    const span = self.ast.getSpan(node.assigne);

    switch (node.assigne.*) {
        .deref, .identifier, .indexing, .field => {},
        else => return self.err(.invalid_assign_target, span),
    }

    const assigne = assigne: {
        ctx.in_assign = true;
        defer ctx.in_assign = false;

        break :assigne try self.analyzeExpr(node.assigne, .value, ctx);
    };

    // In case we resolved to a method (passes 'field' test) or a variable holding a function
    if (assigne.ti.is_sym) {
        return self.err(.invalid_assign_target, span);
    }

    const prev_decl = ctx.setAndGetPrevious(.decl_type, assigne.type);
    defer ctx.decl_type = prev_decl;

    var value_res = try self.analyzeExpr(node.value, .value, ctx);
    _ = try self.performTypeCoercion(assigne.type, &value_res, false, self.ast.getSpan(node.value));

    return self.irb.addInstr(
        .{ .assignment = .{ .assigne = assigne.instr, .value = value_res.instr } },
        span.start,
    );
}

fn continueStmt(self: *Self, node: Ast.Continue, ctx: *const Context) StmtResult {
    const span = self.ast.getSpan(node);
    const scope_res = try self.getScope(node.label, .@"continue", span);
    const scope = self.scope.getScopeFromIndex(scope_res.index);

    // If we are in a `for` loop, we don't discard the added iterator
    return self.irb.addInstr(
        .{ .@"continue" = .{
            .depth = scope_res.depth,
            .pop_count = self.scope.stackSizeFrom(scope) - @intFromBool(ctx.in_for),
        } },
        span.start,
    );
}

fn getScope(self: *Self, label: ?usize, action: LexScope.ScopeAction, span: Span) Error!LexScope.ScopeRes {
    const scope_res = self.scope.getScope(self.internLabel(label), action) catch |e| {
        return switch (e) {
            error.CantContinue => self.err(
                .{ .cant_continue_scope = .{ .name = self.ast.toSource(label.?) } },
                self.ast.getSpan(label.?),
            ),
            error.NoContinueScope => self.err(.no_continuable_scope, span),
            error.NoBreackableScope => self.err(.no_breakable_scope, span),
            error.UnknownLabel => self.err(
                .{ .undeclared_block_label = .{ .name = self.ast.toSource(label.?) } },
                self.ast.getSpan(label.?),
            ),
        };
    };

    return scope_res;
}

fn deferStmt(self: *Self, node: *Node, ctx: *Context) StmtResult {
    const res = try self.analyzeNode(node, .none, ctx);
    var instr = res.instr;

    if (!res.type.is(.void)) {
        instr = self.irb.wrapInstr(.pop, instr);
    }

    self.scope.addDeferedInstr(self.alloc, instr);
    return self.irb.addInstr(.noop, self.ast.getSpan(node).start);
}

fn discard(self: *Self, expr: *const Expr, ctx: *Context) StmtResult {
    const res = try self.analyzeExpr(expr, .value, ctx);
    return self.irb.wrapInstr(.discard, res.instr);
}

/// Analyzes function declarations in a container (enum or structure)
fn containerFnDecls(
    self: *Self,
    decls: []const Ast.FnDecl,
    funcs: *type_mod.MapNameSym,
    ctx: *Context,
) Error![]const InstrIndex {
    funcs.ensureTotalCapacity(self.alloc, @intCast(decls.len)) catch oom();

    var func_instrs: ArrayList(InstrIndex) = .empty;
    func_instrs.ensureTotalCapacity(self.alloc, decls.len) catch oom();

    for (decls) |*f| {
        const fn_res = self.fnDeclaration(f, ctx) catch continue;
        func_instrs.appendAssumeCapacity(fn_res.instr);
        funcs.putAssumeCapacity(fn_res.sym.name, fn_res.sym);
    }

    return func_instrs.toOwnedSlice(self.alloc) catch oom();
}

/// Analyzes trait implementations in a container (enum, structure, ..)
fn containerTraitImpls(
    self: *Self,
    container: *const Type,
    decls: []const Ast.TraitDecl,
    traits: *type_mod.TraitMap,
    ctx: *Context,
) Error![]const Instr.Trait {
    traits.ensureTotalCapacity(self.alloc, @intCast(decls.len)) catch oom();
    var trait_res = ArrayList(Instr.Trait).initCapacity(self.alloc, decls.len) catch oom();

    for (decls) |*t| {
        const trait_name_str = self.ast.toSource(t.name);
        const trait_span = self.ast.getSpan(t.name);
        const trait_name = self.interner.intern(trait_name_str);

        const sym = self.scope.getSymbol(trait_name) orelse return self.err(
            .{ .undeclared_trait = .{ .name = trait_name_str } },
            trait_span,
        );

        const trait_def = sym.type.as(.trait) orelse return self.err(
            .{ .not_a_trait = .{ .name = trait_name_str } },
            trait_span,
        );

        const trait_gop = traits.getOrPutAssumeCapacity(trait_name);
        if (trait_gop.found_existing) return self.err(
            .{ .already_impl_trait = .{ .ty = self.typeName(container), .trait = trait_name_str } },
            trait_span,
        );

        var trait_impl = trait_gop.value_ptr;
        trait_impl.* = .{ .vtable_index = self.scope.newVTable(), .trait = sym.type, .funcs = .empty };
        trait_impl.funcs.ensureTotalCapacity(self.alloc, @intCast(trait_def.functions.count())) catch oom();

        var proto = trait_def.proto(self.alloc);
        var func_instrs = ArrayList(Instr.Trait.TraitFn).initCapacity(self.alloc, trait_def.functions.count()) catch oom();

        for (t.functions) |*f| {
            const fn_name_str = self.ast.toSource(f.name);
            const fn_name = self.interner.intern(fn_name_str);

            if (!proto.contains(fn_name)) return self.err(
                .{ .missing_fn_in_trait = .{ .func = fn_name_str, .trait = trait_name_str } },
                self.ast.getSpan(f.name),
            );
            const gop = proto.getOrPutAssumeCapacity(fn_name);

            var fn_res = try self.fnDeclaration(f, ctx);
            // Unreachable because found in proto
            const fn_decl = trait_def.functions.get(fn_name) orelse unreachable;

            fn_res.sym.type = self.checkFunctionEq(fn_decl.ty, fn_res.sym.type, true) catch return self.err(
                .{ .type_mismatch = .{ .expect = self.typeName(fn_decl.ty), .found = self.typeName(fn_res.sym.type) } },
                self.ast.getSpan(f.name),
            );

            func_instrs.appendAssumeCapacity(.{
                .index = gop.index,
                .func = .{ .instr = fn_res.instr },
            });
            trait_impl.funcs.putAssumeCapacity(fn_name, fn_res.sym);
            gop.value_ptr.done = true;
        }

        var it = proto.iterator();
        while (it.next()) |entry| {
            if (entry.value_ptr.done) continue;
            const fn_index = proto.getIndex(entry.key_ptr.*).?;

            if (entry.value_ptr.func.ast) |ast| {
                const fn_res = try self.fnDeclaration(ast, ctx);
                func_instrs.appendAssumeCapacity(.{
                    .index = fn_index,
                    .func = .{ .instr = fn_res.instr },
                });
                trait_impl.funcs.putAssumeCapacity(entry.key_ptr.*, fn_res.sym);
            } else return self.err(
                .{ .missing_fn_impl_in_trait = .{
                    .func = self.interner.getKey(entry.key_ptr.*).?,
                    .trait = trait_name_str,
                } },
                trait_span,
            );
        }

        trait_res.appendAssumeCapacity(.{
            .name = trait_name,
            .vtable_index = trait_impl.vtable_index,
            .funcs = func_instrs.toOwnedSlice(self.alloc) catch oom(),
        });
    }

    return trait_res.toOwnedSlice(self.alloc) catch oom();
}

fn forLoop(self: *Self, node: *const Ast.For, ctx: *Context) StmtResult {
    const span = self.ast.getSpan(node.expr);
    const binding = self.internToken(node.binding);
    const index_interned = if (node.index_binding) |index|
        self.internToken(index)
    else
        null;

    var res = try self.analyzeExpr(node.expr, .value, ctx);

    // Placeholder variable that holds the iterator
    _ = try self.forwardDeclareVariable(self.interner.intern("@iter"), undefined, undefined);

    // Cases:
    //  1 - for v in arr {}: iterate over array copy
    //  2 - for *v in arr {}: iterate over array by pointer
    //  3 - for v in arr[0..] {}: iterate over array by copy
    //  4 - for *v in arr[0..] {}: iterate over slice by pointer
    //  5 - for v in *arr[0..] {}: iterate over slice by copy
    //  6 - for *v in *arr[0..] {}: iterate over slice by pointer
    var kind: Instr.For.Kind, var elem_type = switch (res.type.*) {
        .array => |t| b: {
            // Cases 3 & 4
            switch (self.irb.data(res.instr)) {
                .indexing => |i| {
                    if (i.index_kind == .range) {
                        res.instr = self.irb.addInstr(.{ .pointer = res.instr }, span.start);
                    }
                },
                else => {},
            }
            break :b .{ .array, t.child };
        },
        .slice => |t| .{ .array, t.child },
        .range => .{ .range, self.ti.getCached(.int) },
        .str => .{ .str, res.type },
        else => |*t| return self.err(.{ .iter_non_iterable = .{ .found = self.typeName(t) } }, span),
    };

    if (node.binding_kind != .normal) {
        kind = .array_ptr;
        elem_type = self.ti.intern(.{ .pointer = .{
            .child = elem_type,
            .is_const = node.binding_kind == .ptr_const,
        } });
    }

    if (index_interned) |interned| {
        try self.forwardDeclareVariable(interned, self.ti.getCached(.int), self.ast.getSpan(node.index_binding.?));
    }
    try self.forwardDeclareVariable(binding, elem_type, self.ast.getSpan(node.binding));

    const prev_in_for = ctx.setAndGetPrevious(.in_for, true);
    defer ctx.in_for = prev_in_for;
    const body_res = try self.block(&node.body, 1, .{ .loopable = true }, ctx);

    return self.irb.addInstr(
        .{ .for_loop = .{
            .expr = res.instr,
            .body = body_res.instr,
            .kind = kind,
            .use_index = node.index_binding != null,
        } },
        self.ast.getSpan(node).start,
    );
}

fn enumDecl(self: *Self, node: *const Ast.EnumDecl, ctx: *Context) StmtResult {
    const span = self.ast.getSpan(node);

    var buf: [1024]u8 = undefined;
    const container_name = self.interner.internKeepRef(self.alloc, self.containers.render(&buf, .{ .sep = "." }));

    // TODO: anonymus enum
    const name_tk = node.name orelse @panic("anonymus enums aren't supported yet");
    const name = self.internToken(name_tk);

    const interned = self.ti.newEnum(.{ .name = name, .container = container_name });
    const sym_index = try self.declareSymbol(name, interned, false, span);

    ctx.self_type = interned;
    defer ctx.self_type = null;

    try self.openContainer(name_tk);
    defer self.closeContainer();

    const ty = &interned.@"enum";
    const tags_res = try self.enumTags(node.tags, ty, ctx);
    const funcs = try self.containerFnDecls(node.functions, &ty.functions, ctx);
    const traits = try self.containerTraitImpls(interned, node.traits, &ty.traits, ctx);

    return self.irb.addInstr(
        .{ .enum_decl = .{
            .name = name,
            .tags = tags_res.names,
            .discriminants = tags_res.discriminants,
            .sym_index = sym_index,
            .type_id = self.ti.typeId(interned),
            .functions = funcs,
            .traits = traits,
        } },
        span.start,
    );
}

const TagsRes = struct {
    names: []const []const u8,
    discriminants: []const i64,
};
fn enumTags(self: *Self, tags: []const Ast.EnumDecl.Tag, ty: *Type.Enum, ctx: *Context) Error!TagsRes {
    ty.tags.ensureTotalCapacity(self.alloc, @intCast(tags.len)) catch oom();
    var names = ArrayList([]const u8).initCapacity(self.alloc, @intCast(tags.len)) catch oom();
    var discriminants: Set(i64) = .empty;
    var prev_discriminant: i64 = 0;

    for (tags, 0..) |tag, i| {
        const tag_name = self.ast.toSource(tag.name);
        const tag_res = try self.enumDescriminant(tag, ctx);

        {
            const cur_discriminant = disc: {
                if (tag_res) |res| {
                    break :disc res.value;
                } else {
                    break :disc if (i == 0) 0 else prev_discriminant + 1;
                }
            };

            const gop = discriminants.getOrPut(self.alloc, cur_discriminant) catch oom();
            if (gop.found_existing) return self.err(
                .{ .enum_discr_duplicate = .{ .value = cur_discriminant } },
                self.ast.getSpan(tag),
            );
            gop.key_ptr.* = cur_discriminant;

            prev_discriminant = cur_discriminant;
        }

        const gop = ty.tags.getOrPut(self.alloc, self.interner.intern(tag_name)) catch oom();

        if (gop.found_existing) {
            return self.err(
                .{ .duplicate_tag = .{ .kind = "enum", .name = tag_name } },
                self.ast.getSpan(tag.name),
            );
        }
        gop.value_ptr.* = if (tag_res) |res| res.instr else null;
        names.appendAssumeCapacity(self.alloc.dupe(u8, self.ast.toSource(tag.name)) catch oom());
    }

    return .{
        .names = names.toOwnedSlice(self.alloc) catch oom(),
        .discriminants = discriminants.toOwned(),
    };
}

const Discriminant = struct {
    instr: InstrIndex,
    value: i64,
};
fn enumDescriminant(self: *Self, tag: Ast.EnumDecl.Tag, ctx: *Context) Error!?Discriminant {
    const tag_value = tag.value orelse return null;
    const span = self.ast.getSpan(tag);

    const res = try self.analyzeExpr(tag_value, .value, ctx);

    if (!res.ti.comp_time) return self.err(.enum_discr_not_comptime, span);
    if (!res.type.is(.int)) return self.err(
        .{ .enum_discr_not_int = .{ .found = self.typeName(res.type) } },
        span,
    );

    // Safe because as it's comptime, it's a constant
    const const_index = self.irb.getInstr(res.instr).constant.index;

    return .{
        .instr = res.instr,
        .value = self.state.const_interner.get(const_index).int,
    };
}

fn externBlock(self: *Self, node: Ast.ExternBlock, ctx: *Context) Error!InstrIndex {
    var instrs = ArrayList(InstrIndex).initCapacity(self.alloc, node.decls.len) catch oom();

    for (node.decls) |*decl| {
        switch (decl.*) {
            .fn_decl => |*f| {
                f.extern_lib = node.name;
            },
            else => {},
        }

        const res = try self.analyzeNode(decl, .none, ctx);
        instrs.appendAssumeCapacity(res.instr);
    }

    return self.irb.addInstr(
        .{ .multiple_decls = instrs.toOwnedSlice(self.alloc) catch oom() },
        self.ast.getSpan(node.name).start,
    );
}

const FnDeclRes = struct {
    instr: usize,
    sym: LexScope.Symbol,
};
fn fnDeclaration(self: *Self, node: *const Ast.FnDecl, ctx: *Context) Error!FnDeclRes {
    const name_text = name: {
        // Operator overloading for unary '-'
        if (self.ast.token_tags[node.name] == .minus)
            break :name if (node.params.len == 1)
                "-."
            else
                "-"
        else
            break :name self.ast.toSource(node.name);
    };
    const name = self.interner.intern(name_text);
    const is_extern = node.extern_lib != null;

    var buf: [1024]u8 = undefined;
    const container_name = self.interner.internKeepRef(self.alloc, self.containers.render(&buf, .{ .sep = "." }));
    const interned = self.ti.newFunction(
        .{ .name = name, .container = container_name },
        if (is_extern) .ffi else .normal,
    );

    if (node.is_parapoly) {
        return try self.endRayParapolyFnDecl(node, name, interned, ctx);
    }

    // Forward declaration in outer scope for recursion
    const sym_index = try self.declareSymbol(name, interned, is_extern, self.ast.getSpan(node.name));
    self.scope.open(self.alloc, null, .{ .barrier = true });

    self.containers.append(self.alloc, name_text);
    defer _ = self.containers.pop();

    if (node.extern_lib) |lib| {
        return try self.endCFnDecl(node, name, lib, interned, sym_index, ctx);
    } else {
        return try self.endRayFnDecl(node, name, interned, sym_index, ctx);
    }
}

fn endRayFnDecl(
    self: *Self,
    node: *const Ast.FnDecl,
    name: InternerIdx,
    ty: *Type,
    sym_index: usize,
    ctx: *Context,
) Error!FnDeclRes {
    const span = self.ast.getSpan(node);
    var body: ArrayList(InstrIndex) = .empty;

    const captures, const params = info: {
        errdefer _ = self.scope.close();

        const captures = try self.loadFunctionCaptures(&node.meta.captures);
        const params = try self.fnParams(node.params, ctx);

        const fn_type = &ty.function;
        fn_type.params = params.decls;
        fn_type.return_type = try self.checkAndGetType(node.return_type, null, ctx);
        if (params.is_method) {
            fn_type.kind = .method;
        }

        const prev_fn_type = ctx.setAndGetPrevious(.fn_type, ty);
        defer ctx.fn_type = prev_fn_type;
        try self.fnBody(node.body, fn_type, &body, span, ctx);

        break :info .{ captures, params };
    };

    // If it's a closure, it lives on the stack at runtime
    if (captures.len > 0) {
        _ = try self.declareVariable(name, ty, .{}, span);
    }

    if (name == self.cached_names.main and self.scope.isGlobal()) {
        self.main = sym_index;
    } else if (self.isOpOverloadFn(name)) {
        try self.validateOverloadedOperatorFn(ty, name, span);
    }

    return .{
        .instr = self.irb.addInstr(
            .{ .fn_decl = .{
                .sym_index = sym_index,
                .type_id = self.ti.typeId(ty),
                .name = name,
                .body = body.toOwnedSlice(self.alloc) catch oom(),
                .defaults = params.defaults,
                .captures = captures,
            } },
            span.start,
        ),
        .sym = self.scope.getSymbol(name).?,
    };
}

fn endRayParapolyFnDecl(
    self: *Self,
    node: *const Ast.FnDecl,
    name: InternerIdx,
    ty: *Type,
    ctx: *Context,
) Error!FnDeclRes {
    if (node.return_type) |ret| {
        if (ret.* == .parametric) {
            @panic("Can't have a parametric type as return type");
        }
    }

    // TODO: return parametric types to check return type
    const params = try self.fnParams(node.params, ctx);

    const fn_type = &ty.function;
    fn_type.params = params.decls;
    fn_type.return_type = try self.checkAndGetType(node.return_type, &params.parametrics, ctx);
    if (params.is_method) {
        fn_type.kind = .method;
    }

    // TODO: possible without body?
    self.scope.declareParapolySymbol(
        self.alloc,
        node.body.?,
        node.name,
        name,
        ty,
        self.mod_index,
        params.defaults,
    );

    // We don't emit instruction, just register the symbol and then we'll
    // emit on each call to a specialized form
    return .{
        .instr = self.irb.addInstr(.noop, 0),
        .sym = .{
            .name = name,
            .type = ty,
            .index = 0,
            .module = .toIndex(0),
        },
    };
}

fn isOpOverloadFn(self: *const Self, name: InternerIdx) bool {
    return name == self.cached_names.minus or
        name == self.cached_names.minus_unary or
        name == self.cached_names.plus or
        name == self.cached_names.star or
        name == self.cached_names.slash;
}

fn validateOverloadedOperatorFn(self: *Self, ty: *const Type, name: InternerIdx, span: Span) Error!void {
    const fn_type = &ty.function;

    const expect: usize = if (name == self.cached_names.minus_unary) 1 else 2;
    if (fn_type.params.count() != expect) return self.err(
        .{ .op_overload_arg_count = .{ .expect = expect, .found = fn_type.params.count() } },
        span,
    );
    if (fn_type.return_type.is(.void)) return self.err(
        .op_overload_void_return,
        span,
    );
}

fn endCFnDecl(
    self: *Self,
    node: *const Ast.FnDecl,
    name: InternerIdx,
    lib_name: usize,
    ty: *Type,
    sym_index: usize,
    ctx: *Context,
) Error!FnDeclRes {
    const span = self.ast.getSpan(node.name);
    const name_text = self.ast.toSource(node.name);
    const lib_name_text_quotes = self.ast.toSource(lib_name);
    const lib_name_text = lib_name_text_quotes[1 .. lib_name_text_quotes.len - 1];

    defer _ = self.scope.close();
    const params = try self.fnParams(node.params, ctx);

    const return_ty = try self.checkAndGetType(node.return_type, null, ctx);
    const fn_type = &ty.function;
    fn_type.params = params.decls;
    fn_type.return_type = return_ty;

    var lib = lib: {
        const gop = self.state.dynlibs.getOrPut(self.alloc, self.interner.intern(lib_name_text)) catch oom();
        if (gop.found_existing) {
            break :lib gop.value_ptr.*;
        }

        const lib = NativeLib.open(
            self.alloc,
            self.state.path_builder.renderAlloc(self.alloc, .{ .sep = std.Io.Dir.path.sep_str }),
            lib_name_text,
        ) catch |e| switch (e) {
            error.UnsupportedOS => return self.err(
                .{ .dynlib_unsupported_os = .{ .name = @tagName(builtin.os.tag) } },
                self.ast.getSpan(lib_name),
            ),
            error.LoadFailed => return self.err(
                .{ .dynlib_missing_lib = .{ .name = lib_name_text } },
                self.ast.getSpan(lib_name),
            ),
        };

        gop.value_ptr.* = lib;
        break :lib lib;
    };

    const name_sentinel = self.alloc.dupeSentinel(u8, name_text, 0) catch oom();
    defer self.alloc.free(name_sentinel);
    const func = lib.lookup(ffi.Fn, name_sentinel) orelse return self.err(
        .{ .extern_fn_not_in_lib = .{ .name = name_text } },
        span,
    );

    const struct_symbol: ?Instr.LoadSymbol = if (return_ty.is(.structure)) b: {
        const sym = self.scope.getSymbolFromType(return_ty).?;
        break :b .{ .symbol = @intCast(sym.index), .module = sym.module, .lang = .c };
    } else null;

    return .{
        .instr = self.irb.addInstr(
            .{ .cfn_decl = .{
                .func = func,
                .sym_index = sym_index,
                .type_id = self.ti.typeId(ty),
                .name = name,
                .param_types = self.paramTypesToFfi(&params),
                .return_type = self.rayTypeToFfi(return_ty),
                .return_struct = struct_symbol,
            } },
            span.start,
        ),
        .sym = self.scope.getSymbol(name).?,
    };
}

fn paramTypesToFfi(self: *Self, params: *const Params) []const ffi.Type {
    var ffi_types = ArrayList(ffi.Type).initCapacity(self.alloc, params.decls.count()) catch oom();

    for (params.decls.values()) |param| {
        ffi_types.appendAssumeCapacity(self.rayTypeToFfi(param.type));
    }

    return ffi_types.toOwnedSlice(self.alloc) catch oom();
}

// TODO: error
fn rayTypeToFfi(self: *const Self, ty: *const Type) ffi.Type {
    return switch (ty.*) {
        .void => .void,
        .bool => .bool,
        .u8 => .u8,
        .uint => .uint,
        .int => .int,
        .float => .f32,
        .@"enum" => .enum_tag,
        .pointer => .pointer,
        .rawptr => .pointer,
        .str => .string,
        .c_array => |t| b: {
            const heap_type = self.alloc.create(ffi.Type) catch oom();
            heap_type.* = self.rayTypeToFfi(t.child);
            break :b .{ .array = heap_type };
        },
        .structure => |*s| {
            var fields = ArrayList(ffi.Type).initCapacity(self.alloc, s.fields.count()) catch oom();
            for (s.fields.values()) |f| {
                fields.appendAssumeCapacity(self.rayTypeToFfi(f.type));
            }

            return .{ .structure = fields.toOwnedSlice(self.alloc) catch oom() };
        },
        else => @panic("type not yet implemented"),
    };
}

fn loadFunctionCaptures(self: *Self, captures_meta: *const Ast.FnDecl.Meta.Captures) Error![]const Instr.FnDecl.Capture {
    var captures: ArrayList(Instr.FnDecl.Capture) = .empty;
    captures.ensureTotalCapacity(self.alloc, captures_meta.count()) catch oom();

    var it = captures_meta.iterator();
    while (it.next()) |capt| {
        const name = capt.key_ptr.*;
        const capt_infos = capt.value_ptr.*;
        const variable, _ = self.scope.getVariable(name) orelse unreachable;
        _ = try self.declareVariable(name, variable.type, .{ .captured = true, .constant = false }, .zero);
        captures.appendAssumeCapacity(.{ .index = capt_infos.index, .local = capt_infos.is_local });
    }

    return captures.toOwnedSlice(self.alloc) catch oom();
}

const Params = struct {
    decls: Type.Function.ParamsMap,
    defaults: []const InstrIndex,
    is_method: bool,
    parametrics: Parametrics,

    const Parametrics = AutoHashMapUnmanaged(InternerIdx, *const Type);
};

fn fnParams(self: *Self, params: []Ast.VarDecl, ctx: *Context) Error!Params {
    var decls: Type.Function.ParamsMap = .empty;
    decls.ensureTotalCapacity(self.alloc, params.len) catch oom();

    var is_method = false;
    var defaults: ArrayList(InstrIndex) = .empty;
    var parametrics: Params.Parametrics = .empty;

    for (params, 0..) |p, i| {
        const span = self.ast.getSpan(p.name);
        const param_name = self.internToken(p.name);

        // Self parameter
        if (i == 0 and param_name == self.cached_names.self) {
            try self.selfParam(p, &decls, span, ctx);
            is_method = true;
            continue;
        }

        var const_index: ?ConstIdx = null;
        var param_res = try self.checkAndGetTypeInfo(p.typ, &parametrics, ctx);

        if (p.typ) |ty| if (ty.* == .parametric) {
            const gop = parametrics.getOrPut(self.alloc, param_res.type.parametric) catch oom();
            if (gop.found_existing) {
                // TODO: Error
                @panic("already declared parametric type");
            }
            gop.value_ptr.* = param_res.type;
        };

        if (p.value) |val| {
            if (ctx.in_trait) {
                return self.err(.trait_default_value, span);
            }
            if (param_res.type.is(.parametric)) {
                // TODO: Error
                @panic("Can't have default value with parametric types");
            }

            const value_res, const constant = try self.defaultValue(param_res.type, val, .parameter, ctx);

            const_index = constant;
            param_res.type = value_res.type;
            defaults.append(self.alloc, value_res.instr) catch oom();
        }

        if (param_res.type.is(.void)) {
            return self.err(.void_param, span);
        }

        _ = try self.declareParam(
            param_name,
            param_res.type,
            .{ .captured = p.meta.captured, .sym_ext_mod = param_res.mod },
            span,
        );
        decls.putAssumeCapacity(param_name, .{
            .type = param_res.type,
            .default = const_index,
            .captured = p.meta.captured,
        });
    }

    return .{
        .decls = decls,
        .defaults = defaults.toOwnedSlice(self.alloc) catch oom(),
        .is_method = is_method,
        .parametrics = parametrics,
    };
}

fn selfParam(
    self: *Self,
    param: Ast.VarDecl,
    decls: *Type.Function.ParamsMap,
    span: Span,
    ctx: *Context,
) Error!void {
    var self_type = ctx.self_type orelse return self.err(.self_outside_decl, span);

    switch (param.typ.?.*) {
        .pointer => |p| {
            self_type = self.ti.intern(.{ .pointer = .{
                .child = self_type,
                .is_const = p.is_const,
            } });
        },
        else => {},
    }
    _ = try self.declareVariable(
        self.cached_names.self,
        self_type,
        .{ .captured = param.meta.captured },
        .zero,
    );
    decls.putAssumeCapacity(self.cached_names.self, .{
        .type = self_type,
        .default = null,
        .captured = false,
    });
}

/// Analyses function's body. New scope should be openned by caller and will be closed by this
/// function if no error was encountered. If so, it's to the caller to close the scope
fn fnBody(
    self: *Self,
    fn_body: ?Ast.Block,
    fn_type: *const Type.Function,
    body_instrs: *ArrayList(InstrIndex),
    name_span: Span,
    ctx: *Context,
) Error!void {
    const body = fn_body orelse {
        _ = self.scope.close();
        return;
    };

    const nodes = body.nodes;
    const body_res = self.fnBodyNodes(body, body_instrs, ctx);

    // If you had an error, we don't report check this
    if (!body_res.had_err and !body_res.returns and !fn_type.return_type.is(.void)) {
        const span = if (nodes.len == 0) name_span else self.ast.getSpan(nodes[nodes.len - 1]);
        return self.err(.{ .fn_expect_value = .{ .expect = self.typeName(fn_type.return_type) } }, span);
    }

    const popped_scope = self.scope.close();
    self.addDeferredInstr(body_instrs, popped_scope.deferred);

    // If the function didn't return with an explicit instruction, we add one
    if (!body_res.returns) {
        body_instrs.append(
            self.alloc,
            self.irb.addInstr(.{ .@"return" = .{ .value = null } }, 0),
        ) catch oom();
    }
}

const FnBodyNodesRes = struct {
    had_err: bool,
    returns: bool,
};
fn fnBodyNodes(self: *Self, body: Ast.Block, body_instrs: *ArrayList(InstrIndex), ctx: *Context) FnBodyNodesRes {
    const nodes = body.nodes;

    const err_count = self.errs.items.len;
    var final_type: *const Type = self.ti.getCached(.void);
    var returns = false;
    const len = nodes.len;

    body_instrs.ensureTotalCapacity(self.alloc, nodes.len) catch oom();

    for (nodes, 0..) |*n, i| {
        const last = i == len - 1;

        // We try to analyze the whole body
        const res = self.analyzeNode(n, .maybe, ctx) catch continue;

        // Type checking is done in return expression analyzis
        final_type = res.type;
        returns = res.cf == .@"return";

        // If last expression produced a value and that it wasn't the last one we pop it
        if (!res.type.is(.void) and !returns) {
            body_instrs.appendAssumeCapacity(self.irb.wrapPreviousInstr(.pop));
        } else {
            body_instrs.appendAssumeCapacity(res.instr);
        }

        if (returns and !last) {
            self.warn(.dead_code, self.ast.getSpan(n));
            break;
        }
    }

    return .{
        .had_err = self.errs.items.len != err_count,
        .returns = returns,
    };
}

/// Kind has to be either `param` or `field`
fn defaultValue(self: *Self, decl_type: *const Type, val: *const Expr, kind: anytype, ctx: *Context) Error!struct { InstrInfos, ConstIdx } {
    const prev_decl = ctx.setAndGetPrevious(.decl_type, decl_type);
    defer ctx.decl_type = prev_decl;

    var value_res = try self.analyzeExpr(val, .value, ctx);
    value_res.type = try self.performTypeCoercion(decl_type, &value_res, false, self.ast.getSpan(val));

    if (!value_res.ti.comp_time) {
        return self.err(.{ .non_comptime_default = .new(kind) }, self.ast.getSpan(val));
    }

    // TODO: see if this is safe enough with comp_time check above
    return .{ value_res, self.irb.getInstr(value_res.instr).constant.index };
}

fn expectAssignableValue(self: *Self, expr: *const Ast.Expr, ctx: *Context) Result {
    const span = self.ast.getSpan(expr);

    const value_res: ?InstrInfos = switch (expr.*) {
        .identifier => |e| b: {
            const value = self.resolveIdentifier(e, true, ctx) catch break :b null;
            if (value.kind == .symbol and value.type.* != .function) break :b null;
            break :b .{
                .type = value.type,
                .ti = .{ .heap = value.type.isHeap(), .ext_mod = value.module },
                .instr = value.instr,
            };
        },
        .field => |*e| b: {
            const field_res = try self.field(e, ctx);
            if (field_res.ti.is_sym and field_res.type.* != .function) break :b null;
            break :b field_res;
        },
        else => try self.analyzeExpr(expr, .value, ctx),
    };

    return value_res orelse self.err(.assign_type, span);
}

fn varDecl(self: *Self, node: *const Ast.VarDecl, ctx: *Context) StmtResult {
    const span = self.ast.getSpan(node.name);
    const name = self.internToken(node.name);
    var checked_type = try self.checkAndGetType(node.typ, null, ctx);

    ctx.decl_type = if (!checked_type.is(.void)) checked_type else null;
    defer ctx.decl_type = null;

    const value_res = if (node.value) |value| v: {
        var value_res = try self.expectAssignableValue(value, ctx);
        checked_type = try self.performTypeCoercion(checked_type, &value_res, false, self.ast.getSpan(value));

        // For now, we don't accept anything other than scalar constants
        if (!value_res.ti.comp_time) {
            if (self.scope.isGlobal()) {
                return self.err(.non_comptime_in_global, self.ast.getSpan(value));
            }
            if (node.is_const) {
                return self.err(.non_comptime_constant, self.ast.getSpan(value));
            }
        }

        break :v value_res;
    } else null;

    const decl_index = try self.declareVariable(
        name,
        checked_type,
        .{
            .captured = node.meta.captured,
            .initialized = value_res != null,
            .constant = node.is_const,
            .comp_time = if (value_res) |v| v.ti.comp_time else false,
            .sym_ext_mod = if (value_res) |v| v.ti.ext_mod else null,
        },
        span,
    );

    return self.irb.addInstr(
        .{ .var_decl = .{
            .box = node.meta.captured,
            .value = if (value_res) |v| v.instr else null,
            .variable = .{
                .index = decl_index,
                .kind = if (self.scope.isGlobal())
                    .{ .global = .{ .module = self.mod_index } }
                else
                    .{ .local = .{ .duplicate = true } },
            },
        } },
        span.start,
    );
}

fn multiVarDecl(self: *Self, node: *const Ast.MultiVarDecl, ctx: *Context) StmtResult {
    var decls: ArrayList(InstrIndex) = .empty;
    decls.ensureTotalCapacity(self.alloc, node.decls.len) catch oom();

    for (node.decls) |*n| {
        decls.appendAssumeCapacity(try self.varDecl(n, ctx));
    }

    return self.irb.addInstr(
        .{ .multiple_decls = decls.toOwnedSlice(self.alloc) catch oom() },
        self.ast.getSpan(node).start,
    );
}

fn structDecl(self: *Self, node: *const Ast.StructDecl, ctx: *Context) StmtResult {
    const span = self.ast.getSpan(node);
    const name = self.internToken(node.name);

    var buf: [1024]u8 = undefined;
    const container_name = self.interner.internKeepRef(self.alloc, self.containers.render(&buf, .{ .sep = "." }));

    const interned = self.ti.newStruct(
        .{ .name = name, .container = container_name },
        if (node.is_extern) .c else .ray,
    );
    const ty = &interned.structure;

    ctx.self_type = interned;
    defer ctx.self_type = null;

    const sym_index = try self.declareSymbol(name, interned, node.is_extern, span);

    try self.openContainer(node.name);
    defer self.closeContainer();

    const fields_res = try self.structureFields(node.fields, ty, ctx);

    if (node.is_extern) {
        return self.endCStructDecl(node, name, sym_index, interned, ty.fields.values(), fields_res.names);
    }

    const funcs = try self.containerFnDecls(node.functions, &ty.functions, ctx);
    const traits = try self.containerTraitImpls(interned, node.traits, &ty.traits, ctx);

    return self.irb.addInstr(
        .{ .struct_decl = .{
            .name = name,
            .sym_index = sym_index,
            .type_id = self.ti.typeId(interned),
            .fields = fields_res.names,
            .default_fields = fields_res.default_instrs,
            .functions = funcs,
            .traits = traits,
        } },
        span.start,
    );
}

const FieldRes = struct {
    names: []const []const u8,
    default_instrs: []const InstrIndex,
};
fn structureFields(self: *Self, fields: []const Ast.VarDecl, ty: *Type.Structure, ctx: *Context) Error!FieldRes {
    var default_fields: ArrayList(InstrIndex) = .empty;
    var field_names = ArrayList([]const u8).initCapacity(self.alloc, fields.len) catch oom();
    ty.fields.ensureTotalCapacity(self.alloc, fields.len) catch oom();

    for (fields) |*f| {
        const span = self.ast.getSpan(f.name);
        const field_text = self.ast.toSource(f.name);
        const field_name = self.interner.intern(field_text);

        if (ty.fields.get(field_name) != null) return self.err(
            .{ .already_declared_field = .{ .name = field_text } },
            span,
        );

        field_names.appendAssumeCapacity(self.alloc.dupe(u8, field_text) catch oom());
        var struct_field: Type.Structure.Field = .{
            .type = try self.checkAndGetType(f.typ, null, ctx),
            .default = null,
        };

        ctx.decl_type = struct_field.type;

        if (f.value) |value| {
            const value_res, const constant = try self.defaultValue(struct_field.type, value, .field, ctx);
            if (struct_field.type.is(.void)) struct_field.type = value_res.type;

            struct_field.default = constant;
            default_fields.append(self.alloc, value_res.instr) catch oom();
        }

        ty.fields.putAssumeCapacity(field_name, struct_field);
    }

    return .{
        .names = field_names.toOwnedSlice(self.alloc) catch oom(),
        .default_instrs = default_fields.toOwnedSlice(self.alloc) catch oom(),
    };
}

fn endCStructDecl(
    self: *Self,
    node: *const Ast.StructDecl,
    name: InternerIdx,
    sym_index: usize,
    ty: *const Type,
    fields: []const Type.Structure.Field,
    field_names: []const []const u8,
) StmtResult {
    const field_types, const field_structs = self.fieldTypesToFfi(fields);

    return self.irb.addInstr(
        .{ .cstruct_decl = .{
            .name = name,
            .sym_index = sym_index,
            .type_id = self.ti.typeId(ty),
            .field_names = field_names,
            .field_types = field_types,
            .field_structs = field_structs,
        } },
        self.ast.getSpan(node).start,
    );
}

fn fieldTypesToFfi(
    self: *const Self,
    fields: []const Type.Structure.Field,
) struct { []ffi.Type, Instr.CStructDecl.FieldStructs } {
    var ffi_types = ArrayList(ffi.Type).initCapacity(self.alloc, fields.len) catch oom();
    var field_structs: Instr.CStructDecl.FieldStructs = .empty;

    for (fields, 0..) |f, i| {
        ffi_types.appendAssumeCapacity(self.rayTypeToFfi(f.type));

        if (f.type.is(.structure)) {
            const sym = self.scope.getSymbolFromType(f.type).?;
            field_structs.put(
                self.alloc,
                i,
                .{ .symbol = @intCast(sym.index), .module = sym.module },
            ) catch oom();
        }
    }

    return .{ ffi_types.toOwnedSlice(self.alloc) catch oom(), field_structs };
}

fn traitDecl(self: *Self, node: *const Ast.TraitDecl, ctx: *Context) StmtResult {
    const span = self.ast.getSpan(node);
    const name = self.internToken(node.name);

    var buf: [1024]u8 = undefined;
    const container_name = self.interner.internKeepRef(self.alloc, self.containers.render(&buf, .{ .sep = "." }));

    const interned = self.ti.intern(.{ .trait = .{
        .loc = .{ .name = name, .container = container_name },
        .functions = .empty,
    } });
    const ty = &interned.trait;

    ctx.self_type = interned;
    defer ctx.self_type = null;
    ctx.in_trait = true;
    defer ctx.in_trait = false;

    const sym_index = try self.declareSymbol(name, interned, false, span);

    try self.openContainer(node.name);
    defer self.closeContainer();

    ty.functions.ensureUnusedCapacity(self.alloc, @intCast(node.functions.len)) catch oom();

    var func_instrs: ArrayList(InstrIndex) = .empty;
    func_instrs.ensureUnusedCapacity(self.alloc, node.functions.len) catch oom();

    for (node.functions) |*f| {
        const fn_name = self.internToken(f.name);
        const gop = ty.functions.getOrPutAssumeCapacity(fn_name);

        if (gop.found_existing) return self.err(
            .{ .already_declared_in_trait = .{
                .trait = self.ast.toSource(node.name),
                .name = self.ast.toSource(f.name),
            } },
            self.ast.getSpan(f.name),
        );
        const res = try self.fnDeclaration(f, ctx);

        gop.value_ptr.* = .{
            .ty = res.sym.type,
            .ast = if (f.body != null) f else null,
        };
    }

    return self.irb.addInstr(
        .{ .trait_decl = .{
            .name = name,
            .sym_index = sym_index,
            .type_id = self.ti.typeId(interned),
            .functions = func_instrs.toOwnedSlice(self.alloc) catch oom(),
        } },
        span.start,
    );
}

fn unionDecl(self: *Self, node: *const Ast.UnionDecl, ctx: *Context) StmtResult {
    var buf: [1024]u8 = undefined;
    const container_name = self.interner.internKeepRef(self.alloc, self.containers.render(&buf, .{ .sep = "." }));

    // TODO: anonymus union
    const name_tk = node.name orelse @panic("anonymus enums aren't supported yet");
    const name = self.internToken(name_tk);

    const span = self.ast.getSpan(name_tk);
    const interned = self.ti.newUnion(.{ .name = name, .container = container_name }, node.is_err);

    const sym_index = try self.declareSymbol(name, interned, false, span);

    ctx.self_type = interned;
    defer ctx.self_type = null;

    try self.openContainer(name_tk);
    defer self.closeContainer();

    const ty = &interned.@"union";
    const tags = try self.unionTags(node.tags, ty, ctx);
    const funcs = try self.containerFnDecls(node.functions, &ty.functions, ctx);
    const traits = try self.containerTraitImpls(interned, node.traits, &ty.traits, ctx);

    return self.irb.addInstr(
        .{ .union_decl = .{
            .name = name,
            .tags = tags,
            .sym_index = sym_index,
            .type_id = self.ti.typeId(interned),
            .functions = funcs,
            .traits = traits,
            .is_err = node.is_err,
        } },
        span.start,
    );
}

fn unionTags(self: *Self, tags: []const Ast.UnionDecl.Tag, ty: *Type.Union, ctx: *Context) Error![]const []const u8 {
    ty.tags.ensureTotalCapacity(self.alloc, @intCast(tags.len)) catch oom();
    var names = ArrayList([]const u8).initCapacity(self.alloc, @intCast(tags.len)) catch oom();

    for (tags) |tag| {
        const tag_res = try self.unionTag(tag, ctx);
        const gop = ty.tags.getOrPut(self.alloc, tag_res.name) catch oom();

        if (gop.found_existing) {
            return self.err(
                .{ .duplicate_tag = .{ .kind = "union", .name = self.ast.toSource(tag.name) } },
                self.ast.getSpan(tag.name),
            );
        } else {
            gop.value_ptr.* = tag_res.ty;
        }
        names.appendAssumeCapacity(self.alloc.dupe(u8, self.ast.toSource(tag.name)) catch oom());
    }

    return names.toOwnedSlice(self.alloc) catch oom();
}

fn unionTag(self: *Self, tag: Ast.UnionDecl.Tag, ctx: *const Context) Error!struct { name: InternerIdx, ty: *const Type } {
    const name = self.internToken(tag.name);
    const ty = if (tag.payload) |ty| try self.checkAndGetType(ty, null, ctx) else self.ti.cache.void;
    return .{ .name = name, .ty = ty };
}

fn use(self: *Self, node: *const Ast.Use) StmtResult {
    const name_token = if (node.alias) |alias| alias else node.names[node.names.len - 1];
    const module_name = self.internToken(name_token);

    // Check for empty items because it would fail to compile:
    //   use .math
    //   use .math{Vec2}
    if (self.scope.isModuleImported(module_name) and node.items == null) {
        return self.err(
            .{ .already_declared = .{ .name = self.ast.toSource(name_token) } },
            self.ast.getSpan(name_token),
        );
    }

    const old_path_builder = self.state.path_builder;
    const old_cwd = self.state.cwd;
    self.state.path_builder = self.state.path_builder.dup(self.alloc);
    defer {
        self.state.cwd = old_cwd;
        self.state.path_builder = old_path_builder;
    }

    const result = Importer.fetchImportedFile(
        self.io,
        self.alloc,
        self.ast,
        node.names,
        self.state,
    );
    const path = path: switch (result) {
        .rayfile => |f| {
            const interned = self.interner.intern(f.path);

            if (!self.state.modules.has(interned)) {
                Pipeline.runSubPipeline(self.io, self.alloc, self.state, f.name, f.path, f.content);
            }
            break :path interned;
        },
        .module => |m| m.path,
        .missing_file => |e| return self.err(
            .{ .missing_file_in_module = .{ .file = self.ast.toSource(e) } },
            self.ast.getSpan(e),
        ),
        .unknown_mod => |e| return self.err(
            .{ .unknown_module = .{ .name = self.ast.toSource(e) } },
            self.ast.getSpan(e),
        ),
    };

    if (node.items) |items| {
        const mod = self.state.modules.getFromPath(path).?;

        for (items) |item| {
            const item_token = if (item.alias) |alias| alias else item.item;
            const item_interned = self.internToken(item_token);
            const span = self.ast.getSpan(item_token);
            const item_name = self.internToken(item.item);

            // Symbols
            if (mod.sym_infos.get(item_name)) |sym| {
                if (sym.type.is(.function) or sym.type.is(.structure) or sym.type.is(.@"enum")) {
                    self.scope.declareExternSymbol(self.alloc, item_interned, sym);
                    continue;
                }
            }
            // Global variables
            else if (mod.globals_infos.get(item_name)) |cte| {
                self.scope.declareImportVar(self.alloc, cte) catch |e| {
                    return self.handleVarDeclErr(cte.name, false, e, span);
                };

                continue;
            }

            // Missing
            return self.err(
                .{ .missing_symbol_in_module = .{
                    .module = self.ast.toSource(node.names[node.names.len - 1]),
                    .symbol = self.ast.toSource(item.item),
                } },
                self.ast.getSpan(item.item),
            );
        }
    } else {
        self.scope.declareModule(self.alloc, module_name, self.ti.intern(.{ .module = path }));
    }

    return self.irb.addInstr(.noop, 0);
}

fn whileStmt(self: *Self, node: *const Ast.While, ctx: *Context) StmtResult {
    const span = self.ast.getSpan(node.pattern);
    const cond_res = try self.pattern(node.pattern, ctx);

    if (!cond_res.type.is(.bool)) return self.err(
        .{ .non_bool_cond = .{ .what = "while", .found = self.typeName(cond_res.type) } },
        span,
    );
    const body_res = try self.block(&node.body, 0, .{ .loopable = true }, ctx);

    return self.irb.addInstr(.{ .@"while" = .{ .cond = cond_res.instr, .body = body_res.instr } }, span.start);
}

pub const ExprResKind = enum {
    any,
    value,
    maybe,
    symbol,
    none,

    pub fn expects(self: ExprResKind) bool {
        return self == .any or self == .value or self == .symbol;
    }
};

pub fn analyzeExpr(self: *Self, expr: *const Expr, expect: ExprResKind, ctx: *Context) Result {
    const res = try switch (expr.*) {
        .array => |*e| self.array(e, ctx),
        .block => |*e| self.block(e, 0, .{ .exp_val = expect == .value }, ctx),
        .binop => |e| self.binop(e, ctx),
        .bool => |e| self.boolLit(e),
        .@"break" => |*e| self.breakExpr(e, ctx),
        .closure => |*e| self.closure(e, ctx),
        .deref => |e| self.deref(e, ctx),
        .fail => |e| self.fail(e, ctx),
        .field => |*e| self.field(e, ctx),
        .float => |e| self.floatLit(e, false),
        .fn_call => |*e| self.call(e, ctx),
        .grouping => |*e| self.analyzeExpr(e.expr, expect, ctx),
        .identifier => |e| self.identifier(e, ctx),
        .@"if" => |*e| self.ifExpr(e, expect, ctx),
        .implicit_selector => |e| self.implicitSelector(e, ctx),
        .indexing => |*e| self.indexing(e, ctx),
        .int => |e| self.intLit(e, false, ctx),
        .match => |e| self.match(e, expect, ctx),
        .null => |e| self.nullLit(e),
        .pattern => |e| self.pattern(e, ctx),
        .range => |e| self.range(e, ctx),
        .@"return" => |*e| self.returnExpr(e, ctx),
        .self => |e| self.identifier(e, ctx),
        .string => |e| self.string(e),
        .string_interp => |e| self.stringInterp(e, ctx),
        .struct_literal => |*e| self.structLiteral(e, ctx),
        .ternary => |*e| self.ternary(e, ctx),
        .trap => |e| self.trap(e, if (expect.expects()) .value else .none, ctx),
        .unary => |*e| self.unary(e, ctx),
    };

    const span = self.ast.getSpan(expr);
    const ty = res.type;

    switch (expect) {
        .any => try self.checkNotVoid(res, span),
        .value => {
            try self.checkNotVoid(res, span);

            // Functions are first class object and treated like values
            if (res.ti.is_sym and !ty.is(.function)) return self.err(
                .{ .expect_value_found_type = .{ .found = self.typeName(ty) } },
                self.ast.getSpan(expr),
            );
        },
        .maybe => {},
        .symbol => if (!res.ti.is_sym) return error.NotSymbol,
        // Either used by blocks or asked by top level statement but blocks consume `.none`
        .none => if (!res.type.is(.void)) {
            if (self.scope.isGlobal()) {
                return self.err(.expect_statement, self.ast.getSpan(expr));
            }
        },
    }

    return res;
}

/// Checks if a value is not void? If control flow indicates 'return' we don't even check
/// because 'return' expression always result in 'void' type as it exits scope
fn checkNotVoid(self: *Self, info: InstrInfos, span: Span) Error!void {
    if (info.cf == .@"return") return;
    if (info.type.is(.void)) return self.err(.void_value, span);
}

fn array(self: *Self, expr: *const Ast.Array, ctx: *Context) Result {
    const span = self.ast.getSpan(expr);
    var pure = true;
    var values = ArrayList(InstrIndex).initCapacity(self.alloc, expr.values.len) catch oom();
    var types: Set(*const Type) = .empty;

    // We extract the child here because if we have nested level of arrays like: [][]Foo,
    // when analyzing the sub-values we must take off a lyer at a time
    const old_decl = ctx.decl_type;
    defer ctx.decl_type = old_decl;

    if (ctx.decl_type) |decl| {
        ctx.decl_type = extractDeclType(decl);
    }

    for (expr.values) |val| {
        const val_res = try self.analyzeExpr(val, .value, ctx);
        const val_instr = val_res.instr;
        types.add(self.alloc, val_res.type) catch oom();

        pure = pure and val_res.ti.comp_time;
        values.appendAssumeCapacity(val_instr);
    }
    const ty = self.ti.intern(.{ .array = .{ .child = self.mergeTypes(types.keys()) } });
    const type_id = self.ti.typeId(ty);

    const instr = if (pure)
        self.arrayConstant(values.items, type_id, span.start)
    else
        self.irb.addInstr(
            .{ .array = .{
                .values = values.toOwnedSlice(self.alloc) catch oom(),
                .type_id = self.ti.typeId(ty),
            } },
            span.start,
        );

    return .{
        .type = ty,
        .ti = .{ .comp_time = pure },
        .instr = instr,
    };
}

fn arrayConstant(self: *Self, instrs: []const InstrIndex, type_id: type_mod.TypeId, offset: usize) InstrIndex {
    var vals = ArrayList(ConstIdx).initCapacity(self.alloc, instrs.len) catch oom();
    for (instrs) |instr| {
        vals.appendAssumeCapacity(self.irb.getConstantIdx(instr));
    }

    return self.irb.addInstr(
        .{ .constant = .{
            .index = self.state.addConstant(self.alloc, .{ .array = .{
                .type_id = type_id,
                .values = vals.toOwnedSlice(self.alloc) catch oom(),
            } }),
        } },
        offset,
    );
}

/// `pop_offset` is used to pop that amount less variables at scope closure
fn block(self: *Self, expr: *const Ast.Block, pop_offset: usize, opts: LexScope.Scope.Options, ctx: *Context) Result {
    self.scope.open(self.alloc, self.internLabel(expr.label), opts);

    var instrs: ArrayList(InstrIndex) = .empty;
    instrs.ensureTotalCapacity(self.alloc, expr.nodes.len) catch oom();

    var pure = false;
    var cf: InstrInfos.ControlFlow = .none;

    for (expr.nodes) |*node| {
        errdefer _ = self.scope.close();

        var res = try self.analyzeNode(node, .maybe, ctx);
        pure = pure and res.ti.comp_time;

        // Type checking is done in break expression analyzis
        if (!res.type.is(.void)) {
            instrs.appendAssumeCapacity(self.irb.wrapPreviousInstr(.pop));
        } else {
            instrs.appendAssumeCapacity(res.instr);
        }

        if (res.cf.exitScope()) {
            cf = res.cf;
            break;
        }
    }

    const popped_scope = self.scope.close();
    const final = ty: {
        // If the block returned and we have no breaks, it means we returned with 'return',
        // so we exited scope complytely
        if (cf == .@"return" and popped_scope.breaks.len == 0) break :ty self.ti.getCached(.void);

        // If the block partially or doesn't return, if we expect a value it's an error otherwise we
        // choose the safe option to return void
        if (cf == .none) {
            if (opts.exp_val) {
                return self.err(.block_all_path_dont_return, self.ast.getSpan(expr));
            }

            break :ty self.ti.getCached(.void);
        }

        // Else we merge all possibilities
        break :ty self.mergeTypes(popped_scope.breaks);
    };
    self.addDeferredInstr(&instrs, popped_scope.deferred);

    // TODO: protect cast
    return .{
        .type = final,
        .cf = if (cf == .@"return") .@"return" else .none,
        .instr = self.irb.addInstr(
            .{ .block = .{
                .instrs = instrs.toOwnedSlice(self.alloc) catch oom(),
                .pop_count = @intCast(popped_scope.pop_count - pop_offset),
                .is_expr = !final.is(.void),
            } },
            self.ast.getSpan(expr).start,
        ),
    };
}

/// Adds the deferred instructions in a LIFO order
fn addDeferredInstr(self: *Self, body: *ArrayList(InstrIndex), instrs: []const InstrIndex) void {
    body.ensureUnusedCapacity(self.alloc, instrs.len) catch oom();

    for (0..instrs.len) |i| {
        body.appendAssumeCapacity(instrs[instrs.len - i - 1]);
    }
}

fn internLabel(self: *Self, label: ?Ast.TokenIndex) ?InternerIdx {
    const lbl = label orelse return null;
    return self.internToken(lbl);
}

fn binop(self: *Self, expr: Ast.Binop, ctx: *Context) Result {
    if (expr.op == .in) {
        return self.in(expr, ctx);
    }

    const lhs = try self.analyzeExpr(expr.lhs, .value, ctx);

    // For enum literals
    const prev_decl = ctx.setAndGetPrevious(.decl_type, if (!lhs.type.is(.void)) lhs.type else null);
    defer ctx.decl_type = prev_decl;
    // For implicit selector in unions, even if the tag has a payload, for equality we compare
    // only the tag, no need to see the payload
    const prev_eq = ctx.setAndGetPrevious(.in_eq, expr.op == .equal_equal or expr.op == .bang_bang);
    defer ctx.in_eq = prev_eq;

    var rhs = try self.analyzeExpr(expr.rhs, .value, ctx);

    const lhs_type = lhs.type;
    const rhs_type = rhs.type;

    const lhs_span = self.ast.getSpan(expr.lhs);
    const rhs_span = self.ast.getSpan(expr.rhs);

    if (isStringConcat(expr.op, lhs_type, rhs_type)) {
        return .{
            .type = self.ti.cache.str,
            .instr = self.irb.addInstr(.{ .binop = .{ .op = .add_str, .lhs = lhs.instr, .rhs = rhs.instr } }, lhs_span.start),
        };
    } else if (isStringRepeat(expr.op, lhs_type, rhs_type)) {
        return .{
            .type = self.ti.cache.str,
            .instr = self.irb.addInstr(
                .{ .binop = .{
                    .op = .mul_str,
                    .lhs = if (lhs_type.is(.int)) lhs.instr else rhs.instr,
                    .rhs = if (lhs_type.is(.int)) rhs.instr else lhs.instr,
                } },
                lhs_span.start,
            ),
        };
    }

    const op: Instr.Binop.Op, const lhs_instr, const rhs_instr, const ty = instr: {
        switch (expr.op) {
            .plus, .slash, .star, .minus, .modulo => {
                if (self.overloadedBinop(expr.op, lhs, &rhs, lhs_span, rhs_span)) |ovreloaded| {
                    return ovreloaded;
                }

                const lhs_instr, const rhs_instr, const ty = self.binopArithmeticCoercion(lhs, rhs) catch |e| return switch (e) {
                    error.NonNumLsh => self.err(.{ .invalid_arithmetic = .{ .found = self.typeName(lhs.type) } }, lhs_span),
                    error.NonNumRhs => self.err(.{ .invalid_arithmetic = .{ .found = self.typeName(rhs.type) } }, rhs_span),
                };
                break :instr .{ getArithmeticOp(expr.op, ty), lhs_instr, rhs_instr, ty };
            },
            .greater_equal, .greater, .less_equal, .less => {
                const lhs_instr, const rhs_instr, const ty = self.binopArithmeticCoercion(lhs, rhs) catch |e| return switch (e) {
                    error.NonNumLsh => self.err(.{ .invalid_arithmetic = .{ .found = self.typeName(lhs.type) } }, lhs_span),
                    error.NonNumRhs => self.err(.{ .invalid_arithmetic = .{ .found = self.typeName(rhs.type) } }, rhs_span),
                };

                break :instr .{ getArithmeticOp(expr.op, ty), lhs_instr, rhs_instr, self.ti.getCached(.bool) };
            },
            .equal_equal, .bang_equal => {
                const lhs_instr, const rhs_instr, const ty = self.binopComparisonCoercion(expr, lhs, rhs) catch |e| return switch (e) {
                    error.NonNullLhs => self.err(.{ .non_null_comp_optional = .{ .found = self.typeName(lhs_type) } }, lhs_span),
                    error.NonNullRhs => self.err(.{ .non_null_comp_optional = .{ .found = self.typeName(rhs_type) } }, rhs_span),
                    error.Invalid => self.err(
                        .{ .invalid_comparison = .{ .ty1 = self.typeName(lhs_type), .ty2 = self.typeName(rhs_type) } },
                        self.ast.getSpan(expr),
                    ),
                };

                if (ty.is(.float)) {
                    self.warn(.float_equal, self.ast.getSpan(expr));
                }

                break :instr .{ getComparisonOp(expr.op, ty), lhs_instr, rhs_instr, self.ti.getCached(.bool) };
            },
            .@"and", .@"or" => {
                if (!lhs_type.is(.bool)) return self.err(.{ .invalid_logical = .{ .found = self.typeName(lhs_type) } }, lhs_span);
                if (!rhs_type.is(.bool)) return self.err(.{ .invalid_logical = .{ .found = self.typeName(rhs_type) } }, rhs_span);

                break :instr .{ if (expr.op == .@"and") .@"and" else .@"or", lhs.instr, rhs.instr, self.ti.getCached(.bool) };
            },
            .ampersand, .pipe, .hat, .tilde, .less_less, .greater_greater => {
                if (!lhs_type.is(.int)) return self.err(.{ .invalid_binary_arithmetic = .{ .found = self.typeName(lhs_type) } }, lhs_span);
                if (!rhs_type.is(.int)) return self.err(.{ .invalid_binary_arithmetic = .{ .found = self.typeName(rhs_type) } }, rhs_span);

                break :instr .{ getBinaryArithmeticOp(expr.op), lhs.instr, rhs.instr, self.ti.getCached(.int) };
            },
            .bang_bang => {
                const err_ty = lhs.type.as(.error_union) orelse return self.err(
                    .{ .fallback_err_on_non_err = .{ .found = self.typeName(lhs_type) } },
                    lhs_span,
                );
                if (err_ty.ok.is(.void)) return self.err(.void_value, lhs_span);

                break :instr .{ .bang_bang, lhs.instr, rhs.instr, self.mergeTypes(&.{ err_ty.ok, rhs.type }) };
            },
            .question_mark_question_mark => {
                const opt_ty = lhs.type.as(.optional) orelse return self.err(
                    .{ .fallback_opt_on_non_opt = .{ .found = self.typeName(lhs_type) } },
                    lhs_span,
                );
                if (opt_ty.is(.void)) return self.err(.void_value, lhs_span);

                break :instr .{ .question_mark_question_mark, lhs.instr, rhs.instr, self.mergeTypes(&.{ opt_ty, rhs.type }) };
            },
            else => unreachable,
        }
    };

    const instr = if (lhs.ti.comp_time and rhs.ti.comp_time)
        try self.foldBinop(op, lhs_instr, rhs_instr, lhs_span, rhs_span)
    else
        self.irb.addInstr(.{ .binop = .{ .op = op, .lhs = lhs_instr, .rhs = rhs_instr } }, lhs_span.start);

    return .{
        .type = ty,
        .ti = .{ .comp_time = lhs.ti.comp_time and rhs.ti.comp_time },
        .instr = instr,
    };
}

fn foldBinop(self: *Self, op: Instr.Binop.Op, lhs: InstrIndex, rhs: InstrIndex, lhs_span: Span, rhs_span: Span) Error!InstrIndex {
    const offset = lhs_span.start;
    const lval = self.getConstant(lhs);
    const rval = self.getConstant(rhs);

    return switch (op) {
        .sub_int => self.addConstantInstr(.{ .int = lval.int - rval.int }, offset),
        .add_int => self.addConstantInstr(.{ .int = lval.int + rval.int }, offset),
        .mul_int => self.addConstantInstr(.{ .int = lval.int * rval.int }, offset),
        .div_int => div: {
            if (rval.int == 0) {
                return self.err(.div_by_zero, rhs_span);
            }
            break :div self.addConstantInstr(.{ .int = @divFloor(lval.int, rval.int) }, offset);
        },

        .sub_float => self.addConstantInstr(.{ .float = lval.float - rval.float }, offset),
        .add_float => self.addConstantInstr(.{ .float = lval.float + rval.float }, offset),
        .mul_float => self.addConstantInstr(.{ .float = lval.float * rval.float }, offset),
        .div_float => div: {
            if (rval.float == 0) {
                return self.err(.div_by_zero, rhs_span);
            }
            break :div self.addConstantInstr(.{ .float = lval.float / rval.float }, offset);
        },

        .eq_int => self.addConstantInstr(.{ .bool = lval.int == rval.int }, offset),
        .eq_float => self.addConstantInstr(.{ .bool = lval.float == rval.float }, offset),
        .ne_int => self.addConstantInstr(.{ .bool = lval.int != rval.int }, offset),
        .ne_float => self.addConstantInstr(.{ .bool = lval.float != rval.float }, offset),
        .eq_bool => self.addConstantInstr(.{ .bool = lval.bool == rval.bool }, offset),
        .ne_bool => self.addConstantInstr(.{ .bool = lval.bool != rval.bool }, offset),
        .eq_str => self.addConstantInstr(.{ .bool = lval.string == rval.string }, offset),
        .ne_str => self.addConstantInstr(.{ .bool = lval.string != rval.string }, offset),

        .mod_int => self.addConstantInstr(.{ .int = @mod(lval.int, rval.int) }, offset),
        .mod_float => self.addConstantInstr(.{ .float = @mod(lval.float, rval.float) }, offset),

        .@"and" => self.addConstantInstr(.{ .bool = lval.bool and rval.bool }, offset),
        .@"or" => self.addConstantInstr(.{ .bool = lval.bool or rval.bool }, offset),

        .binary_and => self.addConstantInstr(.{ .int = lval.int & rval.int }, offset),
        .binary_or => self.addConstantInstr(.{ .int = lval.int | rval.int }, offset),
        .binary_xor => self.addConstantInstr(.{ .int = lval.int ^ rval.int }, offset),
        .shift_left => shift: {
            if (rval.int > std.math.maxInt(u6)) return self.err(
                .{ .shift_overflow = .{ .max = std.math.maxInt(u6), .found = rval.int } },
                rhs_span,
            );
            break :shift self.addConstantInstr(.{ .int = lval.int << @intCast(rval.int) }, offset);
        },
        .shift_right => shift: {
            if (rval.int > std.math.maxInt(u6)) return self.err(
                .{ .shift_overflow = .{ .max = std.math.maxInt(u6), .found = rval.int } },
                rhs_span,
            );
            break :shift self.addConstantInstr(.{ .int = lval.int >> @intCast(rval.int) }, offset);
        },

        .gt_float => self.addConstantInstr(.{ .bool = lval.float > rval.float }, offset),
        .ge_float => self.addConstantInstr(.{ .bool = lval.float >= rval.float }, offset),
        .lt_float => self.addConstantInstr(.{ .bool = lval.float < rval.float }, offset),
        .le_float => self.addConstantInstr(.{ .bool = lval.float <= rval.float }, offset),

        .gt_int => self.addConstantInstr(.{ .bool = lval.int > rval.int }, offset),
        .ge_int => self.addConstantInstr(.{ .bool = lval.int >= rval.int }, offset),
        .lt_int => self.addConstantInstr(.{ .bool = lval.int < rval.int }, offset),
        .le_int => self.addConstantInstr(.{ .bool = lval.int <= rval.int }, offset),

        .add_str, .bang_bang, .eq_null, .eq_ptr, .mul_str, .ne_null, .ne_ptr, .question_mark_question_mark => unreachable,
    };
}

fn isStringConcat(op: TokenTag, lhs: *const Type, rhs: *const Type) bool {
    return op == .plus and lhs.is(.str) and rhs.is(.str);
}

fn isStringRepeat(op: TokenTag, lhs: *const Type, rhs: *const Type) bool {
    return op == .star and ((lhs.is(.str) and rhs.is(.int)) or (lhs.is(.int) and rhs.is(.str)));
}

fn binopArithmeticCoercion(
    self: *Self,
    lhs: InstrInfos,
    rhs: InstrInfos,
) error{ NonNumLsh, NonNumRhs }!struct { InstrIndex, InstrIndex, *const Type } {
    const lhs_type = lhs.type;
    const rhs_type = rhs.type;

    if (!lhs_type.isNumeric()) return error.NonNumLsh;
    if (!rhs_type.isNumeric()) return error.NonNumRhs;

    if (lhs_type == rhs_type) {
        return .{ lhs.instr, rhs.instr, lhs_type };
    }

    if (lhs_type.is(.float) and rhs_type.is(.int)) {
        return .{ lhs.instr, self.castIntToFloat(rhs), lhs_type };
    }

    // Last case as `isNumeric` ensure that it's either a `float` or an `int`
    return .{ self.castIntToFloat(lhs), rhs.instr, rhs_type };
}

fn castIntToFloat(self: *Self, info: InstrInfos) InstrIndex {
    if (info.ti.comp_time) {
        const cte = self.getConstant(info.instr).int;
        return self.addConstantInstr(.{ .float = @floatFromInt(cte) }, self.irb.instrOffset(info.instr));
    }
    return self.irb.wrapInstr(.int_to_float, info.instr);
}

fn getArithmeticOp(op: TokenTag, ty: *const Type) Instr.Binop.Op {
    return switch (op) {
        .plus => if (ty.is(.int)) .add_int else .add_float,
        .slash => if (ty.is(.int)) .div_int else .div_float,
        .star => if (ty.is(.int)) .mul_int else .mul_float,
        .minus => if (ty.is(.int)) .sub_int else .sub_float,
        .modulo => if (ty.is(.int)) .mod_int else .mod_float,

        .less => if (ty.is(.int)) .lt_int else .lt_float,
        .less_equal => if (ty.is(.int)) .le_int else .le_float,
        .greater => if (ty.is(.int)) .gt_int else .gt_float,
        .greater_equal => if (ty.is(.int)) .ge_int else .ge_float,
        else => unreachable,
    };
}

fn overloadedBinop(self: *Self, op: TokenTag, lhs: InstrInfos, rhs: *InstrInfos, lhs_span: Span, rhs_span: Span) ?Result {
    const struct_type = lhs.type.as(.structure) orelse return null;

    const op_name = switch (op) {
        .minus => self.cached_names.minus,
        .plus => self.cached_names.plus,
        .star => self.cached_names.star,
        .slash => self.cached_names.slash,
        else => unreachable,
    };
    const op_fn = struct_type.functions.getPtr(op_name) orelse return null;

    const fn_type = &op_fn.type.function;
    _ = try self.performTypeCoercion(fn_type.params.values()[1].type, rhs, false, rhs_span);

    var args = ArrayList(Instr.Arg).initCapacity(self.alloc, 2) catch oom();
    args.appendAssumeCapacity(.{ .instr = lhs.instr });
    args.appendAssumeCapacity(.{ .instr = rhs.instr });

    return .{
        .type = fn_type.return_type,
        .ti = .{ .ext_mod = lhs.ti.ext_mod },
        .instr = self.irb.addInstr(
            .{
                .call = .{
                    .callee = self.irb.addInstr(
                        .{ .load_symbol = .{ .symbol = @intCast(op_fn.index), .module = op_fn.module } },
                        lhs_span.start,
                    ),
                    .args = args.toOwnedSlice(self.alloc) catch oom(),
                    .module = self.getExtModOrCurrent(lhs.ti.ext_mod),
                    .kind = fn_type.kind,
                },
            },
            lhs_span.start,
        ),
    };
}

fn getBinaryArithmeticOp(op: TokenTag) Instr.Binop.Op {
    return switch (op) {
        .ampersand => .binary_and,
        .pipe => .binary_or,
        .hat => .binary_xor,
        .less_less => .shift_left,
        .greater_greater => .shift_right,
        else => unreachable,
    };
}

fn binopComparisonCoercion(
    self: *Self,
    expr: Ast.Binop,
    lhs: InstrInfos,
    rhs: InstrInfos,
) error{ NonNullLhs, NonNullRhs, Invalid }!struct { InstrIndex, InstrIndex, *const Type } {
    const lhs_type = lhs.type;
    const rhs_type = rhs.type;

    if (lhs_type.isNumeric() and rhs_type.isNumeric()) {
        if (lhs_type == rhs_type) {
            return .{ lhs.instr, rhs.instr, lhs_type };
        }

        if (lhs_type.is(.float) and rhs_type.is(.int)) {
            return .{ lhs.instr, self.castIntToFloat(rhs), lhs_type };
        }

        return .{ self.castIntToFloat(lhs), rhs.instr, rhs_type };
    }

    if (lhs_type == rhs_type) {
        if (lhs_type.is(.bool) or lhs_type.is(.str) or lhs_type.is(.pointer)) {
            return .{ lhs.instr, rhs.instr, lhs_type };
        }

        const getTag = struct {
            pub fn getTag(ana: *Self, instr: InstrIndex, kind: enum { @"enum", @"union" }, offset: usize) InstrIndex {
                const instr_data = ana.irb.getInstr(instr);
                // If it's not a constant, we have to extract the tag from runtime value
                if (instr_data != .constant) {
                    if (kind == .@"enum") {
                        return ana.irb.wrapInstr(.enum_tag, instr);
                    } else {
                        return ana.irb.wrapInstr(.union_tag, instr);
                    }
                }

                // Else, it's a regular enum constant like `Foo.tagName` or `.tagName`
                const cte_index = instr_data.constant.index;
                const cte = ana.state.const_interner.get(cte_index);
                const tag_index = if (kind == .@"enum")
                    cte.enum_lit.tag_index
                else
                    cte.union_lit.tag_index;
                return ana.addConstantInstr(.{ .int = @intCast(tag_index) }, offset);
            }
        }.getTag;

        if (lhs_type.is(.@"union")) {
            // Two cases where we can optimize the comparison:
            //  - implicit_selector: `myUnion == .a`
            //  - union_lit: `myUnion == Foo.tagName`
            // When building an union, we'll land on `union_constr`: `myUnion == .tagName(value)`
            if (expr.rhs.* == .implicit_selector or self.isUnionLit(rhs.instr)) {
                return .{
                    // self.irb.wrapInstr(.union_tag, lhs.instr),
                    self.unionTagLiteral(lhs),
                    getTag(self, rhs.instr, .@"union", self.ast.getSpan(rhs.instr).start),
                    self.ti.getCached(.int),
                };
            }
        }

        if (lhs_type.is(.@"enum")) {
            return .{
                getTag(self, lhs.instr, .@"enum", self.ast.getSpan(expr.lhs).start),
                getTag(self, rhs.instr, .@"enum", self.ast.getSpan(expr.rhs).start),
                self.ti.getCached(.int),
            };
        }
    }

    if (lhs_type.is(.optional) or rhs_type.is(.optional)) {
        if (lhs_type.is(.null) or rhs_type.is(.null)) {
            if (lhs_type.is(.optional)) {
                return .{ lhs.instr, rhs.instr, lhs_type };
            } else {
                return .{ rhs.instr, lhs.instr, rhs_type };
            }
        }

        if (lhs_type.is(.optional)) return error.NonNullRhs;
        if (rhs_type.is(.optional)) return error.NonNullLhs;
    }

    // TODO: Eq trait
    const lhs_eq = lhs_type.getTraitImpl(self.interner.intern("Eq")) orelse return error.Invalid;
    _ = lhs_eq;

    return error.Invalid;
}

/// Checks if the instruction is a constant and check if it's the correct kind
pub fn isUnionLit(self: *const Self, instr: ir.Index) bool {
    const cte_instr = self.irb.getInstr(instr);
    if (cte_instr != .constant) return false;
    return self.state.const_interner.get(cte_instr.constant.index) == .union_lit;
}

fn unionTagLiteral(self: *Self, info: InstrInfos) InstrIndex {
    if (info.ti.comp_time) {
        const cte = self.getConstant(info.instr).union_lit;
        return self.addConstantInstr(.{ .int = @intCast(cte.tag_index) }, self.irb.instrOffset(info.instr));
    }
    return self.irb.wrapInstr(.union_tag, info.instr);
}

fn getComparisonOp(op: TokenTag, ty: *const Type) Instr.Binop.Op {
    return switch (ty.*) {
        .bool => if (op == .equal_equal) .eq_bool else .ne_bool,
        .int => if (op == .equal_equal) .eq_int else .ne_int,
        .float => if (op == .equal_equal) .eq_float else .ne_float,
        .pointer => if (op == .equal_equal) .eq_ptr else .ne_ptr,
        .str => if (op == .equal_equal) .eq_str else .ne_str,
        .null, .optional => if (op == .equal_equal) .eq_null else .ne_null,
        else => unreachable,
    };
}

fn breakExpr(self: *Self, expr: *const Ast.Break, ctx: *Context) Result {
    const span = self.ast.getSpan(expr);
    const scope_res = try self.getScope(expr.label, .@"break", span);
    var scope = self.scope.getScopeFromIndex(scope_res.index);

    const ty, const expr_instr = brk: {
        const e = expr.expr orelse {
            if (scope.opts.exp_val) {
                return self.err(.break_no_val_in_val_block, self.ast.getSpan(expr.kw));
            }

            break :brk .{ self.ti.getCached(.void), null };
        };

        if (!scope.opts.exp_val) {
            return self.err(.break_val_in_non_val_block, self.ast.getSpan(e));
        }

        const res = try self.analyzeExpr(e, .maybe, ctx);

        if (res.type.is(.void) and !res.cf.exitScope()) {
            return self.err(.void_value, span);
        }

        break :brk .{ res.type, res.instr };
    };

    // Get the pointer again as it could be invalidate with expression analyzis
    scope = self.scope.getScopeFromIndex(scope_res.index);
    const instr = self.irb.addInstr(
        .{ .@"break" = .{
            .instr = expr_instr,
            .depth = scope_res.depth,
            .pop_count = self.scope.stackSizeFrom(scope),
        } },
        span.start,
    );
    scope.breaks.append(self.alloc, ty) catch oom();

    // Break always return void because its value escapes scope
    return .{
        .type = self.ti.getCached(.void),
        .cf = .@"break",
        .instr = instr,
    };
}

fn closure(self: *Self, expr: *const Ast.FnDecl, ctx: *Context) Result {
    const span = self.ast.getSpan(expr);

    self.scope.open(self.alloc, null, .{ .barrier = true });
    errdefer _ = self.scope.close();

    const captures = try self.loadFunctionCaptures(&expr.meta.captures);
    const param_res = try self.fnParams(expr.params, ctx);

    // Update type for resolution in function's body
    const closure_type: Type.Function = .{
        .loc = null,
        .params = param_res.decls,
        .return_type = try self.checkAndGetType(expr.return_type, null, ctx),
        .kind = .normal,
    };
    const interned = self.ti.intern(.{ .function = closure_type });

    // TODO: create an anonymus name generator mechanism
    const sym_index = try self.declareSymbol(self.interner.intern("azert"), interned, false, span);

    const offset = span.start;

    ctx.fn_type = interned;
    var body: ArrayList(InstrIndex) = .empty;
    try self.fnBody(expr.body, &closure_type, &body, span, ctx);

    // TODO: protect the cast
    return .{
        .type = interned,
        .instr = self.irb.addInstr(
            .{ .fn_decl = .{
                .sym_index = sym_index,
                .type_id = self.ti.typeId(interned),
                .name = null,
                .body = body.toOwnedSlice(self.alloc) catch oom(),
                .defaults = param_res.defaults,
                .captures = captures,
            } },
            offset,
        ),
    };
}

pub fn implicitSelector(self: *Self, tag: Ast.TokenIndex, ctx: *Context) Result {
    const span = self.ast.getSpan(tag);
    const decl = ctx.decl_type orelse return self.err(.implicit_select_no_type, span);
    const tag_name = self.internToken(tag);

    const tag_res = try self.tagIndex(decl, tag_name, span) orelse return self.err(
        .{ .container_unknown_decl = .{
            .kind = if (decl.is(.@"union")) "union" else "enum",
            .ty = self.typeName(decl),
            .field = self.ast.toSource(tag),
        } },
        span,
    );

    // It must exist because type parsed before expression, so if not existing it would have errored already
    const sym = self.scope.getSymbolFromType(tag_res.ty) orelse self.state.symbol_table.get(tag_res.ty).?;

    if (tag_res.ty.as(.@"union")) |*u| {
        const tag_type = u.tags.get(tag_name).?;

        // If the tag type isn't void but we're not building an union instance like `.tag(value)`, error
        // The only case allowed is if we're an equality because we only check the tag: `myUnion == .tagName`
        if (!tag_type.is(.void) and !ctx.in_call and !ctx.in_eq) return self.err(
            .{ .implicit_select_union_tag_with_type = .{
                .tag = self.ast.toSource(tag),
                .expect = self.typeName(tag_type),
            } },
            span,
        );
    }

    // TODO: protect the cast
    const tag_lit: Constant.TagLit = .{
        .symbol = .{ .module = sym.module, .symbol = @intCast(sym.index) },
        .tag_index = @intCast(tag_res.index),
    };

    return .{
        .type = tag_res.ty,
        .ti = .{ .comp_time = true },
        .instr = self.addConstantInstr(
            if (tag_res.ty.is(.@"enum")) .{ .enum_lit = tag_lit } else .{ .union_lit = tag_lit },
            span.start,
        ),
    };
}

const TagRes = struct {
    index: usize,
    ty: *const Type,
};
fn tagIndex(self: *Self, ty: *const Type, tag: InternerIdx, span: Span) Error!?TagRes {
    return switch (ty.*) {
        .@"enum" => |t| .{
            .index = t.tags.getIndex(tag) orelse return null,
            .ty = ty,
        },
        .inline_union => |*t| findImplicitSelctInUnion(t, tag),
        .@"union" => |t| .{
            .index = t.tags.getIndex(tag) orelse return null,
            .ty = ty,
        },
        else => self.err(
            .{ .implicit_select_invalid_type = .{ .found = self.typeName(ty) } },
            span,
        ),
    };
}

fn findImplicitSelctInUnion(ty: *const Type.InlineUnion, tag: InternerIdx) ?TagRes {
    for (ty.types) |t| {
        const tag_res = if (t.as(.@"enum")) |e|
            e.tags.getIndex(tag)
        else if (t.as(.@"union")) |u|
            u.tags.getIndex(tag)
        else
            continue;

        return .{
            .index = tag_res orelse continue,
            .ty = t,
        };
    }

    return null;
}

fn deref(self: *Self, expr: Ast.Deref, ctx: *Context) Result {
    const span = self.ast.getSpan(expr.expr);
    const res = try self.analyzeExpr(expr.expr, .value, ctx);

    const ref = res.type.as(.pointer) orelse return self.err(
        .{ .invalid_deref = .{ .found = self.typeName(res.type) } },
        span,
    );

    return .{
        .type = ref.child,
        .ti = res.ti,
        .instr = self.irb.addInstr(.{ .deref = res.instr }, span.start),
    };
}

fn fail(self: *Self, expr: Ast.Fail, ctx: *Context) Result {
    const span = self.ast.getSpan(expr);
    const fn_type = ctx.fn_type orelse return self.err(.fail_outside_fn, span);
    const ty = fn_type.function.return_type;

    if (!ty.is(.error_union)) {
        return self.err(.fail_non_failable, span);
    }
    ctx.decl_type = ty.error_union.err;
    defer ctx.decl_type = null;

    var value_res = try self.analyzeExpr(expr.expr, .value, ctx);

    // We can't return an error with 'return' unless we're defining a method on the error's enum
    if (!value_res.type.isErr()) return self.err(
        .{ .fail_no_err = .{ .found = self.typeName(value_res.type) } },
        span,
    );

    value_res.type = try self.performTypeCoercion(ty, &value_res, true, self.ast.getSpan(expr.expr));

    return .{
        .type = value_res.type,
        .cf = .@"return",
        .instr = self.irb.addInstr(.{ .fail = .{ .value = value_res.instr } }, span.start),
    };
}

pub fn field(self: *Self, expr: *const Ast.Field, ctx: *Context) Result {
    const span = self.ast.getSpan(expr.structure);
    var struct_res = try self.analyzeExpr(expr.structure, .any, ctx);

    // Auto-dereference
    if (struct_res.type.as(.pointer)) |ptr| {
        struct_res.type = ptr.child;
        struct_res.instr = self.irb.wrapInstr(.deref, struct_res.instr);
    }

    const field_res = switch (struct_res.type.*) {
        .@"enum" => |ty| b: {
            const res = try self.enumAccess(struct_res, ty, expr.field);

            switch (res) {
                .tag => |tag| return tag,
                .decl => |decl| break :b decl,
            }
        },
        .module => |ty| return self.moduleAccess(expr.field, ty),
        .structure => |*ty| try self.structureAccess(expr.field, struct_res.type, ty, struct_res.ti.is_sym, ctx),
        .trait => try self.traitAccess(expr, struct_res.type, struct_res.ti.is_sym),
        .@"union" => |ty| b: {
            const res = try self.unionAccess(struct_res, ty, expr.field);

            switch (res) {
                .tag => |tag| return tag,
                .decl => |decl| break :b decl,
            }
        },

        .array => return self.runtimeObjFnAccess(.array, struct_res.instr, expr.field, struct_res.type),
        .c_array => return self.runtimeObjFnAccess(.c_array, struct_res.instr, expr.field, struct_res.type),
        .slice => return self.runtimeObjFnAccess(.slice, struct_res.instr, expr.field, struct_res.type),
        .str => return self.runtimeObjFnAccess(.string, struct_res.instr, expr.field, struct_res.type),

        else => return self.err(
            .{ .non_struct_field_access = .{ .found = self.typeName(struct_res.type) } },
            span,
        ),
    };

    const is_static = field_res.kind == .function and struct_res.ti.is_sym;

    if (!is_static and field_res.kind != .ray and field_res.kind != .zig and field_res.kind != .c and !ctx.in_call and !ctx.in_assign) {
        return self.boundMethod(field_res.type, field_res.index, struct_res.instr, span);
    }

    // Lhs must be heap_ref too. It's used to allow calls to break chains like: getVec().point1
    // If the object returned by getVec() is a literal for example, the rest of the chain will be a stack allocated object
    return .{
        .type = field_res.type,
        .ti = .{
            .heap = struct_res.ti.heap and field_res.type.isHeap(),
            .is_sym = field_res.kind == .function,
            .ext_mod = struct_res.ti.ext_mod,
        },
        // If it's a static function, we just call it
        .instr = if (is_static)
            self.irb.addInstr(
                .{ .load_symbol = .{
                    .symbol = @intCast(field_res.index),
                    .module = self.getExtModOrCurrent(struct_res.ti.ext_mod),
                } },
                span.start,
            )
            // Other wise we still want to compute 'self' to call the method on it
        else
            self.irb.addInstr(
                .{ .field = .{
                    .structure = struct_res.instr,
                    .index = field_res.index,
                    .kind = field_res.kind,
                } },
                span.start,
            ),
    };
}

fn boundMethod(self: *Self, func_type: *const Type, field_index: usize, structure: InstrIndex, span: Span) Result {
    const bounded_res = func_type.function.toBoundMethod(self.alloc);
    const ty = self.ti.intern(.{ .function = bounded_res.func });

    return .{
        .type = ty,
        .instr = self.irb.addInstr(
            .{ .bound_method = .{
                .structure = structure,
                .index = field_index,
                .self_ptr = bounded_res.self_ptr,
            } },
            span.start,
        ),
    };
}

fn enumAccess(self: *Self, enum_info: InstrInfos, ty: Type.Enum, tag_tk: Ast.TokenIndex) Error!UnionResult {
    const span = self.ast.getSpan(tag_tk);
    const text = self.ast.toSource(tag_tk);
    const tag_name = self.interner.intern(text);

    if (ty.tags.getIndex(tag_name)) |index| {
        // Can't access a tag on an instance
        if (!enum_info.ti.is_sym) {
            return self.err(.instance_tag_access, span);
        }

        return .{
            .tag = .{
                .type = self.ti.intern(.{ .@"enum" = ty }),
                .ti = .{ .comp_time = true },
                .instr = self.addConstantInstr(
                    .{ .enum_lit = .{
                        .symbol = self.irb.data(enum_info.instr).load_symbol,
                        .tag_index = index,
                    } },
                    self.ast.getSpan(tag_tk).start,
                ),
            },
        };
    } else if (ty.functions.get(tag_name)) |func| {
        return .{ .decl = .{ .type = func.type, .kind = .function, .index = func.index } };
    } else {
        // Traits
        for (ty.traits.values()) |trait| {
            if (trait.funcs.get(tag_name)) |f| {
                return .{ .decl = .{ .type = f.type, .kind = .function, .index = f.index } };
            }
        }
    }

    return self.err(
        .{ .container_unknown_decl = .{
            .kind = "enum",
            .ty = self.typeName(enum_info.type),
            .field = self.ast.toSource(tag_tk),
        } },
        span,
    );
}

fn runtimeObjFnAccess(self: *Self, kind: Instr.ObjFn.Kind, instr: InstrIndex, fn_tk: Ast.TokenIndex, ty: *const Type) Result {
    const func_name = self.ast.toSource(fn_tk);
    const map, const generic, const check_attr1 = switch (kind) {
        .array => .{ &self.state.array_fns, ty.array.child, false },
        .c_array => .{ &self.state.array_fns, ty.c_array.child, false },
        .slice => .{ &self.state.array_fns, ty.slice.child, true },
        .string => .{ &self.state.string_fns, self.ti.getCached(.void), false },
    };

    const func = f: {
        if (map.get(func_name)) |func| {
            if (!check_attr1 or func.type_info.attr1) {
                break :f func;
            }
        }

        return self.err(
            .{ .undeclared_field = .{ .structure = @tagName(kind), .field = func_name } },
            self.ast.getSpan(fn_tk),
        );
    };

    return .{
        .type = self.runtimeFnToType(func.type_info, generic),
        .instr = self.irb.addInstr(
            .{ .obj_func = .{
                .obj = instr,
                .fn_index = func.index,
                .kind = kind,
            } },
            self.ast.getSpan(fn_tk).start,
        ),
    };
}

fn runtimeFnToType(self: *Self, func: type_mod.ObjFnTypeInfo, current_generic: *const Type) *const Type {
    var params: Type.Function.ParamsMap = .empty;
    params.ensureTotalCapacity(self.alloc, func.params.len + 1) catch oom();
    params.putAssumeCapacity(
        self.interner.intern("self"),
        .{
            .type = current_generic,
            .default = null,
            .captured = false,
        },
    );

    for (func.params) |p| {
        const ty = self.runtimeObjToType(p.ty, current_generic);
        params.putAssumeCapacity(
            self.interner.intern(p.name),
            .{
                .type = ty,
                .default = null,
                .captured = false,
            },
        );
    }

    const ty: Type = .{ .function = .{
        .kind = .method,
        .loc = null,
        .params = params,
        .return_type = self.runtimeObjToType(func.return_type, current_generic),
    } };

    return self.ti.intern(ty);
}

fn runtimeObjToType(self: *Self, ty: type_mod.ObjFnTypeInfo.FnType, current_generic: *const Type) *const Type {
    return switch (ty) {
        .bool => self.ti.getCached(.bool),
        .int => self.ti.getCached(.int),
        .float => self.ti.getCached(.float),
        .str => self.ti.getCached(.str),
        .void => self.ti.getCached(.void),
        .generic => current_generic,
        .array_int => self.ti.intern(.{ .array = .{ .child = self.ti.getCached(.int) } }),
        .array_float => self.ti.intern(.{ .array = .{ .child = self.ti.getCached(.float) } }),
        .array_str => self.ti.intern(.{ .array = .{ .child = self.ti.getCached(.str) } }),
    };
}

const AccessResult = struct {
    type: *const Type,
    kind: Instr.Field.Kind,
    index: usize,
};

const UnionResult = union(enum) {
    tag: InstrInfos,
    decl: AccessResult,
};

fn unionAccess(self: *Self, union_info: InstrInfos, ty: Type.Union, tag_tk: Ast.TokenIndex) Error!UnionResult {
    const span = self.ast.getSpan(tag_tk);
    const text = self.ast.toSource(tag_tk);
    const tag_name = self.interner.intern(text);

    if (ty.tags.getIndex(tag_name)) |index| {
        if (!union_info.ti.is_sym) {
            return .{
                .tag = .{
                    .type = ty.tags.get(tag_name).?,
                    .instr = self.irb.addInstr(
                        .{ .union_unwrap = .{
                            .@"union" = union_info.instr,
                            .tag_index = index,
                        } },
                        self.ast.getSpan(tag_tk).start,
                    ),
                },
            };
        }

        return .{
            .tag = .{
                .type = self.ti.intern(.{ .@"union" = ty }),
                .ti = .{ .comp_time = ty.tags.get(tag_name).?.is(.void) },
                .instr = self.addConstantInstr(
                    .{ .union_lit = .{
                        .symbol = self.irb.data(union_info.instr).load_symbol,
                        .tag_index = index,
                    } },
                    self.ast.getSpan(tag_tk).start,
                ),
            },
        };
    } else if (ty.functions.get(tag_name)) |func| {
        return .{ .decl = .{ .type = func.type, .kind = .function, .index = func.index } };
    } else {
        // Traits
        for (ty.traits.values()) |trait| {
            if (trait.funcs.get(tag_name)) |f| {
                return .{ .decl = .{ .type = f.type, .kind = .function, .index = f.index } };
            }
        }
    }

    return self.err(
        .{ .union_unknown_decl = .{ .@"union" = self.typeName(union_info.type), .field = self.ast.toSource(tag_tk) } },
        span,
    );
}

fn structureAccess(
    self: *Self,
    field_tk: Ast.TokenIndex,
    ty: *const Type,
    struct_type: *const Type.Structure,
    is_symbol: bool,
    ctx: *Context,
) Error!AccessResult {
    const text = self.ast.toSource(field_tk);
    const field_name = self.interner.intern(text);

    // Fields
    if (struct_type.fields.getPtr(field_name)) |f| {
        return .{
            .type = f.type,
            .kind = switch (struct_type.lang) {
                .ray => .ray,
                .zig => .zig,
                .c => .c,
            },
            .index = struct_type.fields.getIndex(field_name).?,
        };
    }

    // Functions
    const func = func: {
        // Own
        if (struct_type.functions.get(field_name)) |f| {
            break :func f;
        }

        // Traits
        for (struct_type.traits.values()) |trait| {
            if (trait.funcs.get(field_name)) |f| {
                break :func f;
            }
        }

        return self.err(
            .{ .undeclared_field = .{ .structure = self.typeName(ty), .field = text } },
            self.ast.getSpan(field_tk),
        );
    };

    if (ctx.in_call) {
        const fn_type = &func.type.function;
        // Call method on type
        if (is_symbol and fn_type.kind == .method) {
            return self.err(.{ .call_method_on_type = .{ .name = text } }, self.ast.getSpan(field_tk));
        }
        // Call static on instance
        else if (!is_symbol and fn_type.kind != .method and fn_type.kind != .zig_method) {
            return self.err(.{ .call_static_on_instance = .{ .name = text } }, self.ast.getSpan(field_tk));
        }
    }

    return .{ .type = func.type, .kind = .function, .index = func.index };
}

fn traitAccess(self: *Self, expr: *const Ast.Field, ty: *const Type, is_sym: bool) Error!AccessResult {
    // Can only call functions on trait implementation, not on the type directly
    if (is_sym) return self.err(
        .{ .call_fn_on_trait = .{ .name = self.typeName(ty) } },
        self.ast.getSpan(expr.structure),
    );

    const trait_ty = &ty.trait;

    const fn_name = self.ast.toSource(expr.field);
    const interned = self.interner.intern(fn_name);
    const func = trait_ty.functions.get(interned) orelse return self.err(
        .{ .missing_fn_in_trait = .{
            .func = fn_name,
            .trait = self.interner.getKey(trait_ty.loc.name).?,
        } },
        self.ast.getSpan(expr.field),
    );

    // Here, we are not a symbol, so a trait object. Calling a non-method on a trait object
    // means that we call a static function on an instance
    if (func.ty.function.kind != .method) return self.err(
        .{ .call_static_fn_on_trait_obj = .{ .fn_name = fn_name } },
        self.ast.getSpan(expr.field),
    );

    return .{
        .type = func.ty,
        .kind = .virtual,
        .index = trait_ty.functions.getIndex(interned).?,
    };
}

fn moduleAccess(self: *Self, field_tk: Ast.TokenIndex, module_name: InternerIdx) Result {
    const span = self.ast.getSpan(field_tk);
    const text = self.ast.toSource(field_tk);

    const field_name = self.interner.intern(text);
    const module = self.state.modules.getFromPath(module_name).?;

    if (module.sym_infos.get(field_name)) |sym| {
        // TODO: protect the cast
        return .{
            .type = sym.type,
            .ti = .{ .is_sym = true, .ext_mod = sym.module },
            .instr = self.irb.addInstr(
                .{ .load_symbol = .{
                    .module = sym.module,
                    .symbol = @intCast(sym.index),
                    .lang = sym.lang,
                } },
                span.start,
            ),
        };
    }
    // Global
    else if (module.globals_infos.get(field_name)) |glob| {
        return .{
            .type = glob.type,
            .instr = self.irb.addInstr(
                .{ .identifier = .{
                    .index = glob.index,
                    .kind = .{ .global = .{ .module = module.index } },
                } },
                span.start,
            ),
        };
    }
    // Not found
    else return self.err(
        .{ .missing_symbol_in_module = .{
            .module = self.interner.getKey(module.name).?,
            .symbol = text,
        } },
        span,
    );
}

fn call(self: *Self, expr: *const Ast.FnCall, ctx: *Context) Result {
    const span = self.ast.getSpan(expr);

    var callee = callee: {
        const ctx_call = ctx.setAndGetPrevious(.in_call, true);
        defer ctx.in_call = ctx_call;
        const callee = try self.analyzeExpr(expr.callee, .any, ctx);

        if (callee.type.is(.@"union")) {
            return self.unionConstr(expr, callee, ctx);
        }

        break :callee callee;
    };

    const fn_type = callee.type.as(.function) orelse return self.err(.invalid_call_target, span);

    if (fn_type.kind == .method) {
        if (expr.callee.* == .identifier) return self.err(
            .{ .call_method_on_non_instance = .{ .name = self.ast.toSource(expr.callee.identifier) } },
            self.ast.getSpan(expr.callee.identifier),
        );

        // Handle '*self' and '&self'
        if (fn_type.params.values()[0].type.* == .pointer) {
            var field_callee = self.irb.data(callee.instr).field;
            field_callee.structure = self.irb.wrapInstr(.pointer, field_callee.structure);
            callee.instr = self.irb.addInstr(.{ .field = field_callee }, span.start);
        }
    }

    const args_res = try self.fnArgsList(expr.args, &fn_type, callee.ti.ext_mod, span, ctx);

    if (fn_type.kind == .intrinsic) {
        return try self.intrinsicCall(&fn_type, args_res.types[0], span);
    }
    if (callee.ti.parapoly) |p| {
        return try self.parapolyCall(args_res, p, callee.ti.ext_mod, span, ctx);
    }

    return .{
        .type = fn_type.return_type,
        .ti = .{ .ext_mod = callee.ti.ext_mod },
        .instr = self.irb.addInstr(
            .{ .call = .{
                .callee = callee.instr,
                .args = args_res.instrs,
                .module = self.getExtModOrCurrent(callee.ti.ext_mod),
                .kind = fn_type.kind,
            } },
            span.start,
        ),
    };
}

fn parapolyCall(
    self: *Self,
    args: ArgRes,
    parapoly: *ParapolySym,
    ext_mod: ?ModIndex,
    span: Span,
    ctx: *Context,
) Result {
    const spec_res = try self.specialize(parapoly, args.types, ctx);
    const fn_type = &spec_res.type.function;
    const load_instr = self.irb.addInstr(
        .{ .load_symbol = .{ .symbol = @intCast(spec_res.index), .module = spec_res.module } },
        span.start,
    );

    return .{
        .type = fn_type.return_type,
        .ti = .{ .ext_mod = ext_mod },
        .instr = self.irb.addInstr(
            .{ .call = .{
                .callee = load_instr,
                .args = args.instrs,
                .module = self.getExtModOrCurrent(ext_mod),
                .kind = fn_type.kind,
            } },
            span.start,
        ),
    };
}

fn specialize(
    self: *Self,
    parapoly: *ParapolySym,
    arg_types: []const *const Type,
    ctx: *Context,
) Error!LexScope.ParapolySym.Declared {
    const spec_res = try self.specializeType(parapoly, arg_types);
    const spec_type = spec_res.type;

    const gop = parapoly.cached.getOrPut(self.alloc, spec_res.hash) catch oom();
    if (gop.found_existing) {
        const spec = gop.value_ptr.*;

        return .{
            .index = spec.index,
            .module = spec.module,
            .type = spec.type,
        };
    }

    const prev_fn_type = ctx.setAndGetPrevious(.fn_type, spec_type);
    defer ctx.fn_type = prev_fn_type;

    const fn_type = &spec_type.function;
    const name = fn_type.loc.?.name;

    const sym_index = try self.declareSymbol(
        name,
        spec_type,
        false,
        self.ast.getSpan(parapoly.name),
    );

    self.scope.open(self.alloc, null, .{ .barrier = true });
    errdefer _ = self.scope.close();

    self.containers.append(self.alloc, self.ast.toSource(parapoly.name));
    defer _ = self.containers.pop();

    // Params
    for (fn_type.params.keys(), fn_type.params.values()) |k, v| {
        _ = self.scope.declareVar(self.alloc, k, v.type, self.mod_index, .{}) catch unreachable;
    }

    var body: ArrayList(InstrIndex) = .empty;
    const span = self.ast.getSpan(parapoly.ast);
    try self.fnBody(parapoly.ast, fn_type, &body, span, ctx);

    const decl_instr = self.irb.addInstr(
        .{ .fn_decl = .{
            .sym_index = sym_index,
            .type_id = self.ti.typeId(spec_type),
            .name = name,
            .body = body.toOwnedSlice(self.alloc) catch oom(),
            .defaults = parapoly.defaults,
            .captures = &.{},
        } },
        span.start,
    );
    self.irb.addRootInstr(decl_instr);

    const new_sym: LexScope.ParapolySym.Declared = .{
        .index = sym_index,
        .module = self.mod_index,
        .type = spec_type,
    };
    gop.value_ptr.* = new_sym;

    return new_sym;
}

const SpecTypeRes = struct {
    type: *const Type,
    hash: usize,
};
fn specializeType(self: *Self, parapoly: *ParapolySym, arg_types: []const *const Type) Error!SpecTypeRes {
    const fn_type = parapoly.decl.as(.function) orelse @panic("expect a function");
    const spec_loc = self.specializeLoc(parapoly, fn_type.loc.?);
    const spec_type = self.ti.newFunction(spec_loc, fn_type.kind);
    var spec_fn = &spec_type.function;
    spec_fn.params.ensureTotalCapacity(self.alloc, fn_type.params.count()) catch oom();

    // Specialized parametric type. Maps the parametric to the specialized one
    var specialized: AutoArrayHashMapUnmanaged(*const Type, *const Type) = .empty;
    defer specialized.deinit(self.alloc);

    for (arg_types, fn_type.params.keys(), fn_type.params.values()) |arg, param_name, param| {
        var new_param = param;

        if (param.type.is(.parametric)) {
            const gop = specialized.getOrPut(self.alloc, param.type) catch oom();
            if (gop.found_existing) {
                new_param.type = gop.value_ptr.*;
            } else {
                gop.value_ptr.* = arg;
                new_param.type = arg;
            }
        }

        spec_fn.params.putAssumeCapacity(param_name, new_param);
    }

    const ret = fn_type.return_type;
    spec_fn.return_type = if (ret.* == .parametric) specialized.get(ret).? else ret;

    return .{
        .type = spec_type,
        .hash = self.specializeHash(specialized.values()),
    };
}

fn specializeHash(self: *Self, types: []const *const Type) usize {
    var hasher = std.hash.Wyhash.init(0);
    for (types) |ty| {
        ty.hash(self.alloc, &hasher);
    }

    return hasher.final();
}

fn specializeLoc(self: *Self, parapoly: *const ParapolySym, base_loc: Type.Loc) Type.Loc {
    const id = parapoly.cached.count();
    const base_name = self.interner.getKey(base_loc.name).?;
    // We don't free the new name because interner needs a stable reference to it
    // when deallocating the arena, it'll free the buffer
    const new_name = std.fmt.allocPrint(self.alloc, "{s}@{}", .{ base_name, id }) catch oom();

    return .{
        .name = self.interner.intern(new_name),
        .container = base_loc.container,
    };
}

const ArgRes = struct {
    instrs: []const Instr.Arg,
    types: []const *const Type,
};
/// Returns all the arguments instructions and the first argument type (used by intrinsic calls)
fn fnArgsList(
    self: *Self,
    args: []const Ast.FnCall.Arg,
    ty: *const Type.Function,
    ext_mod: ?ModIndex,
    err_span: Span,
    ctx: *Context,
) Error!ArgRes {
    var proto = ty.proto(self.alloc);
    const param_count = proto.count();
    const params = ty.getParams();

    // Specialized parametric type. Maps the parametric to the specialized one
    var specialized: AutoHashMapUnmanaged(*const Type, *const Type) = .empty;
    defer specialized.deinit(self.alloc);

    if (args.len > param_count) return self.err(
        .{ .too_many_fn_args = .{ .expect = param_count, .found = args.len } },
        err_span,
    );

    var instrs = self.alloc.alloc(Instr.Arg, params.len) catch oom();
    var types = self.alloc.alloc(*const Type, params.len) catch oom();

    for (params, 0..) |param, i| {
        if (param.default) |def| {
            instrs[i] = .{ .default = .{
                .constant = def,
                .module = self.getExtModOrCurrent(ext_mod),
            } };
        }
    }

    const prev_decl = ctx.setAndGetPrevious(.decl_type, null);
    defer ctx.decl_type = prev_decl;

    for (args, 0..) |arg, i| {
        const span = self.ast.getSpan(arg.value);
        const param_res = try self.getFnParamIndex(i, arg, ty, &proto);

        self.maybeDeclExtSymAndSetDeclType(param_res.info.type, ext_mod, ctx);

        var value = try self.analyzeExpr(arg.value, .value, ctx);

        if (param_res.info.type.is(.parametric)) {
            const gop = specialized.getOrPut(self.alloc, param_res.info.type) catch oom();
            if (gop.found_existing) {
                _ = try self.performTypeCoercion(gop.value_ptr.*, &value, false, span);
            } else {
                gop.value_ptr.* = value.type;
            }
        } else {
            _ = try self.performTypeCoercion(param_res.info.type, &value, false, span);
        }

        if (param_res.info.captured) {
            value.instr = self.irb.wrapPreviousInstr(.box);
        }

        instrs[param_res.index] = .{ .instr = value.instr };
        types[i] = value.type;
    }

    // Check if any missing non-default parameter
    const err_count = self.errs.items.len;

    var it = proto.iterator();
    while (it.next()) |p| {
        if (p.value_ptr.done or p.value_ptr.default != null) continue;
        self.err(
            .{ .missing_function_param = .{ .name = self.interner.getKey(p.key_ptr.*).? } },
            err_span,
        ) catch {};
    }

    return if (err_count < self.errs.items.len)
        error.Err
    else
        .{ .instrs = instrs, .types = types };
}

const ParamRes = struct {
    index: usize,
    info: Type.Function.Parameter,
};
fn getFnParamIndex(
    self: *Self,
    index: usize,
    arg: Ast.FnCall.Arg,
    ty: *const Type.Function,
    proto: *Type.Function.Proto,
) Error!ParamRes {
    const params = ty.getParams();

    if (arg.name) |param_name| {
        if (ty.kind == .bound) return self.err(
            .named_arg_in_bounded,
            self.ast.getSpan(param_name),
        );

        const name = self.internToken(param_name);
        const gop = proto.getOrPutAssumeCapacity(name);

        if (gop.value_ptr.done) return self.err(
            .{ .duplicate_param = .{ .name = self.ast.toSource(param_name) } },
            self.ast.getSpan(param_name),
        );
        gop.value_ptr.done = true;

        const param_info = ty.params.get(name) orelse return self.err(
            .{ .unknown_param = .{ .name = self.ast.toSource(param_name) } },
            self.ast.getSpan(param_name),
        );

        return .{ .index = gop.index, .info = param_info };
    } else {
        proto.values()[index].done = true;

        return .{ .index = index, .info = params[index] };
    }
}

fn intrinsicCall(self: *Self, ty: *const Type.Function, first_param: *const Type, span: Span) Result {
    // Unreachable because if function declared with `kind == .intrinsic` it has been registered
    const intrinsic = self.state.native_reg.intrinsics.get(ty.loc.?.name) orelse unreachable;

    return .{
        .instr = intrinsic(self, first_param, span.start),
        .type = ty.return_type,
    };
}

const IdentRes = struct {
    type: *const Type,
    comp_time: bool = true,
    instr: InstrIndex,
    module: ?ModIndex = null,
    kind: union(enum) {
        variable,
        symbol,
        // TODO: no need to give an index? Is pointer stable?
        parapoly: *ParapolySym,
    },
};

/// Tries to find a match from variables and symbols and returns its type while emitting an instruction
fn resolveIdentifier(self: *Self, token_name: Ast.TokenIndex, initialized: bool, ctx: *const Context) Error!IdentRes {
    const span = self.ast.getSpan(token_name);
    const text = self.ast.toSource(token_name);
    const name = self.interner.intern(text);

    if (self.variableIdentifier(name, span)) |res| {
        if (initialized and !res.variable.initialized) return self.err(
            .{ .use_uninit_var = .{ .name = text } },
            self.ast.getSpan(token_name),
        );
        res.variable.used = true;
        res.variable.initialized = true;

        if (ctx.in_assign) {
            if (res.variable.constant) {
                return self.err(
                    .{ .assign_to_constant = .{ .name = text } },
                    span,
                );
            }
            if (res.variable.type.as(.pointer)) |ptr| {
                if (ptr.is_const) return self.err(
                    .{ .assign_to_constant = .{ .name = text } },
                    span,
                );
            }
        }

        if (ctx.in_call and res.variable.constant) return self.err(
            .{ .call_method_on_constant = .{ .name = text } },
            span,
        );

        return .{
            .type = res.variable.type,
            .kind = .variable,
            .comp_time = false,
            .instr = res.instr,
            .module = res.variable.sym_ext_mod,
        };
    }

    return try self.resolveSymbol(text, span, ctx) orelse self.err(
        .{ .undeclared_var = .{ .name = text } },
        span,
    );
}

fn resolveSymbol(self: *Self, name_text: []const u8, span: Span, ctx: *const Context) Error!?IdentRes {
    const name = self.interner.intern(name_text);

    // TODO: anonymus enum
    const sym_name = if (name == self.cached_names.Self) b: {
        const ty = ctx.self_type orelse return self.err(.big_self_outside_decl, span);
        break :b switch (ty.*) {
            .@"enum" => |t| if (t.loc) |loc| loc.name else @panic("TODO"),
            .@"union" => |t| t.loc.name,
            .structure => |t| t.loc.name,
            else => unreachable,
        };
    } else name;

    if (self.symbolIdentifier(sym_name, span)) |res| {
        return .{ .type = res.sym.type, .kind = .symbol, .instr = res.instr, .module = res.sym.module };
    }

    // Parapoly
    if (self.scope.getSymbolParapoly(sym_name)) |sym| {
        return .{ .type = sym.decl, .kind = .{ .parapoly = sym }, .instr = 0, .module = sym.module };
    }

    if (self.scope.getModule(name)) |mod| {
        return .{ .type = mod, .kind = .symbol, .instr = 0 };
    }

    return null;
}

fn expectSymbol(self: *Self, name_text: []const u8, span: Span, ctx: *const Context) Error!IdentRes {
    const sym = try self.resolveSymbol(name_text, span, ctx);

    return sym orelse self.err(
        .{ .undeclared_type = .{ .found = name_text } },
        span,
    );
}

const VariableInstr = struct { variable: *LexScope.Variable, instr: InstrIndex };

fn expectVariableIdentifier(self: *Self, token_name: Ast.TokenIndex) Error!VariableInstr {
    const span = self.ast.getSpan(token_name);
    const text = self.ast.toSource(token_name);
    const name = self.interner.intern(text);

    return self.variableIdentifier(name, span) orelse return self.err(
        .{ .undeclared_var = .{ .name = self.interner.getKey(name).? } },
        span,
    );
}

/// Tries to find a variable in scopes and returns it while emitting an instruction
fn variableIdentifier(self: *Self, name: InternerIdx, span: Span) ?VariableInstr {
    const variable, const scope_offset = self.scope.getVariable(name) orelse return null;

    var instr = switch (variable.kind) {
        .global => |glob| self.irb.addInstr(
            .{ .identifier = .{
                .index = variable.index,
                .kind = .{ .global = .{ .module = glob.module } },
            } },
            span.start,
        ),
        .local => self.irb.addInstr(
            .{
                .identifier = .{
                    .index = variable.index + scope_offset,
                    .kind = .{ .local = .{ .duplicate = !variable.constant and variable.type.isHeap() } },
                },
            },
            span.start,
        ),
    };

    if (variable.captured) {
        instr = self.irb.wrapPreviousInstr(.unbox);
    }

    return .{ .variable = variable, .instr = instr };
}

/// Tries to find a symbol in scopes and returns it while emitting an instruction
const SymIdentRes = struct {
    sym: LexScope.Symbol,
    instr: InstrIndex,
};
fn symbolIdentifier(self: *Self, name: InternerIdx, span: Span) ?SymIdentRes {
    const sym = self.scope.getSymbol(name) orelse return null;

    // TODO: protect cast
    return .{
        .sym = sym,
        .instr = self.irb.addInstr(
            .{ .load_symbol = .{
                .module = sym.module,
                .symbol = @intCast(sym.index),
                .lang = sym.lang,
            } },
            span.start,
        ),
    };
}

// For if, we have to check coehrence of the branches because it can be used as a direct expression like:
//  var a = if true do 4 else null // results in a ?int
// When the branches are scopes, types are checked by the block expression
fn ifExpr(self: *Self, expr: *const Ast.If, expect: ExprResKind, ctx: *Context) Result {
    const span = self.ast.getSpan(expr.pattern);

    const cond_res = try self.pattern(expr.pattern, ctx);

    // We can continue to analyze if the condition isn't a bool
    if (!cond_res.type.is(.bool)) self.err(
        .{ .non_bool_cond = .{ .what = "if", .found = self.typeName(cond_res.type) } },
        span,
    ) catch {};

    // Analyze then branch
    const then_res = try self.analyzeNode(&expr.then, expect, ctx);

    var else_res: ?InstrInfos = null;

    if (expr.@"else") |*n| {
        else_res = try self.analyzeNode(n, expect, ctx);
    } else if (expect == .value) {
        return self.err(
            .{ .missing_else_clause = .{ .if_type = self.typeName(then_res.type) } },
            self.ast.getSpan(expr),
        );
    }

    const branch_res = self.checkIfBranches(then_res, else_res);

    return .{
        .type = branch_res.type,
        .ti = .{ .comp_time = false },
        .cf = branch_res.cf,
        .instr = self.irb.addInstr(
            .{ .@"if" = .{
                .cond = cond_res.instr,
                .then = then_res.instr,
                .@"else" = if (else_res) |r| r.instr else null,
            } },
            span.start,
        ),
    };
}

const IfBranchesRes = struct {
    type: *const Type,
    cf: InstrInfos.ControlFlow = .none,
};
fn checkIfBranches(self: *Self, then_info: InstrInfos, else_info_opt: ?InstrInfos) IfBranchesRes {
    const then_type = self.ifBranchType(then_info);
    const else_info = else_info_opt orelse return .{ .type = then_type };

    if (then_info.cf.exitScope() and else_info.cf.exitScope()) return .{
        .type = self.ti.getCached(.void),
        .cf = if (then_info.cf == .@"return" and else_info.cf == .@"return")
            .@"return"
        else
            .@"break",
    };

    return .{ .type = self.mergeTypes(&.{ then_type, self.ifBranchType(else_info) }) };
}

fn ifBranchType(self: *Self, info: InstrInfos) *const Type {
    return if (info.cf.exitScope()) return self.ti.getCached(.void) else info.type;
}

fn in(self: *Self, expr: Ast.Binop, ctx: *Context) Result {
    const span = self.ast.getSpan(expr);
    const needle_res = try self.analyzeExpr(expr.lhs, .value, ctx);
    const haystack_res = try self.analyzeExpr(expr.rhs, .value, ctx);

    const exp_type, const kind: Instr.In.Kind = switch (haystack_res.type.*) {
        .array => |t| .{ t.child, .array },
        .range => .{ self.ti.getCached(.int), .range },
        .str => .{ self.ti.getCached(.str), .string },
        else => |*t| return self.err(
            .{ .invalid_in_type = .{ .found = self.typeName(t) } },
            self.ast.getSpan(expr.rhs),
        ),
    };

    if (needle_res.type != exp_type) return self.err(
        .{ .type_mismatch = .{
            .expect = self.typeName(exp_type),
            .found = self.typeName(needle_res.type),
        } },
        span,
    );

    return .{
        .type = needle_res.type,
        .instr = self.irb.addInstr(
            .{ .in = .{
                .needle = needle_res.instr,
                .haystack = haystack_res.instr,
                .kind = kind,
            } },
            span.start,
        ),
    };
}

fn indexing(self: *Self, expr: *const Ast.Indexing, ctx: *Context) Result {
    const span = self.ast.getSpan(expr.expr);
    // While resolving indecies, we turn off 'in_assign' flag because if the index is a const
    // variable it's gonna error because it's resolved as the lhs of assignment
    const prev_assign = ctx.setAndGetPrevious(.in_assign, false);
    const index, const index_kind = try self.expectIndex(expr.index, ctx);
    ctx.in_assign = prev_assign;

    const expr_res = try self.analyzeExpr(expr.expr, .value, ctx);

    const elem_type = switch (expr_res.type.*) {
        .array => |t| switch (index_kind) {
            .scalar => t.child,
            .range => expr_res.type,
        },
        .c_array => |t| switch (index_kind) {
            .scalar => t.child,
            .range => expr_res.type,
        },
        .slice => |t| b: {
            if (ctx.in_assign and t.is_const) return self.err(
                .{ .assign_to_constant = .{ .name = self.typeName(expr_res.type) } },
                span,
            );

            break :b switch (index_kind) {
                .scalar => t.child,
                .range => expr_res.type,
            };
        },
        .str => if (ctx.in_assign)
            return self.err(.index_assign_str, span)
        else
            expr_res.type,
        else => return self.err(
            .{ .non_indexable_type = .{ .found = self.typeName(expr_res.type) } },
            span,
        ),
    };

    return .{
        .type = elem_type,
        .ti = .{ .heap = elem_type.isHeap() },
        .instr = self.irb.addInstr(
            .{ .indexing = .{
                .expr = expr_res.instr,
                .index = index,
                .index_kind = index_kind,
                .kind = switch (expr_res.type.*) {
                    .array => .array,
                    .c_array => .c_array,
                    .slice => .slice,
                    .str => .str,
                    else => unreachable,
                },
            } },
            self.ast.getSpan(expr).start,
        ),
    };
}

/// Analyze the expression and return an error if the type isn't an integer
fn expectIndex(self: *Self, expr: *const Expr, ctx: *Context) Error!struct { InstrIndex, Instr.Indexing.IndexKind } {
    const prev_indexing = ctx.setAndGetPrevious(.in_indexing, true);
    defer ctx.in_indexing = prev_indexing;

    const res = try self.analyzeExpr(expr, .value, ctx);

    return switch (res.type.*) {
        .int => .{ res.instr, .scalar },
        .range => .{ res.instr, .range },
        else => self.err(
            .{ .invalid_index = .{ .found = self.typeName(res.type) } },
            self.ast.getSpan(expr),
        ),
    };
}

pub fn boolLit(self: *Self, expr: Ast.Bool) Result {
    return .{
        .type = self.ti.cache.bool,
        .ti = .{ .comp_time = true },
        .instr = self.addConstantInstr(
            .{ .bool = self.ast.token_tags[expr] == .true },
            self.ast.getSpan(expr).start,
        ),
    };
}

pub fn floatLit(self: *Self, expr: Ast.Float, negate: bool) Result {
    var span = self.ast.getSpan(expr);
    if (negate) {
        span.start -= 1;
    }
    // Unreachable thanks to lexing
    const value = std.fmt.parseFloat(f64, self.ast.toSource(span)) catch unreachable;

    return .{
        .type = self.ti.cache.float,
        .ti = .{ .comp_time = true },
        .instr = self.addConstantInstr(.{ .float = value }, span.start),
    };
}

pub fn intLit(self: *Self, expr: Ast.Int, negate: bool, ctx: *const Context) Result {
    var span = self.ast.getSpan(expr);
    if (negate) {
        span.start -= 1;
    }

    const text = self.ast.toSource(span);
    const value = std.fmt.parseInt(i64, text, 0) catch |e| switch (e) {
        error.Overflow => return self.err(.{ .int_overflow = .{ .value = text } }, span),
        // Unreachable thanks to lexing
        else => unreachable,
    };
    var ty = self.ti.getCached(.int);

    if (ctx.decl_type) |decl| {
        switch (decl.*) {
            .u8 => {
                try self.checkIntMaxValue(u8, value, span);
                ty = self.ti.getCached(.u8);
            },
            .uint => {
                try self.checkIntMaxValue(c_uint, value, span);
                ty = self.ti.getCached(.uint);
            },
            else => {},
        }
    }

    return .{
        .type = ty,
        .ti = .{ .comp_time = true },
        .instr = self.addConstantInstr(.{ .int = value }, span.start),
    };
}

fn checkIntMaxValue(self: *Self, T: type, value: i64, span: Span) Error!void {
    if (value > std.math.maxInt(T)) {
        return self.err(.aboveIntMax(T), span);
    }
}

pub fn identifier(self: *Self, expr: Ast.Identifier, ctx: *Context) Result {
    // No need for the value to be initialized to be assigned
    const res = try self.resolveIdentifier(expr, if (ctx.in_assign) false else true, ctx);
    return .{
        .type = res.type,
        .ti = .{
            .heap = res.type.isHeap(),
            .is_sym = res.kind != .variable,
            .comp_time = false,
            .ext_mod = res.module,
            .parapoly = switch (res.kind) {
                .parapoly => |p| p,
                else => null,
            },
        },
        .instr = res.instr,
    };
}

pub fn nullLit(self: *Self, expr: Ast.Null) Result {
    return .{
        .type = self.ti.cache.null,
        .ti = .{ .comp_time = true },
        .instr = self.addConstantInstr(.null, self.ast.getSpan(expr).start),
    };
}

pub fn string(self: *Self, expr: Ast.String) Result {
    return .{
        .type = self.ti.cache.str,
        .ti = .{ .comp_time = true },
        .instr = self.irb.addInstr(
            .{ .constant = .{
                .index = self.state.addConstant(self.alloc, .{ .string = self.interner.intern(expr.text) }),
            } },
            expr.span.start,
        ),
    };
}

pub fn stringInterp(self: *Self, expr: Ast.StringInterp, ctx: *Context) Result {
    const span = self.ast.getSpan(expr);
    var exprs = ArrayList(InstrIndex).initCapacity(self.alloc, expr.exprs.len) catch oom();
    var literals = ArrayList(ConstIdx).initCapacity(self.alloc, expr.literals.len) catch oom();

    for (expr.literals) |l| {
        literals.appendAssumeCapacity(self.addConstant(.{ .string = self.interner.intern(l) }));
    }

    for (expr.exprs) |e| {
        const res = try self.analyzeExpr(e, .value, ctx);
        exprs.appendAssumeCapacity(res.instr);
    }

    return .{
        .type = self.ti.cache.str,
        .instr = self.irb.addInstr(
            .{ .string_interp = .{
                .exprs = exprs.toOwnedSlice(self.alloc) catch oom(),
                .literals = literals.toOwnedSlice(self.alloc) catch oom(),
            } },
            span.start,
        ),
    };
}

fn match(self: *Self, expr: Ast.Match, expect: ExprResKind, ctx: *Context) Result {
    const value = try self.analyzeExpr(expr.expr, .value, ctx);
    const value_span = self.ast.getSpan(expr.expr);
    var alias: ?usize = null;

    if (expr.alias) |tk| {
        const value_instr = self.irb.getInstr(value.instr);
        if (value_instr == .identifier) self.warn(
            .match_useless_alias,
            self.ast.getSpan(tk),
        );

        self.scope.open(self.alloc, null, .{});
        alias = try self.declareVariable(
            self.internToken(tk),
            value.type,
            .{},
            self.ast.getSpan(tk),
        );
    }
    defer {
        if (expr.alias != null) _ = self.scope.close();
    }

    return switch (expr.body) {
        .value => |v| self.matchValue(v, value, value_span, expr.kw, expect, ctx),
        .type => |t| return self.matchType(t, value, value_span, expr.kw, alias, expect, ctx),
    };
}

pub fn matchValue(
    self: *Self,
    expr: Ast.Match.ValueMatch,
    value: InstrInfos,
    value_span: Span,
    kw: Ast.TokenIndex,
    expect: ExprResKind,
    ctx: *Context,
) Result {
    const kind: Instr.Match.Kind, var matcher = ana: switch (value.type.*) {
        .bool => {
            var matcher = matchers.Bool.init();
            break :ana .{ .bool, matcher.matcher() };
        },
        .@"enum" => |t| {
            var matcher = matchers.Enum.init(t.proto(self.alloc));
            break :ana .{ .@"enum", matcher.matcher() };
        },
        .float => {
            var matcher = matchers.Num(f64).init();
            break :ana .{ .float, matcher.matcher() };
        },
        .int => {
            var matcher = matchers.Num(i64).init();
            break :ana .{ .int, matcher.matcher() };
        },
        .str => {
            var matcher = matchers.String.init();
            break :ana .{ .string, matcher.matcher() };
        },
        .@"union" => |t| {
            var matcher = matchers.Enum.init(t.proto(self.alloc));
            break :ana .{ .@"union", matcher.matcher() };
        },
        .inline_union => return self.err(
            .{ .match_regular_on_union = .{ .found = self.typeName(value.type) } },
            value_span,
        ),
        else => |t| {
            // TODO: Error
            std.log.debug("Found: {any}", .{t});
            @panic("Match on that type is not implemented yet");
        },
    };
    const res = try self.matchValueArms(&matcher, value.type, expr, kw, expect, ctx);

    return .{
        .type = res.ty,
        .instr = self.irb.addInstr(
            .{ .match = .{
                .expr = value.instr,
                .arms = res.arms,
                .wildcard = res.wildcard,
                .is_expr = expect.expects(),
                .kind = kind,
            } },
            self.ast.getSpan(kw).start,
        ),
    };
}

fn matchValueArms(
    self: *Self,
    matcher: *Matcher,
    ty: *const Type,
    expr: Ast.Match.ValueMatch,
    kw: Ast.TokenIndex,
    expect: ExprResKind,
    ctx: *Context,
) Error!Matcher.MatchArms {
    var types: Set(*const Type) = .empty;
    defer types.deinit(self.alloc);

    const len = expr.arms.len + @intFromBool(expr.wildcard != null);
    var arms_instr = ArrayList(Instr.Match.Arm).initCapacity(self.alloc, len) catch oom();

    var arms_return = ArrayList(bool).initCapacity(self.alloc, len) catch oom();
    defer arms_return.deinit(self.alloc);

    const assigne_ty = ctx.setAndGetPrevious(.decl_type, ty);
    defer ctx.decl_type = assigne_ty;

    for (expr.arms) |*arm| {
        var arm_res, var body_res = try matcher.arm(self, arm, expect, ctx);

        _ = try self.performTypeCoercion(ty, &arm_res, false, self.ast.getSpan(arm.expr));
        if (assigne_ty) |decl_ty| {
            _ = try self.performTypeCoercion(decl_ty, &body_res, false, self.ast.getSpan(arm.body));
        }

        types.add(self.alloc, body_res.type) catch oom();
        arms_return.appendAssumeCapacity(!body_res.type.is(.void));
        arms_instr.appendAssumeCapacity(.{ .expr = arm_res.instr, .body = body_res.instr });
    }

    const wildcard = try self.matchWildcard(matcher, expr.wildcard, &types, &arms_return, expect, ctx);
    const return_ty = self.mergeTypes(types.keys());

    try matcher.validate(self, self.ast.getSpan(kw));
    try self.validateArmReturns(arms_return.items, expect, self.ast.getSpan(kw));

    return .{
        .ty = return_ty,
        .arms = arms_instr.toOwnedSlice(self.alloc) catch oom(),
        .wildcard = wildcard,
    };
}

fn matchType(
    self: *Self,
    expr: Ast.Match.TypeMatch,
    value: InstrInfos,
    value_span: Span,
    kw: Ast.TokenIndex,
    alias: ?usize,
    expect: ExprResKind,
    ctx: *Context,
) Result {
    if (!value.type.is(.inline_union)) return self.err(
        .{ .match_is_non_union = .{ .found = self.typeName(value.type) } },
        value_span,
    );

    const union_ty: Type.InlineUnion = value.type.as(.inline_union).?;
    var matcher: matchers.Union = .init(self, union_ty, alias, ctx.in_trap, value, value_span, kw);
    defer matcher.terminate();

    var types: Set(*const Type) = .empty;
    const len = expr.arms.len + @intFromBool(expr.wildcard != null);
    var arms = ArrayList(Instr.MatchType.Arm).initCapacity(self.alloc, len) catch oom();

    var arms_return = ArrayList(bool).initCapacity(self.alloc, len) catch oom();
    defer arms_return.deinit(self.alloc);

    for (expr.arms) |arm| {
        const arm_type, var body_res = try matcher.arm(self, arm, expect, ctx);

        if (ctx.decl_type) |t| {
            _ = try self.performTypeCoercion(t, &body_res, false, self.ast.getSpan(arm));
        }

        arms.appendAssumeCapacity(.{
            .type_id = self.ti.typeId(arm_type),
            .body = body_res.instr,
            .kind = switch (arm_type.*) {
                .int => .int,
                .float => .float,
                .bool => .bool,
                .str => .str,
                else => .obj,
            },
        });
        types.add(self.alloc, body_res.type) catch oom();
        arms_return.appendAssumeCapacity(!body_res.type.is(.void));
    }

    const wildcard = try self.matchWildcard(&matcher, expr.wildcard, &types, &arms_return, expect, ctx);
    try self.validateArmReturns(arms_return.items, expect, self.ast.getSpan(kw));

    try matcher.validate(self, self.ast.getSpan(kw));

    return .{
        .type = self.mergeTypes(types.keys()),
        .instr = self.irb.addInstr(
            .{ .match_type = .{
                .expr = value.instr,
                .arms = arms.toOwnedSlice(self.alloc) catch oom(),
                .wildcard = wildcard,
                .is_expr = expect.expects(),
            } },
            self.ast.getSpan(kw).start,
        ),
    };
}

fn matchWildcard(
    self: *Self,
    matcher: anytype,
    wildcard: ?Ast.Match.Wildcard,
    types: *Set(*const Type),
    returns: *ArrayList(bool),
    expect: ExprResKind,
    ctx: *Context,
) Error!?InstrIndex {
    if (@typeInfo(@TypeOf(matcher)) != .pointer) {
        @compileError("matcher must be a pointer");
    }
    if (!@hasDecl(@TypeOf(matcher.*), "wildcard")) {
        @compileError("matcher must have 'wildcard' function");
    }

    const wild_expr = wildcard orelse return null;

    if (returns.items.len == 0) self.warn(
        .match_useless,
        self.ast.getSpan(wild_expr),
    );

    const res = try matcher.wildcard(self, wild_expr, expect, ctx);
    types.add(self.alloc, res.type) catch oom();
    returns.appendAssumeCapacity(!res.type.is(.void));
    return res.instr;
}

fn validateArmReturns(self: *Self, returns: []const bool, expect: ExprResKind, span: Span) Error!void {
    if (!expect.expects()) return;

    var prev_ret = false;

    for (returns, 0..) |ret, i| {
        if (i == 0) {
            prev_ret = ret;
            continue;
        }

        if (prev_ret != ret) {
            return self.err(.match_all_arms_dont_return, span);
        }
    }
}

const Pattern = struct {
    bindings: []const struct { name: InternerIdx, type: *const Type },
};

fn pattern(self: *Self, pat: Ast.Pattern, ctx: *Context) Result {
    switch (pat) {
        .value => |v| {
            const value_res = try self.analyzeExpr(v.expr, .value, ctx);
            if (v.alias) |alias| {
                const binding = self.internToken(alias);
                _ = try self.forwardDeclareVariable(binding, value_res.type, self.ast.getSpan(alias));
            }

            return value_res;
        },
        .nullable => |v| {
            return self.nullablePattern(v, ctx);
        },
    }
}

fn nullablePattern(self: *Self, pat: Ast.Pattern.Nullable, ctx: *Context) Result {
    const span = self.ast.getSpan(pat.expr);
    const expr_ty = try self.analyzeExpr(pat.expr, .value, ctx);

    const ty = expr_ty.type.as(.optional) orelse return self.err(
        .{ .pat_null_non_optional = .{ .found = self.typeName(expr_ty.type) } },
        span,
    );

    // TODO: be sure that it's in the correct scope
    const binding = self.internToken(pat.binding);
    _ = try self.forwardDeclareVariable(binding, ty, self.ast.getSpan(pat.binding));

    return .{
        .type = self.ti.cache.bool,
        .instr = self.irb.addInstr(.{ .pat_nullable = expr_ty.instr }, span.start),
    };
}

pub fn range(self: *Self, expr: Ast.Range, ctx: *Context) Result {
    const start_instr, const start_comptime = try self.rangeBound(expr.start, expr.token, ctx);
    const end_instr, const end_comptime = try self.rangeBound(expr.end, expr.token, ctx);

    return .{
        .type = self.ti.intern(.range),
        .ti = .{ .comp_time = start_comptime and end_comptime },
        .instr = self.irb.addInstr(
            .{ .range = .{
                .start = start_instr,
                .end = end_instr,
            } },
            self.ast.getSpan(expr).start,
        ),
    };
}

fn rangeBound(self: *Self, expr: ?*Expr, token: Ast.TokenIndex, ctx: *Context) Error!struct { ?InstrIndex, bool } {
    const e = expr orelse {
        if (!ctx.in_indexing) {
            return self.err(.range_open_non_index, self.ast.getSpan(token));
        }

        return .{ null, false };
    };
    const bound = try self.analyzeExpr(e, .value, ctx);

    if (!bound.type.is(.int)) return self.err(
        .{ .range_non_int = .{ .found = self.typeName(bound.type) } },
        self.ast.getSpan(e),
    );

    return .{ bound.instr, bound.ti.comp_time };
}

fn returnExpr(self: *Self, expr: *const Ast.Return, ctx: *Context) Result {
    const span = self.ast.getSpan(expr);
    const fn_type = ctx.fn_type orelse return self.err(.return_outside_fn, span);
    const ty = fn_type.function.return_type;

    ctx.decl_type = ty;
    defer ctx.decl_type = null;

    const exp = expr.expr orelse return .{
        .type = self.ti.getCached(.void),
        .cf = .@"return",
        .instr = self.irb.addInstr(.{ .@"return" = .{ .value = null } }, span.start),
    };

    var value_res = try self.analyzeExpr(exp, .value, ctx);

    // We can't return an error with 'return' unless we're defining a method on the error's enum
    check: {
        if (!value_res.type.isErr()) break :check;
        if (ctx.self_type) |self_type| if (self_type == value_res.type) break :check;

        return self.err(
            .{ .error_with_return = .{ .found = self.typeName(value_res.type) } },
            span,
        );
    }

    if (ty != value_res.type) {
        const err_span = if (expr.expr) |e| self.ast.getSpan(e) else span;
        value_res.type = try self.performTypeCoercion(ty, &value_res, true, err_span);
    }

    return .{
        .type = value_res.type,
        .cf = .@"return",
        .instr = self.irb.addInstr(.{ .@"return" = .{ .value = value_res.instr } }, span.start),
    };
}

fn structLiteral(self: *Self, expr: *const Ast.StructLiteral, ctx: *Context) Result {
    const span = self.ast.getSpan(expr.structure);
    const struct_res = switch (expr.structure) {
        .dot => try self.loadSymbolFromDot(span, ctx),
        .expr => |struct_expr| self.analyzeExpr(struct_expr, .symbol, ctx) catch |e| switch (e) {
            error.NotSymbol => return self.err(.non_struct_struct_literal, span),
            else => return e,
        },
    };

    const struct_type = struct_res.type.as(.structure) orelse {
        return self.err(.non_struct_struct_literal, span);
    };

    var proto = struct_type.proto(self.alloc);
    defer proto.deinit(self.alloc);

    var values = self.alloc.alloc(Instr.Arg, struct_type.fields.count()) catch oom();

    for (struct_type.fields.values(), 0..) |f, i| {
        if (f.default) |def| {
            // TODO: module could be different from the one defining the structure
            values[i] = .{ .default = .{
                .constant = def,
                .module = self.getExtModOrCurrent(struct_res.ti.ext_mod),
            } };
        }
    }

    var comp_time = true;

    for (expr.fields) |*fv| {
        const field_span = self.ast.getSpan(fv.name);
        const field_name = self.internToken(fv.name);

        const f = struct_type.fields.get(field_name) orelse return self.err(
            .{ .unknown_struct_field = .{ .name = self.ast.toSource(fv.name) } },
            field_span,
        );
        const field_index = struct_type.fields.getIndex(field_name).?;

        const gop = proto.getOrPutAssumeCapacity(field_name);
        if (gop.value_ptr.done) {
            return self.err(.{ .duplicate_field = .{ .name = self.interner.getKey(field_name).? } }, field_span);
        }
        gop.value_ptr.done = true;

        const prev_decl = ctx.decl_type;
        defer ctx.decl_type = prev_decl;
        self.maybeDeclExtSymAndSetDeclType(f.type, struct_res.ti.ext_mod, ctx);

        var res: InstrInfos = if (fv.value) |value|
            try self.analyzeExpr(value, .value, ctx)
        else b: {
            // Syntax: { x } instead of { x = x }
            const res = try self.expectVariableIdentifier(fv.name);
            break :b .{
                .type = res.variable.type,
                .ti = .{ .heap = res.variable.type.isHeap(), .comp_time = false },
                .instr = res.instr,
            };
        };

        const value_span = if (fv.value) |val| self.ast.getSpan(val) else field_span;
        _ = try self.performTypeCoercion(f.type, &res, false, value_span);
        comp_time = comp_time and res.ti.comp_time;

        values[field_index] = .{ .instr = res.instr };
    }

    // Check for non-completed prototype
    const err_count = self.errs.items.len;

    for (proto.keys(), proto.values()) |k, v| {
        if (v.done or v.default != null) continue;
        self.err(.{ .missing_field_struct_literal = .{ .name = self.interner.getKey(k).? } }, span) catch {};
    }

    if (self.errs.items.len > err_count) return error.Err;

    const instr = if (struct_type.lang == .zig)
        try self.callInitOnNativeStruct(&struct_type, values, struct_res.ti.ext_mod, span)
    else if (comp_time)
        self.structLitConstant(
            struct_res.instr,
            values,
            struct_type.lang,
            span.start,
        )
    else
        self.irb.addInstr(
            .{ .struct_literal = .{
                .structure = self.irb.data(struct_res.instr).load_symbol,
                .values = values,
                .lang = struct_type.lang,
            } },
            span.start,
        );

    return .{
        .type = struct_res.type,
        .ti = .{ .comp_time = comp_time, .ext_mod = struct_res.ti.ext_mod },
        .instr = instr,
    };
}

fn structLitConstant(self: *Self, struct_instr: InstrIndex, instrs: []const Instr.Arg, lang: type_mod.Language, offset: usize) InstrIndex {
    var vals = ArrayList(ConstIdx).initCapacity(self.alloc, instrs.len) catch oom();
    for (instrs) |instr| {
        switch (instr) {
            .instr => |i| vals.appendAssumeCapacity(self.irb.getConstantIdx(i)),
            .default => |def| vals.appendAssumeCapacity(def.constant),
        }
    }

    const parent = self.irb.getInstr(struct_instr).load_symbol;

    return self.irb.addInstr(
        .{ .constant = .{
            .index = self.state.addConstant(self.alloc, .{ .struct_lit = .{
                .symbol = .{ .symbol = parent.symbol, .module = parent.module },
                .values = vals.toOwnedSlice(self.alloc) catch oom(),
                .lang = lang,
            } }),
        } },
        offset,
    );
}

/// This function extract the inner type (?T -> T) and declares it as an extern symbol if it
/// comes from another module. If so, also set `decl_type` in `ctx` to this type
fn maybeDeclExtSymAndSetDeclType(self: *Self, ty: *const Type, mod: ?ModIndex, ctx: *Context) void {
    // We use the inner type to bypass potential optional types and so on
    const inner_type = extractDeclType(ty);
    ctx.decl_type = inner_type;

    // If the function comes from another module, all of its symbols must be redeclared
    // in this scope to allow implicit selector syntax
    if (mod == null) return;
    const ext_sym = self.state.symbol_table.get(inner_type) orelse return;
    const sym_name = self.interner.intern(self.typeName(inner_type));
    self.scope.declareExternSymbol(self.alloc, sym_name, ext_sym);
}

fn callInitOnNativeStruct(
    self: *Self,
    ty: *const Type.Structure,
    args: []const Instr.Arg,
    mod: ?ModIndex,
    span: Span,
) Error!InstrIndex {
    const init_fn = ty.functions.get(self.cached_names.init) orelse return self.err(
        .{ .cant_build_native_struct = .{ .name = self.ast.toSource(span) } },
        span,
    );
    const callee = self.irb.addInstr(
        .{ .load_symbol = .{
            .symbol = @intCast(init_fn.index),
            .module = self.getExtModOrCurrent(mod),
            .lang = .zig,
        } },
        span.start,
    );

    return self.irb.addInstr(
        .{ .call = .{
            .callee = callee,
            .args = args,
            .module = self.getExtModOrCurrent(null),
            .kind = .zig,
        } },
        span.start,
    );
}

fn getExtModOrCurrent(self: *const Self, other: ?ModIndex) ModIndex {
    const ext = other orelse return self.mod_index;
    return if (ext != self.mod_index) ext else self.mod_index;
}

fn ternary(self: *Self, expr: *const Ast.Ternary, ctx: *Context) Result {
    const condition = try self.analyzeExpr(expr.condition, .value, ctx);

    if (!condition.type.is(.bool)) return self.err(
        .{ .ternary_cond_non_bool = .{ .found = self.typeName(condition.type) } },
        self.ast.getSpan(expr.condition),
    );

    const then = try self.analyzeExpr(expr.then, .value, ctx);
    const @"else" = try self.analyzeExpr(expr.@"else", .value, ctx);

    return .{
        .type = self.mergeTypes(&.{ then.type, @"else".type }),
        .instr = self.irb.addInstr(
            .{ .@"if" = .{ .cond = condition.instr, .then = then.instr, .@"else" = @"else".instr } },
            self.ast.getSpan(expr).start,
        ),
    };
}

fn trap(self: *Self, expr: Ast.Trap, expect: ExprResKind, ctx: *Context) Result {
    // We use `maybe` to produce a more explicit error if this is not an error union
    const lhs = try self.analyzeExpr(expr.lhs, .maybe, ctx);
    const err_type = lhs.type.as(.error_union) orelse return self.err(
        .{ .trap_on_non_error = .{ .found = self.typeName(lhs.type) } },
        self.ast.getSpan(expr.lhs),
    );

    const prev_in_trap = ctx.setAndGetPrevious(.in_trap, true);
    defer ctx.in_trap = prev_in_trap;

    const rhs, const is_match = switch (expr.rhs) {
        .match => |m| .{ try self.trapMatch(m, err_type, expect, ctx), true },
        .binding => |b| .{ try self.trapIdent(b, err_type, expect, ctx), false },
    };

    return .{
        .type = rhs.type,
        .cf = rhs.cf,
        .instr = self.irb.addInstr(
            .{ .trap = .{
                .lhs = lhs.instr,
                .rhs = rhs.instr,
                .kind = if (!is_match)
                    .expr
                else if (expr.rhs.match.match.body == .value)
                    .match
                else
                    .match_is,
            } },
            self.ast.getSpan(expr).start,
        ),
    };
}

fn trapIdent(self: *Self, binding: Ast.Trap.Binding, err_type: Type.ErrorUnion, expect: ExprResKind, ctx: *Context) Result {
    if (binding.token) |token| {
        const err_name = self.internToken(token);
        const binding_span = self.ast.getSpan(token);
        _ = try self.forwardDeclareVariable(err_name, err_type.err, binding_span);
    }
    return self.analyzeExpr(binding.body, expect, ctx);
}

fn trapMatch(self: *Self, expr: *Expr, err_type: Type.ErrorUnion, expect: ExprResKind, ctx: *Context) Result {
    const match_expr = expr.match.expr;

    if (match_expr.* != .identifier) {
        return self.err(.trap_match_not_ident, self.ast.getSpan(match_expr));
    }

    const err_name = self.internToken(match_expr.identifier);
    const binding_span = self.ast.getSpan(match_expr.identifier);

    // If it's a `trap match`, we open another scope to discard the error at the end
    self.scope.open(self.alloc, null, .{ .exp_val = true });
    defer _ = self.scope.close();

    _ = try self.declareVariable(err_name, err_type.err, .{}, binding_span);
    return self.analyzeExpr(expr, expect, ctx);
}

fn unary(self: *Self, expr: *const Ast.Unary, ctx: *Context) Result {
    const span = self.ast.getSpan(expr);
    const op = self.ast.token_tags[expr.op];

    if (op == .star or op == .ampersand) {
        return self.pointer(expr.expr, op == .ampersand, span, ctx);
    } else if (op == .tilde) {
        return self.binaryNot(expr.expr, span, ctx);
    }

    const rhs = switch (expr.expr.*) {
        .int => |i| return self.intLit(i, true, ctx),
        .float => |f| return self.floatLit(f, true),
        else => try self.analyzeExpr(expr.expr, .value, ctx),
    };
    const ty = rhs.type;

    if (op == .not and !ty.is(.bool)) {
        return self.err(.{ .invalid_unary = .{ .found = self.typeName(ty) } }, span);
    }
    if (op == .minus) {
        if (!ty.isNumeric()) {
            if (self.overloadedUnary(rhs, span)) |ovreloaded| {
                return ovreloaded;
            }
            return self.err(.{ .invalid_arithmetic = .{ .found = self.typeName(ty) } }, span);
        }
    }

    const instr: InstrIndex = if (rhs.ti.comp_time)
        self.unaryConstant(rhs, span.start)
    else
        self.irb.addInstr(
            .{ .unary = .{
                .op = if (op == .not) .bang else .minus,
                .typ = if (ty.is(.int)) .int else .float,
                .instr = rhs.instr,
            } },
            span.start,
        );

    return .{
        .type = ty,
        .ti = rhs.ti,
        .instr = instr,
    };
}

fn unaryConstant(self: *Self, info: InstrInfos, offset: usize) InstrIndex {
    const cte = self.getConstant(info.instr);

    if (info.type.is(.int)) {
        return self.addConstantInstr(.{ .int = -cte.int }, offset);
    } else if (info.type.is(.bool)) {
        return self.addConstantInstr(.{ .bool = !cte.bool }, offset);
    } else {
        return self.addConstantInstr(.{ .float = -cte.float }, offset);
    }
}

fn overloadedUnary(self: *Self, rhs: InstrInfos, rhs_span: Span) ?Result {
    const struct_type = rhs.type.as(.structure) orelse return null;
    const op_fn = struct_type.functions.getPtr(self.cached_names.minus_unary) orelse return null;
    const fn_type = &op_fn.type.function;

    var args = ArrayList(Instr.Arg).initCapacity(self.alloc, 1) catch oom();
    args.appendAssumeCapacity(.{ .instr = rhs.instr });

    return .{
        .type = fn_type.return_type,
        .ti = .{ .ext_mod = rhs.ti.ext_mod },
        .instr = self.irb.addInstr(
            .{
                .call = .{
                    .callee = self.irb.addInstr(
                        .{ .load_symbol = .{ .symbol = @intCast(op_fn.index), .module = op_fn.module } },
                        rhs_span.start,
                    ),
                    .args = args.toOwnedSlice(self.alloc) catch oom(),
                    .module = self.getExtModOrCurrent(rhs.ti.ext_mod),
                    .kind = fn_type.kind,
                },
            },
            rhs_span.start,
        ),
    };
}

fn pointer(self: *Self, expr: *Expr, is_const: bool, span: Span, ctx: *Context) Result {
    const res = try self.analyzeExpr(expr, .value, ctx);

    // Values can hold functions so we check for that case
    if (res.type.is(.function)) {
        return self.err(.invalid_pointer, span);
    }

    var is_slice = false;
    switch (self.irb.data(res.instr)) {
        .identifier => {},
        .indexing => |idx| {
            if (idx.kind == .str) {
                return self.err(.invalid_pointer, span);
            }

            is_slice = idx.index_kind == .range;
        },
        .field => |f| {
            if (f.kind != .ray) {
                return self.err(.invalid_pointer, span);
            }
        },
        else => return self.err(.invalid_pointer, span),
    }

    return .{
        .type = if (is_slice)
            self.ti.intern(.{ .slice = .{ .child = switch (res.type.*) {
                inline .array, .slice, .c_array => |t| t.child,
                else => unreachable,
            }, .is_const = is_const } })
        else
            self.ti.intern(.{ .pointer = .{ .child = res.type, .is_const = is_const } }),
        .ti = res.ti,
        .instr = self.irb.addInstr(.{ .pointer = res.instr }, span.start),
    };
}

fn binaryNot(self: *Self, expr: *Expr, span: Span, ctx: *Context) Result {
    const rhs = try switch (expr.*) {
        .int => |i| self.intLit(i, false, ctx),
        else => self.analyzeExpr(expr, .value, ctx),
    };

    if (!rhs.type.is(.int)) return self.err(
        .{ .invalid_binary_arithmetic = .{ .found = self.typeName(rhs.type) } },
        span,
    );

    const instr = if (rhs.ti.comp_time)
        self.addConstantInstr(.{ .int = ~self.getConstant(rhs.instr).int }, span.start)
    else
        self.irb.addInstr(
            .{ .unary = .{ .op = .tilde, .typ = .int, .instr = rhs.instr } },
            span.start,
        );

    return .{
        .type = rhs.type,
        .ti = rhs.ti,
        .instr = instr,
    };
}

fn unionConstr(self: *Self, expr: *const Ast.FnCall, info: InstrInfos, ctx: *Context) Result {
    const span = self.ast.getSpan(expr);

    if (expr.args.len > 1) return self.err(
        .{ .union_constr_expect_one_arg = .{ .got = expr.args.len } },
        span,
    );

    // Previous instruction must be a constant `union_lit`
    const tag_lit = self.state.const_interner.get(self.irb.getConstantIdx(info.instr)).union_lit;
    const tag_ty = info.type.@"union".tags.values()[tag_lit.tag_index];

    if (expr.args.len == 0) {
        if (tag_ty.is(.void)) {
            self.warn(.union_constr_useless_paren, span);
            // If there is no argument, we can return the union literal as is
            return info;
        } else {
            return self.err(.{ .union_constr_expect_one_arg = .{ .got = expr.args.len } }, span);
        }
    }

    const arg = expr.args[0];
    const arg_span = self.ast.getSpan(arg.value);

    if (arg.name != null) {
        return self.err(.union_constr_named_arg, arg_span);
    }

    const prev_decl = ctx.setAndGetPrevious(.decl_type, tag_ty);
    defer ctx.decl_type = prev_decl;

    var arg_res = try self.analyzeExpr(arg.value, .value, ctx);
    _ = try self.performTypeCoercion(tag_ty, &arg_res, false, arg_span);

    return .{
        .type = info.type,
        .instr = self.irb.addInstr(
            .{ .union_constr = .{ .tag_lit = tag_lit, .arg = arg_res.instr } },
            span.start,
        ),
    };
}

fn loadSymbolFromDot(self: *Self, span: Span, ctx: *Context) Result {
    const decl = ctx.decl_type orelse {
        return self.err(.cant_infer_implicit_selector, span);
    };
    const inner_type = extractDeclType(decl);
    const sym = self.scope.getSymbolFromType(inner_type).?;

    // TODO: protect cast
    return .{
        .type = sym.type,
        .instr = self.irb.addInstr(
            .{ .load_symbol = .{
                .symbol = @intCast(sym.index),
                .module = sym.module,
            } },
            span.start,
        ),
        .ti = .{ .ext_mod = sym.module },
    };
}

const TypeRes = struct {
    type: *const Type,
    mod: ?ModIndex = null,
};
pub fn checkAndGetTypeInfo(
    self: *Self,
    ty: ?*const Ast.Type,
    parametrics: ?*const Params.Parametrics,
    ctx: *const Context,
) Error!TypeRes {
    const t = ty orelse return .{ .type = self.ti.getCached(.void) };

    return switch (t.*) {
        .array => |arr_type| {
            const child = try self.checkAndGetType(arr_type.child, parametrics, ctx);

            if (child.is(.void)) {
                return self.err(.void_array, self.ast.getSpan(arr_type.child));
            }

            return switch (arr_type.kind) {
                .array => .{ .type = self.ti.intern(.{ .array = .{ .child = child } }) },
                .c_array => .{ .type = self.ti.intern(.{ .c_array = .{ .child = child } }) },
                .slice => .{ .type = self.ti.intern(.{ .slice = .{ .child = child, .is_const = false } }) },
                .const_slice => .{ .type = self.ti.intern(.{ .slice = .{ .child = child, .is_const = true } }) },
            };
        },
        .error_union => |err_union| {
            const ok = try self.checkAndGetType(err_union.ok, parametrics, ctx);

            if (ok.isErr()) return self.err(
                .{ .err_union_err_lhs = .{ .found = self.typeName(ok) } },
                self.ast.getSpan(err_union.ok.*),
            );

            const err_type = err: {
                var errs = ArrayList(*const Type).initCapacity(self.alloc, err_union.errs.len) catch oom();
                for (err_union.errs) |e| {
                    const err_ty = try self.checkAndGetType(&.{ .scalar = e }, parametrics, ctx);

                    if (!err_ty.isErr()) return self.err(
                        .{ .err_union_non_err_rhs = .{ .found = self.typeName(err_ty) } },
                        self.ast.getSpan(e),
                    );
                    errs.appendAssumeCapacity(err_ty);
                }

                if (err_union.errs.len > 1) {
                    break :err self.ti.intern(.{ .inline_union = .{
                        .types = errs.toOwnedSlice(self.alloc) catch oom(),
                    } });
                } else {
                    break :err errs.items[0];
                }
            };

            return .{ .type = self.ti.intern(.{ .error_union = .{
                .ok = ok,
                .err = err_type,
            } }) };
        },
        .fields => |fields| {
            // TODO: Error
            // TODO: assumes first part is a module so it's an extern symbol
            if (fields.len > 2) @panic("Nested types are not supported yet");

            const module_token = fields[0];
            const span = self.ast.getSpan(module_token);
            const module_text = self.ast.toSource(module_token);
            const module_infos = try self.expectSymbol(module_text, span, ctx);
            const module_type = module_infos.type.as(.module) orelse return self.err(
                .{ .dot_type_on_non_mod = .{ .found = self.typeName(module_infos.type) } },
                span,
            );

            // If `identifier` returned no error and it's a module, safe unwrap
            const module = self.state.modules.getFromPath(module_type).?;

            const symbol_token = fields[1];
            const symbol_name = self.internToken(symbol_token);
            const final = module.sym_infos.get(symbol_name) orelse return self.err(
                .{ .missing_symbol_in_module = .{
                    .module = module_text,
                    .symbol = self.ast.toSource(symbol_token),
                } },
                self.ast.getSpan(symbol_token),
            );
            self.scope.declareExternSymbol(self.alloc, symbol_name, final);

            return .{ .type = final.type, .mod = final.module };
        },
        .function => |func| {
            var params: AutoArrayHashMapUnmanaged(InternerIdx, Type.Function.Parameter) = .{};
            for (func.params, 0..) |p, i| {
                const res = try self.checkAndGetTypeInfo(p, parametrics, ctx);
                var buf: [100]u8 = undefined;
                const name = std.fmt.bufPrint(&buf, "@anonParam{}", .{i}) catch oom();

                params.put(self.alloc, self.interner.intern(name), .{
                    .type = res.type,
                    .default = null,
                    .captured = false,
                }) catch oom();
            }

            return .{ .type = self.ti.intern(.{ .function = .{
                .loc = null,
                .params = params,
                .return_type = try self.checkAndGetType(func.return_type, parametrics, ctx),
                .kind = .normal,
            } }) };
        },
        .optional => |opt| {
            const child = try self.checkAndGetType(opt.child, parametrics, ctx);
            return .{ .type = self.ti.intern(.{ .optional = child }) };
        },
        .parametric => |child| {
            return .{ .type = self.ti.intern(
                .{ .parametric = self.interner.intern(self.ast.toSource(child)) },
            ) };
        },
        .pointer => |p| {
            const child = try self.checkAndGetType(p.child, parametrics, ctx);
            return .{ .type = self.ti.intern(.{ .pointer = .{ .child = child, .is_const = p.is_const } }) };
        },
        .scalar => {
            const interned = self.interner.intern(self.ast.toSource(t));

            if (interned == self.cached_names.Self) {
                if (ctx.self_type) |struct_type| {
                    return .{ .type = struct_type };
                } else {
                    return self.err(.big_self_outside_decl, self.ast.getSpan(t));
                }
            }

            if (self.scope.getTypeAndModule(interned)) |res| {
                return .{ .type = res.type, .mod = res.module };
            }
            if (parametrics) |pm| if (pm.get(interned)) |res| {
                return .{ .type = res };
            };

            return self.err(
                .{ .undeclared_type = .{ .found = self.ast.toSource(t) } },
                self.ast.getSpan(t),
            );
        },
        .@"union" => |u| {
            var types = ArrayList(*const Type).initCapacity(self.alloc, u.len) catch oom();

            types.ensureTotalCapacity(self.alloc, u.len) catch oom();
            for (u) |child| {
                const child_type = try self.checkAndGetType(child, parametrics, ctx);

                // Flattens unions
                switch (child_type.*) {
                    .inline_union => |child_union| {
                        types.ensureUnusedCapacity(self.alloc, child_union.types.len) catch oom();

                        for (child_union.types) |child_ty| {
                            types.appendAssumeCapacity(child_ty);
                        }
                    },
                    else => types.appendAssumeCapacity(child_type),
                }
            }

            return .{
                .type = self.ti.intern(.{ .inline_union = .{ .types = types.toOwnedSlice(self.alloc) catch oom() } }),
            };
        },
        .self => if (ctx.self_type) |struct_type|
            .{ .type = struct_type }
        else
            self.err(.self_outside_decl, self.ast.getSpan(t)),
    };
}

pub fn checkAndGetType(
    self: *Self,
    ty: ?*const Ast.Type,
    parametrics: ?*const Params.Parametrics,
    ctx: *const Context,
) Error!*const Type {
    return (try self.checkAndGetTypeInfo(ty, parametrics, ctx)).type;
}

/// Given a slice a types, creates an union or return a scalar type if slice length is one
fn mergeTypes(self: *Self, types: []const *const Type) *const Type {
    var set = Set(*const Type).fromSlice(self.alloc, types) catch oom();

    // Void can be in union, it just means a path, branch or value didn't produce anything
    _ = set.remove(self.ti.getCached(.void));

    if (set.count() == 0) return self.ti.getCached(.void);

    const optional = set.remove(self.ti.getCached(.null));
    const ty = if (set.count() == 1) set.keys()[0] else self.ti.intern(.{ .inline_union = .{ .types = set.toOwned() } });

    return if (optional) self.ti.intern(.{ .optional = ty }) else ty;
}

/// Gets the symbol type inside of potential optional types and so on
fn extractDeclType(decl: *const Type) *const Type {
    return switch (decl.*) {
        .array => |arr| arr.child,
        .optional => |child| child,
        else => decl,
    };
}

/// Checks for `void` values, array inference, cast and function type generation
/// The goal is to see if the two types are equivalent and if so, make the transformations needed
fn performTypeCoercion(self: *Self, decl: *const Type, value_info: *InstrInfos, decl_explicit_void: bool, span: Span) Error!*const Type {
    if (value_info.cf == .@"return") return decl;

    const value = value_info.type;

    return self.checkTypeCoercion(decl, value_info, decl_explicit_void, span) catch |e| switch (e) {
        error.TypeMismatch => self.err(
            .{ .type_mismatch = .{ .expect = self.typeName(decl), .found = self.typeName(value) } },
            span,
        ),
        error.NotInUnion => self.err(
            .{ .type_not_in_union = .{ .expect = self.typeName(decl), .found = self.typeName(value) } },
            span,
        ),
        error.ErrorNotInUnion => self.err(
            .{ .error_not_in_union = .{ .found = self.typeName(value), .expect = self.typeName(decl.error_union.err) } },
            span,
        ),
        error.CantInferArrayType => self.err(.cant_infer_array_type, span),
        error.NotPackable => self.err(
            .{ .type_not_packable = .{ .name = self.typeName(value) } },
            span,
        ),
    };
}

const CoerceError = error{
    TypeMismatch,
    NotInUnion,
    ErrorNotInUnion,
    CantInferArrayType,
    NotPackable,
};
fn checkTypeCoercion(self: *Self, decl: *const Type, value_info: *InstrInfos, decl_explicit_void: bool, span: Span) CoerceError!*const Type {
    const value = value_info.type;

    if (decl == value) return decl;
    if (decl.is(.any)) return decl;

    if (decl.is(.float) and value.is(.int)) {
        value_info.instr = self.castIntToFloat(value_info.*);
        return self.ti.getCached(.float);
    }

    if (decl.as(.pointer)) |decl_ptr| {
        if (value.as(.pointer)) |val_ptr| {
            // Coerce &T -> *T
            if (decl_ptr.child == val_ptr.child and decl_ptr.is_const) {
                return decl;
            }
        }
    }

    slice: {
        const decl_slc = decl.as(.slice) orelse break :slice;

        if (value.as(.slice)) |val_slc| {
            // Coerce [*]T -> [&]T
            if (decl_slc.child != val_slc.child) break :slice;
            return decl;
        }

        if (value.as(.array)) |val_arr| {
            // Coerce []T -> [*]T, []T -> [&]T
            if (decl_slc.child != val_arr.child) break :slice;
            value_info.instr = self.irb.addInstr(.{ .arr_to_slice = value_info.instr }, span.start);
            return decl;
        }
    }

    if (decl.is(.rawptr)) {
        if (value.is(.null)) {
            value_info.instr = self.addConstantInstr(.{ .raw_ptr = 0 }, span.start);
        }

        return decl;
    }

    check: {
        if (decl.is(.error_union)) {
            return self.performErrorCoercion(decl, value_info, span);
        }
        // Inline union
        else if (decl.is(.inline_union)) {
            return self.checkUnionType(decl, value, value_info, span);
        }
        // Optional
        else if (decl.is(.optional)) {
            if (value.is(.null)) return decl;

            var new_info = value_info;
            if (value.as(.optional)) |opt| new_info.type = opt;

            _ = try self.checkTypeCoercion(decl.optional, new_info, decl_explicit_void, span);
            return decl;
        }
        // Array
        else if (value.is(.array)) {
            return self.checkArrayType(decl, value, value_info, span);
        }
        // Function
        else if (value.is(.function)) {
            return self.checkFunctionEq(decl, value, false);
        }
        // Trait object
        else if (decl.as(.trait)) |*t| {
            return self.checkTraitObj(decl, t, value_info) orelse break :check;
        }

        // We check after the other because above checks need the information about a potential void declaration
        if (decl.is(.void)) {
            // If a void in declaration is an explicit expected type, we can't allow any value
            // Used for example when a function doesn't declare any return type
            if (decl_explicit_void and !value.is(.void)) break :check;
            return value;
        }
    }

    return error.TypeMismatch;
}

fn performErrorCoercion(self: *Self, decl: *const Type, value_info: *InstrInfos, span: Span) CoerceError!*const Type {
    const value = value_info.type;

    const error_union = decl.error_union;

    if (value.isErr()) {
        switch (error_union.err.*) {
            .inline_union => |u| {
                for (u.types) |union_err| {
                    if (union_err == value) return decl;
                }
            },
            else => |*t| if (t == value) return decl,
        }

        return error.ErrorNotInUnion;
    } else {
        return self.checkTypeCoercion(error_union.ok, value_info, false, span);
    }
}

/// Checks if two different pointers to function type are equal, due to anonymus ones
/// Or user function redifinition in trait implementation, as function hash is based on location
/// `allow_new_default` allow the `value` function to define other values for default parameters
/// it is useful to allow user to define new default
/// Assumes that types are functions
fn checkFunctionEq(self: *Self, decl: *const Type, value: *const Type, allow_new_default: bool) CoerceError!*const Type {
    // Functions function's return types like: 'fn add() -> fn(int) -> int' don't have a declaration
    // There is also the case when assigning to a variable and infering type like: var bound = foo.method
    // Here, we want `bound` to be an anonymus function, it loses all declaration infos because it's a runtime value
    // TODO: put outside to centralize all the void decl -> infer from value mechanism
    if (decl.is(.void)) return if (value.function.loc != null)
        self.ti.intern(.{ .function = value.function.toAnon(self.alloc) })
    else
        value;

    const f1 = decl.function;
    const f2 = value.function;

    check: {
        // We check if both are method or non-method
        const is_method = met: {
            if (f1.kind == .method) {
                if (f2.kind == .method) break :met true;
                break :check;
            }
            if (f2.kind == .method) {
                if (f1.kind == .method) break :met true;
                break :check;
            }
            break :met false;
        };

        // In case of method, we skip the comparison of `self` as it can be different
        // across trait implementations
        const offset = @intFromBool(is_method);
        const params1 = f1.params.values()[offset..];
        const params2 = f2.params.values()[offset..];

        if (params1.len != params2.len) break :check;
        if (f1.return_type != f2.return_type) break :check;

        for (params1, params2) |p1, p2| {
            if (p1.type != p2.type) break :check;
            // If declaration has a default, implementation has too
            if (p1.default != null and p2.default == null) break :check;
            // If declaration hasn't a default, only when flag is true we allow one
            if (p1.default == null and p2.default != null and !allow_new_default) break :check;

            if (allow_new_default) continue;
            const p1_def = p1.default orelse continue;
            const p2_def = p2.default orelse continue;
            if (p1_def.toInt() != p2_def.toInt()) break :check;
        }

        // We return value in case of default values aren't the same
        return value;
    }

    return error.TypeMismatch;
}

/// Checks if two different types (with at least one of them being an unoion) fits in one or the other
/// Assumes `decl` is an union
fn checkUnionType(
    self: *Self,
    decl: *const Type,
    value: *const Type,
    value_info: *InstrInfos,
    span: Span,
) CoerceError!*const Type {
    // Only declaration is an union
    if (!value.is(.inline_union)) {
        for (decl.inline_union.types) |ty| {
            if (ty == value) return decl;

            _ = self.checkTypeCoercion(ty, value_info, false, span) catch continue;
            return decl;
        }
    }
    // Both are unions
    else if (decl.inline_union.containsSubset(&value.inline_union)) {
        return decl;
    }

    return error.NotInUnion;
}

/// Try to infer array value type from variable's declared type
/// Assumes `value` is an array
fn checkArrayType(
    self: *Self,
    decl: *const Type,
    value: *const Type,
    value_info: *InstrInfos,
    span: Span,
) CoerceError!*const Type {
    const depth_value, const child_value = value.array.depthAndChild();

    check: {
        if (decl.is(.void)) {
            // Empty array like: []
            if (child_value.is(.void)) {
                // No type declared and empty array like: var a = [], else infer from declaration
                return error.CantInferArrayType;
            }
        }
        // C array
        else if (decl.as(.c_array)) |t| {
            // Coerce []T to [c]T if T is packable
            if (!isPackable(t.child)) {
                return error.NotPackable;
            }

            value_info.instr = self.irb.addInstr(
                .{ .c_array = .{ .value = value_info.instr, .elem_type = self.rayTypeToFfi(t.child) } },
                span.start,
            );
            return decl;
        }
        // Other
        else {
            if (!decl.is(.array)) break :check;
            const depth_decl, const child_decl = decl.array.depthAndChild();

            const current_decl = if (child_decl.is(.optional)) child_decl.optional else child_decl;

            if (depth_value != depth_decl) break :check;

            if (!child_value.is(.void)) {
                // Additional check for cases like: var a: [](int|float) = [1, 2, 3]
                if (current_decl.as(.inline_union)) |*u| {
                    return if (self.checkArrayOfUnion(u, value)) decl else error.TypeMismatch;
                }
                if (child_value != current_decl) break :check;
            }

            return decl;
        }

        return value;
    }

    return error.TypeMismatch;
}

fn isPackable(ty: *const Type) bool {
    return switch (ty.*) {
        .int, .float, .bool, .u8, .uint, .rawptr, .c_array, .pointer => true,
        .structure => |*s| s.lang == .c,
        else => false,
    };
}

fn checkArrayOfUnion(self: *Self, decl: *const Type.InlineUnion, value: *const Type) bool {
    for (decl.types) |ty| {
        if (self.ti.intern(.{ .array = .{ .child = ty } }) == value) return true;
    }
    return false;
}

/// Checks if we must create a trait object, if not return instruction
fn checkTraitObj(self: *Self, decl: *const Type, trait: *const Type.Trait, value_info: *InstrInfos) ?*const Type {
    const value = value_info.type;

    if (value.is(.inline_union)) {
        // Should be implemented as a switch on type_id with instruction emitted for
        // each branch with vtable index, acting like an if statement
        @panic("Inline union trait object coercion not yet implemented");
    }

    if (value.getTraitImpl(trait.loc.name)) |*t| {
        value_info.instr = self.irb.addInstr(
            .{ .trait_obj = .{
                .variable = value_info.instr,
                .vtable_index = t.vtable_index,
            } },
            self.irb.instrOffset(value_info.instr),
        );
        value_info.ti.comp_time = false;

        return t.trait;
    }

    if (self.hasCompilerTrait(trait.loc.name, value)) {
        return decl;
    }

    return null;
}

fn hasCompilerTrait(self: *Self, trait_name: InternerIdx, value_type: *const Type) bool {
    switch (value_type.*) {
        .@"enum" => inline for (&.{self.cached_names.IsEnum}) |compiler_trait| {
            if (compiler_trait == trait_name) return true;
        },
        else => {},
    }

    return false;
}

pub fn typeName(self: *const Self, ty: *const Type) []const u8 {
    return ty.toString(self.alloc, self.interner, self.mod_name, true);
}

fn declareVariable(self: *Self, name: InternerIdx, ty: *const Type, conf: LexScope.VarConf, span: Span) Error!usize {
    return self.scope.declareVar(self.alloc, name, ty, self.mod_index, conf) catch |e| self.handleVarDeclErr(name, false, e, span);
}

fn declareParam(self: *Self, name: InternerIdx, ty: *const Type, conf: LexScope.VarConf, span: Span) Error!usize {
    return self.scope.declareVar(self.alloc, name, ty, self.mod_index, conf) catch |e| self.handleVarDeclErr(name, true, e, span);
}

fn handleVarDeclErr(self: *Self, name: InternerIdx, is_param: bool, e: LexScope.Error, span: Span) Error {
    return switch (e) {
        error.TooManyLocals => self.err(.too_many_locals, span),
        error.AlreadyDeclared => switch (is_param) {
            true => self.err(
                .{ .already_declared_param = .{ .name = self.interner.getKey(name).? } },
                span,
            ),
            false => self.err(
                .{ .already_declared = .{ .name = self.interner.getKey(name).? } },
                span,
            ),
        },
    };
}

fn forwardDeclareVariable(self: *Self, name: InternerIdx, ty: *const Type, span: Span) Error!void {
    return self.scope.declareVarInFutureScope(self.alloc, name, ty) catch self.err(.too_many_locals, span);
}

fn openContainer(self: *Self, name: Ast.TokenIndex) Error!void {
    self.scope.open(self.alloc, null, .{ .barrier = true });
    self.containers.append(self.alloc, self.ast.toSource(name));
}

fn closeContainer(self: *Self) void {
    _ = self.scope.close();
    _ = self.containers.pop();
}

/// Tries to fetch a constant value from either a `constant` instruction or a compile time literal bound to an identifier
pub fn tryGetConstant(self: *Self, index: ir.Index) ?Instr.Data {
    return switch (self.irb.getInstr(index)) {
        .constant => self.irb.getConstant(index),
        .identifier => |i| {
            const scope = switch (i.scope) {
                .local => self.scope.current,
                .global => &self.scope.scopes.items[0],
                .builtin => unreachable,
            };
            const ident = scope.variables.values()[i.index];

            std.log.debug("Comptime: {}", .{ident.comp_time});

            @panic("TODO");
        },
        else => null,
    };
}

pub fn addConstantInstr(self: *Self, constant: Constant, offset: usize) InstrIndex {
    return self.irb.addInstr(
        .{ .constant = .{ .index = self.state.addConstant(self.alloc, constant) } },
        offset,
    );
}

pub fn addConstant(self: *Self, constant: Constant) ConstIdx {
    return self.state.addConstant(self.alloc, constant);
}

pub fn getConstant(self: *const Self, instr: InstrIndex) Constant {
    return self.state.getConstant(self.irb.getConstantIdx(instr));
}

fn declareSymbol(self: *Self, name: InternerIdx, ty: *const Type, is_c: bool, span: Span) Error!usize {
    return self.scope.declareSymbol(self.alloc, name, self.mod_index, ty, if (is_c) .c else .ray) catch self.err(
        .{ .already_declared = .{ .name = self.interner.getKey(name).? } },
        span,
    );
}

fn internToken(self: *Self, token: usize) InternerIdx {
    return self.interner.intern(self.ast.toSource(token));
}
