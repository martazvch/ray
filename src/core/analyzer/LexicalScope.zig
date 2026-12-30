const std = @import("std");
const Allocator = std.mem.Allocator;
const ArrayList = std.ArrayList;
const AutoArrayHashMapUnmanaged = std.AutoArrayHashMapUnmanaged;
const AutoHashMapUnmanaged = std.AutoHashMapUnmanaged;

const Type = @import("types.zig").Type;
const Language = @import("types.zig").Language;
const InstrIndex = @import("ir.zig").Index;
const Span = @import("../parser/Lexer.zig").Span;
const Ast = @import("../parser/Ast.zig");
const State = @import("../pipeline/State.zig");
const ModIndex = @import("../pipeline/ModuleManager.zig").Index;

const misc = @import("misc");
const InternerIdx = misc.Interner.Index;
const RevIterator = misc.RevIterator;
const oom = misc.oom;

const Self = @This();

pub const Variable = struct {
    name: InternerIdx,
    type: *const Type,
    kind: Kind,
    initialized: bool,
    used: bool = false,
    index: Index,
    captured: bool,
    constant: bool,
    comp_time: bool,
    /// If type is an external symbol, keep track of module index
    sym_ext_mod: ?ModIndex,

    pub const Index = usize;
    pub const Kind = union(enum) {
        local,
        /// Globals might be imported from another module
        global: struct { module: ModIndex },
    };
};

pub const Break = *const Type;
pub const Symbol = struct {
    /// Used for transpiling
    name: InternerIdx,
    type: *const Type,
    index: usize,
    module: ModIndex,
    lang: Language = .ray,
};

pub const Error = error{ TooManyLocals, AlreadyDeclared };
pub const VariableMap = AutoArrayHashMapUnmanaged(InternerIdx, Variable);
pub const SymbolMap = AutoHashMapUnmanaged(InternerIdx, Symbol);
pub const SymbolTypeMap = AutoHashMapUnmanaged(*const Type, Symbol);

pub const ParapolyMap = AutoHashMapUnmanaged(InternerIdx, ParapolySym);
pub const ParapolySym = struct {
    /// Symbol's token name in source code
    name: Ast.TokenIndex,
    /// Function's body AST nodes
    ast: Ast.Block,
    /// Declared symbol (with parametric types)
    decl: *const Type,
    /// Module
    module: ModIndex,
    /// Default values
    defaults: []const InternerIdx,
    /// Cached specialized
    cached: Cached = .empty,

    pub const Declared = struct {
        /// Symbol index
        index: usize,
        /// Module index
        module: ModIndex,
        /// Type
        type: *const Type,
    };
    /// Key is the sum of all the specialized types' hash
    pub const Cached = AutoHashMapUnmanaged(usize, Declared);
};

scopes: ArrayList(Scope),
current: *Scope,
builtins: AutoHashMapUnmanaged(InternerIdx, *const Type),
natives: SymbolMap,
native_mods: AutoHashMapUnmanaged(InternerIdx, SymbolMap),

enum_count: usize,
func_count: usize,
cfunc_count: usize,
struct_count: usize,
cstruct_count: usize,
trait_count: usize,
union_count: usize,
vtable_count: usize,

// Dbg
save: bool,
saved: ArrayList(SaveSlot),
saved_syms: ArrayList(*Symbol),

pub const SaveSlot = union(enum) { tombstone, scope: Scope };

pub const empty: Self = .{
    .scopes = .empty,
    .current = undefined,
    .builtins = .empty,
    .natives = .empty,
    .native_mods = .empty,

    .enum_count = 0,
    .func_count = 0,
    .cfunc_count = 0,
    .struct_count = 0,
    .cstruct_count = 0,
    .trait_count = 0,
    .union_count = 0,
    .vtable_count = 0,

    .save = false,
    .saved = .empty,
    .saved_syms = .empty,
};

pub const Scope = struct {
    name: ?InternerIdx,
    variables: VariableMap = .empty,
    forwarded: VariableMap = .empty,
    symbols: SymbolMap = .empty,
    symbols_type: SymbolTypeMap = .empty,
    /// First is the interned identifier and second is the interned module's path key of module interner
    modules: AutoHashMapUnmanaged(InternerIdx, *const Type) = .empty,
    breaks: ArrayList(Break) = .empty,
    deferred: ArrayList(InstrIndex) = .empty,
    parapoly: ParapolyMap = .empty,
    /// Offset to apply to any index in this scope. Correspond to the numbers of locals
    /// in parent scopes (represents stack at runtime)
    offset: usize,
    opts: Options,

    pub const Options = struct {
        /// It means you can't go to upper scope from this one
        barrier: bool = false,
        /// This scopes is expected to return a value
        exp_val: bool = false,
        /// Can use `continue` and `break` statments inside this block
        loopable: bool = false,
    };
};

/// Opens a new scope. It can be the scope of a symbol like a function, closure or structure
/// declaration. In that case, **barrier** should be `true` as you can access outter scope from
/// those and the name should be `null`.
/// Otherwise, you can name the scope as it might just be a regular block
pub fn open(self: *Self, allocator: Allocator, name: ?InternerIdx, opts: Scope.Options) void {
    const offset = if (opts.barrier) 0 else self.current.variables.count() + self.current.offset;

    var scope: Scope = .{ .name = name, .offset = offset, .opts = opts };

    // If variables have been forwarded, for declare them now
    if (self.scopes.items.len > 0) {
        scope.variables.ensureUnusedCapacity(allocator, self.current.forwarded.count()) catch oom();

        var it = self.current.forwarded.iterator();
        while (it.next()) |entry| {
            scope.variables.putAssumeCapacity(entry.key_ptr.*, entry.value_ptr.*);
        }

        self.current.forwarded.clearRetainingCapacity();
    }

    self.scopes.append(allocator, scope) catch oom();
    self.updateCurrent();

    if (self.save) {
        self.saved.append(allocator, .tombstone) catch oom();
    }
}

pub fn close(self: *Self) struct { pop_count: usize, breaks: []const Break, deferred: []const InstrIndex } {
    const popped = self.scopes.pop().?;
    self.updateCurrent();

    // Saves the scope at the latest tombstone to reproduce runtime scope order
    if (self.save) {
        var it: RevIterator(SaveSlot) = .init(self.saved.items);

        save: {
            while (it.next()) |slot| {
                if (slot.* == .tombstone) {
                    slot.* = .{ .scope = popped };
                    break :save;
                }
            }

            unreachable;
        }
    }

    return .{
        .pop_count = popped.variables.count(),
        .breaks = popped.breaks.items,
        .deferred = popped.deferred.items,
    };
}

pub fn initGlobalScope(self: *Self, allocator: Allocator, state: *State) void {
    self.open(allocator, null, .{ .barrier = true });
    const builtin_names = @typeInfo(@TypeOf(state.type_interner.cache)).@"struct".field_names;
    self.builtins.ensureUnusedCapacity(allocator, builtin_names.len) catch oom();

    inline for (builtin_names) |name| {
        self.builtins.putAssumeCapacity(
            state.interner.intern(name),
            @field(state.type_interner.cache, name),
        );
    }

    const global_mod = state.native_reg.getGlobalScope();
    for ([_]*const SymbolMap{
        &global_mod.zig_funcs,
        &global_mod.c_funcs,
        &global_mod.zig_structs,
        &state.native_reg.intrinsics_meta,
    }) |reg| {
        self.natives.ensureUnusedCapacity(allocator, @intCast(reg.count())) catch oom();

        var it = reg.iterator();
        while (it.next()) |entry| {
            self.natives.putAssumeCapacity(entry.key_ptr.*, entry.value_ptr.*);
        }
    }
}

pub fn closeGlobalScope(self: *Self) void {
    const popped = self.scopes.pop().?;
    if (self.save) {
        self.saved.items[0] = .{ .scope = popped };
    }
}

/// Update `current` field to last scope. **Assumes** that there is at least one scope
fn updateCurrent(self: *Self) void {
    self.current = &self.scopes.items[self.scopes.items.len - 1];
}

pub fn isGlobal(self: *Self) bool {
    return self.scopes.items.len == 1;
}

/// Creates a new vtable which will be filled by the compiler. This functions keeps track
/// of the number of vtable and return the index of the next one
pub fn newVTable(self: *Self) usize {
    defer self.vtable_count += 1;
    return self.vtable_count;
}

pub const VarConf = struct {
    captured: bool = false,
    initialized: bool = true,
    constant: bool = false,
    comp_time: bool = false,
    sym_ext_mod: ?ModIndex = null,
};
pub fn declareVar(
    self: *Self,
    allocator: Allocator,
    name: InternerIdx,
    ty: *const Type,
    mod: ModIndex,
    conf: VarConf,
) Error!usize {
    const index = self.current.variables.count();
    if (index == 255 and !self.isGlobal()) {
        return error.TooManyLocals;
    }

    const variable: Variable = .{
        .name = name,
        .type = ty,
        .kind = if (self.isGlobal()) .{ .global = .{ .module = mod } } else .local,
        .initialized = conf.initialized,
        .index = index,
        .captured = conf.captured,
        .constant = conf.constant,
        .comp_time = conf.comp_time,
        .sym_ext_mod = conf.sym_ext_mod,
    };

    const gop = self.current.variables.getOrPut(allocator, name) catch oom();
    if (gop.found_existing) {
        return error.AlreadyDeclared;
    }
    gop.value_ptr.* = variable;

    return index;
}

pub fn declareImportVar(self: *Self, allocator: Allocator, variable: Variable) Error!void {
    if (self.current.variables.count() == 255) {
        return error.TooManyLocals;
    }

    const gop = self.current.variables.getOrPut(allocator, variable.name) catch oom();
    if (gop.found_existing) {
        return error.AlreadyDeclared;
    }

    gop.value_ptr.* = variable;
}

pub fn declareVarInFutureScope(
    self: *Self,
    allocator: Allocator,
    name: InternerIdx,
    ty: *const Type,
) error{TooManyLocals}!void {
    const index = self.current.forwarded.count();
    if (index == 255) return error.TooManyLocals;

    self.current.forwarded.put(allocator, name, .{
        .name = name,
        .type = ty,
        .kind = .local,
        .initialized = true,
        .index = index,
        .captured = false,
        .constant = false,
        .comp_time = false,
        .sym_ext_mod = null,
    }) catch oom();
}

/// Tries to retreive a variable from scopes and the local offset of its scope
pub fn getVariable(self: *const Self, name: InternerIdx) ?struct { *Variable, usize } {
    var it = self.iterator();
    while (it.next()) |scope| {
        if (scope.variables.getPtr(name)) |variable| {
            return .{ variable, scope.offset };
        }
    }

    return null;
}

/// Gets a variable at index in current scope. Assumes it exists
pub fn getVarInCurrentScopeAt(self: *const Self, index: usize) *Variable {
    return &self.current.variables.values()[index];
}

/// Declares a symbol in current scope
pub fn declareSymbol(
    self: *Self,
    allocator: Allocator,
    name: InternerIdx,
    module: ModIndex,
    ty: *const Type,
    lang: Language,
) Error!usize {
    const index = switch (ty.*) {
        .@"enum" => &self.enum_count,
        .function => if (lang == .c) &self.cfunc_count else &self.func_count,
        .structure => if (lang == .c) &self.cstruct_count else &self.struct_count,
        .trait => &self.trait_count,
        .@"union" => &self.union_count,
        else => unreachable,
    };

    const gop = self.current.symbols.getOrPut(allocator, name) catch oom();

    if (gop.found_existing) {
        return error.AlreadyDeclared;
    }
    const symbol: Symbol = .{
        .name = name,
        .type = ty,
        .index = index.*,
        .module = module,
        .lang = lang,
    };
    gop.value_ptr.* = symbol;
    self.current.symbols_type.put(allocator, ty, symbol) catch oom();

    if (self.save) {
        self.saved_syms.append(allocator, gop.value_ptr) catch oom();
    }

    defer index.* += 1;
    return index.*;
}

pub fn getSymbol(self: *const Self, name: InternerIdx) ?Symbol {
    var it = self.iterator();
    while (it.next()) |scope| {
        if (scope.symbols.get(name)) |sym| {
            return sym;
        }
    }

    if (self.natives.get(name)) |sym| {
        return sym;
    }

    return null;
}

pub const TypeAndMod = struct {
    type: *const Type,
    module: ?ModIndex,
};
pub fn getTypeAndModule(self: *const Self, name: InternerIdx) ?TypeAndMod {
    var it = self.iterator();
    while (it.next()) |scope| {
        if (scope.symbols.get(name)) |sym| {
            return .{ .type = sym.type, .module = sym.module };
        }
    }

    // We check builtins first because if we look for 'int' for example,
    // we're looking for the type, not the native 'int' function
    if (self.builtins.get(name)) |builtin| {
        return .{ .type = builtin, .module = null };
    }

    if (self.natives.get(name)) |sym| {
        return .{ .type = sym.type, .module = sym.module };
    }

    return null;
}

pub fn getSymbolFromType(self: *const Self, ty: *const Type) ?Symbol {
    var it = self.iterator();
    while (it.next()) |scope| {
        if (scope.symbols_type.get(ty)) |sym| {
            return sym;
        }
    }

    return null;
}

/// Decalres a symbol that comes from another module in current scope to have access to it.
/// Doesn't increment symbols count as they belong to another module
pub fn declareExternSymbol(self: *Self, allocator: Allocator, name: InternerIdx, symbol: Symbol) void {
    self.current.symbols.put(allocator, name, symbol) catch oom();
    self.current.symbols_type.put(allocator, symbol.type, symbol) catch oom();
}

pub fn declareParapolySymbol(
    self: *Self,
    alloc: Allocator,
    ast: Ast.Block,
    name_token: Ast.TokenIndex,
    name: InternerIdx,
    ty: *const Type,
    module: ModIndex,
    defaults: []const InternerIdx,
) void {
    self.current.parapoly.put(
        alloc,
        name,
        .{
            .name = name_token,
            .ast = ast,
            .decl = ty,
            .module = module,
            .defaults = defaults,
        },
    ) catch oom();
}

pub fn getSymbolParapoly(self: *Self, name: InternerIdx) ?*ParapolySym {
    var it = self.iterator();
    while (it.next()) |scope| {
        if (scope.parapoly.getPtr(name)) |sym| {
            return sym;
        }
    }

    return null;
}

pub fn declareModule(self: *Self, allocator: Allocator, name: InternerIdx, ty: *const Type) void {
    self.current.modules.put(allocator, name, ty) catch oom();
}

pub fn getModule(self: *const Self, name: InternerIdx) ?*const Type {
    var it = self.iterator();
    while (it.next()) |scope| {
        if (scope.modules.get(name)) |ty| {
            return ty;
        }
    }

    return null;
}

/// Searches a scope by its name or return the last one if `label` is null
/// Returns the index (start from 0) and the depth (start from scopes.len) of the scope if found
const ScopeErr = error{
    /// Didn't find any scope corresponding to provided label
    UnknownLabel,
    /// Found a labelled scope but it isn't continuable
    CantContinue,
    /// Didn't find any continuable scope
    NoContinueScope,
    /// Didn't find any breakable scope
    NoBreackableScope,
};
pub const ScopeRes = struct {
    index: usize,
    depth: usize,
};
pub const ScopeAction = enum {
    @"break",
    @"continue",
};
pub fn getScope(self: *const Self, label: ?InternerIdx, action: ScopeAction) ScopeErr!ScopeRes {
    var depth: usize = 0;
    var it = self.iterator();
    while (it.next()) |scope| : (depth += 1) {
        // We hit a function or structure's declaration scope
        if (scope.opts.barrier) break;

        if (label) |lbl| {
            if (scope.name) |sn| {
                if (sn != lbl) continue;
                if (action == .@"continue" and !scope.opts.loopable) return error.CantContinue;
                return .{ .index = self.scopes.items.len - 1 - depth, .depth = depth };
            }
        } else if (scope.opts.loopable) {
            return .{ .index = self.scopes.items.len - 1 - depth, .depth = depth };
        }
    }

    return if (label != null)
        error.UnknownLabel
    else switch (action) {
        .@"break" => error.NoBreackableScope,
        .@"continue" => error.NoContinueScope,
    };
}

pub fn getScopeFromIndex(self: *const Self, index: usize) *Scope {
    return &self.scopes.items[index];
}

pub fn stackSizeFrom(self: *const Self, other: *const Scope) usize {
    return self.current.offset + self.current.variables.count() - other.offset;
}

pub fn isModuleImported(self: *const Self, name: InternerIdx) bool {
    return self.getModule(name) != null;
}

pub fn addDeferedInstr(self: *Self, alloc: Allocator, instr: InstrIndex) void {
    self.current.deferred.append(alloc, instr) catch oom();
}

fn iterator(self: *const Self) RevIterator(Scope) {
    return .init(self.scopes.items);
}
