const std = @import("std");
const Allocator = std.mem.Allocator;
const ArrayMap = std.AutoArrayHashMapUnmanaged;
const Map = std.AutoHashMapUnmanaged;
const asBytes = std.mem.asBytes;

const LexScope = @import("LexicalScope.zig");
const ModIndex = @import("../pipeline/ModuleManager.zig").Index;
const InstrIndex = @import("ir.zig").Index;
const misc = @import("misc");
const Interner = misc.Interner;
const InternerIdx = Interner.Index;
const ConstIdx = @import("ConstantInterner.zig").ConstIdx;
const AutoSet = misc.AutoSet;
const oom = misc.oom;

pub const MapNameType = ArrayMap(InternerIdx, *const Type);
pub const MapNameSym = Map(InternerIdx, LexScope.Symbol);
pub const ArrayMapNameSym = ArrayMap(InternerIdx, LexScope.Symbol);

pub const TraitImpl = struct {
    vtable_index: usize,
    trait: *const Type,
    funcs: ArrayMapNameSym,
};
pub const TraitMap = ArrayMap(InternerIdx, TraitImpl);
pub const Language = enum {
    ray,
    zig,
    c,
};

pub const Type = union(enum) {
    any,
    void,
    int,
    float,
    bool,
    str,
    null,
    range,
    array: Array,
    c_array: CArray,
    @"enum": Enum,
    error_union: ErrorUnion,
    function: Function,
    inline_union: InlineUnion,
    module: InternerIdx,
    optional: *const Type,
    parametric: InternerIdx,
    pointer: Pointer,
    slice: Slice,
    structure: Structure,
    trait: Trait,
    @"union": Union,

    // C types
    u8,
    uint,
    rawptr,

    pub const Array = struct {
        child: *const Type,

        pub fn depth(self: *const Array) usize {
            var res: usize = 1;
            var child = self.child;

            while (child.* == .array) : (res += 1) {
                child = child.array.child;
            }

            return res;
        }

        pub fn getChildAt(self: *const Array, at: usize) ?*const Type {
            var child = self.child;
            if (at == 0) return child;

            var dep: usize = 1;
            while (child.* == .array) : (dep += 1) {
                child = child.array.child;
                if (dep == at) return child;
            }

            return null;
        }

        pub fn depthAndChild(self: *const Array) struct { usize, *const Type } {
            var dep: usize = 1;
            var child = self.child;

            while (child.* == .array) : (dep += 1) {
                child = child.array.child;
            }

            return .{ dep, child };
        }
    };

    pub const CArray = struct {
        child: *const Type,
    };

    pub const Loc = struct {
        name: InternerIdx,
        container: InternerIdx,
    };

    pub const Enum = struct {
        loc: ?Loc,
        tags: ArrayMap(InternerIdx, ?InstrIndex),
        functions: MapNameSym,
        traits: TraitMap,

        pub const Proto = ArrayMap(InternerIdx, bool);

        pub fn proto(self: *const Enum, allocator: Allocator) Proto {
            var res: Proto = .empty;
            res.ensureTotalCapacity(allocator, self.tags.count()) catch oom();

            for (self.tags.keys()) |tag| {
                res.putAssumeCapacity(tag, false);
            }

            return res;
        }
    };

    pub const ErrorUnion = struct {
        ok: *const Type,
        err: *const Type,
    };

    pub const Function = struct {
        // TODO: Loc should not be optional
        loc: ?Loc,
        params: ParamsMap,
        return_type: *const Type,
        kind: Kind,

        pub const Kind = enum { normal, method, bound, ffi, c, intrinsic, zig, zig_method };
        pub const Parameter = struct {
            type: *const Type,
            default: ?ConstIdx,
            captured: bool,
        };
        pub const ParamsMap = ArrayMap(InternerIdx, Parameter);
        pub const Proto = ArrayMap(InternerIdx, struct { done: bool = false, default: ?ConstIdx = null });

        pub fn proto(self: *const Function, allocator: Allocator) Proto {
            var res: Proto = .empty;
            res.ensureTotalCapacity(allocator, self.params.count()) catch oom();

            var first = true;
            var kv = self.params.iterator();
            while (kv.next()) |entry| {
                if (first and self.kind == .method) {
                    first = false;
                    continue;
                }

                res.putAssumeCapacity(entry.key_ptr.*, .{ .default = entry.value_ptr.default });
            }

            return res;
        }

        pub fn getParams(self: *const Function) []const Parameter {
            return self.params.values()[@intFromBool(self.kind == .method)..];
        }

        pub const BoundMethodRes = struct {
            func: Function,
            /// Self parameter was a pointer
            self_ptr: bool,
        };
        pub fn toBoundMethod(self: *const Function, allocator: Allocator) BoundMethodRes {
            var params = self.params.clone(allocator) catch oom();
            const self_param = params.values()[0];
            params.orderedRemoveAt(0);

            for (params.values()) |*val| {
                val.default = null;
                val.captured = false;
            }

            return .{
                .func = .{
                    .loc = null,
                    .params = params,
                    .return_type = self.return_type,
                    .kind = .bound,
                },
                .self_ptr = self_param.type.is(.pointer),
            };
        }

        pub fn toAnon(self: *const Function, allocator: Allocator) Function {
            var params = self.params.clone(allocator) catch oom();

            for (params.values()) |*val| {
                val.default = null;
                val.captured = false;
            }

            return .{ .loc = null, .params = params, .return_type = self.return_type, .kind = .normal };
        }
    };

    pub const InlineUnion = struct {
        types: []const *const Type,

        pub const Proto = Map(*const Type, bool);

        pub fn proto(self: *const InlineUnion, allocator: Allocator) Proto {
            var res: Proto = .empty;
            // TODO: protect the cast?
            res.ensureTotalCapacity(allocator, @intCast(self.types.len)) catch oom();

            for (self.types) |ty| {
                res.putAssumeCapacity(ty, false);
            }

            return res;
        }

        /// Checks wether a type is contained in the union
        pub fn contains(self: *const InlineUnion, other: *const Type) bool {
            for (self.types) |ty| {
                if (other == ty) return true;
            }
            return false;
        }

        /// Checks if an union is a subset a the union
        pub fn containsSubset(self: *const InlineUnion, other: *const InlineUnion) bool {
            for (other.types) |sub| {
                if (!self.contains(sub)) return false;
            }
            return true;
        }
    };

    pub const Pointer = struct {
        child: *const Type,
        is_const: bool,
    };

    pub const Slice = struct {
        child: *const Type,
        is_const: bool,
    };

    pub const Structure = struct {
        loc: Loc,
        fields: FieldsMap,
        functions: MapNameSym,
        traits: TraitMap,
        lang: Language,

        pub const FieldsMap = ArrayMap(InternerIdx, Field);
        pub const Field = struct {
            type: *const Type,
            default: ?ConstIdx,
        };
        pub const Proto = ArrayMap(InternerIdx, struct { done: bool = false, default: ?ConstIdx = null });

        pub fn proto(self: *const Structure, allocator: Allocator) Proto {
            var res: Proto = .empty;
            res.ensureTotalCapacity(allocator, self.fields.count()) catch oom();

            var kv = self.fields.iterator();
            while (kv.next()) |entry| {
                res.putAssumeCapacity(entry.key_ptr.*, .{ .default = entry.value_ptr.default });
            }

            return res;
        }
    };

    pub const Trait = struct {
        loc: Loc,
        functions: ArrayMap(InternerIdx, TraitFn),

        const FnAst = @import("../parser/Ast.zig").FnDecl;
        pub const TraitFn = struct {
            ty: *const Type,
            ast: ?*FnAst,
        };
        pub const Proto = ArrayMap(InternerIdx, struct { done: bool = false, func: TraitFn });

        pub fn proto(self: *const Trait, allocator: Allocator) Proto {
            var res: Proto = .empty;
            res.ensureTotalCapacity(allocator, self.functions.count()) catch oom();

            var kv = self.functions.iterator();
            while (kv.next()) |entry| {
                res.putAssumeCapacity(entry.key_ptr.*, .{ .func = entry.value_ptr.* });
            }

            return res;
        }
    };

    pub const Union = struct {
        loc: Loc,
        tags: Tags,
        is_err: bool,
        functions: MapNameSym,
        traits: TraitMap,

        pub const empty: Union = .{ .loc = null, .tags = .empty };
        pub const Tags = MapNameType;

        pub const Proto = ArrayMap(InternerIdx, bool);

        pub fn proto(self: *const Union, allocator: Allocator) Proto {
            var res: Proto = .empty;
            res.ensureTotalCapacity(allocator, self.tags.count()) catch oom();

            for (self.tags.keys()) |tag| {
                res.putAssumeCapacity(tag, false);
            }

            return res;
        }
    };

    pub fn is(self: *const Type, tag: std.meta.Tag(Type)) bool {
        return std.meta.activeTag(self.*) == tag;
    }

    /// Returns the union tag if the type matches, otherwise null
    pub fn as(self: *const Type, comptime tag: std.meta.Tag(Type)) ?@FieldType(Type, @tagName(tag)) {
        return if (self.is(tag)) @field(self, @tagName(tag)) else null;
    }

    pub fn isNumeric(self: *const Type) bool {
        return self.is(.int) or self.is(.float);
    }

    pub fn isSymbol(self: *const Type) bool {
        return self.is(.function) or self.is(.structure) or self.is(.@"enum") or self.is(.@"union");
    }

    // TODO: values in unions can be heap...
    pub fn isHeap(self: *const Type) bool {
        return switch (self.*) {
            .void, .int, .float, .bool, .str, .null, .function, .optional, .inline_union => false,
            else => true,
        };
    }

    pub fn isErr(self: *const Type) bool {
        const u = self.as(.@"union") orelse return false;
        return u.is_err;
    }

    pub fn getTraitImpl(self: *const Type, name: InternerIdx) ?TraitImpl {
        return switch (self.*) {
            .@"enum" => |t| t.traits.get(name),
            .structure => |t| t.traits.get(name),
            .@"union" => |t| t.traits.get(name),
            else => null,
        };
    }

    pub fn getLoc(self: *const Type) ?Loc {
        return switch (self.*) {
            .@"enum" => |t| t.loc,
            .structure => |t| t.loc,
            .@"union" => |t| t.loc,
            else => null,
        };
    }

    pub fn hash(self: Type, allocator: Allocator, hasher: anytype) void {
        if (@typeInfo(@TypeOf(hasher)) != .pointer) {
            @compileError("You must pass a pointer to a haser");
        }
        if (!@hasDecl(@TypeOf(hasher.*), "update")) {
            @compileError("Hasher must have an 'update' method");
        }

        hasher.update(asBytes(&@backingInt(self)));

        switch (self) {
            .any, .void, .int, .float, .bool, .str, .null => {},
            .u8, .uint, .rawptr => {},
            inline .array, .c_array => |ty| ty.child.hash(allocator, hasher),
            .@"enum" => |*ty| {
                if (ty.loc) |loc| {
                    hashLoc(hasher, loc);
                } else {
                    var it = ty.tags.iterator();
                    while (it.next()) |entry| {
                        hasher.update(asBytes(entry.key_ptr));
                        if (entry.value_ptr.*) |value| {
                            hasher.update(asBytes(&value));
                        }
                    }
                }
            },
            .error_union => |ty| {
                ty.ok.hash(allocator, hasher);
                ty.err.hash(allocator, hasher);
            },
            .function => |ty| {
                if (ty.loc) |loc| {
                    hashLoc(hasher, loc);
                } else {
                    for (ty.params.values()) |param| {
                        param.type.hash(allocator, hasher);
                    }
                    ty.return_type.hash(allocator, hasher);
                }
            },
            .module => |interned| hasher.update(asBytes(&interned)),
            .optional => |child| child.hash(allocator, hasher),
            .parametric => |interned| hasher.update(asBytes(&interned)),
            .range => {},
            inline .pointer, .slice => |p| {
                p.child.hash(allocator, hasher);
                hasher.update(asBytes(&p.is_const));
            },
            inline .structure, .trait => |ty| hashLoc(hasher, ty.loc),
            .@"union" => |*ty| {
                hasher.update(asBytes(&ty.is_err));
                hashLoc(hasher, ty.loc);
            },
            .inline_union => |u| {
                var set = AutoSet(*const Type).fromSlice(allocator, u.types) catch oom();
                defer set.deinit(allocator);

                // We sort as we want equality between for ex: int|bool and bool|int
                set.sort(struct {
                    fn lessThan(_: void, a: *const Type, b: *const Type) bool {
                        return @intFromPtr(a) < @intFromPtr(b);
                    }
                }.lessThan);

                for (set.keys()) |ty| ty.hash(allocator, hasher);
            },
        }
    }

    pub fn hashLoc(hasher: anytype, loc: Loc) void {
        hasher.update(asBytes(&loc.name));
        hasher.update(asBytes(&loc.container));
    }

    pub fn toString(self: *const Type, allocator: Allocator, interner: *const Interner, mod_name: InternerIdx, full: bool) []const u8 {
        var wa = std.Io.Writer.Allocating.init(allocator);
        const w = &wa.writer;

        switch (self.*) {
            .any, .int, .float, .bool, .str, .null, .void, .range => return @tagName(self.*),
            .u8, .uint, .rawptr => return @tagName(self.*),
            .array => |ty| {
                errdefer oom();

                try w.writeAll("[]");
                if (ty.child.is(.inline_union)) {
                    try w.writeAll("(");
                    try w.writeAll(ty.child.toString(allocator, interner, mod_name, full));
                    try w.writeAll(")");
                } else {
                    try w.writeAll(ty.child.toString(allocator, interner, mod_name, full));
                }
            },
            .c_array => |ty| {
                errdefer oom();
                try w.writeAll("[c]");
                try w.writeAll(ty.child.toString(allocator, interner, mod_name, full));
            },
            .@"enum" => |ty| {
                // If symbol is defnined in current mod/file, don't repeat the module
                if (ty.loc) |loc| {
                    locToString(w, loc, interner, mod_name, full);
                } else {
                    w.writeAll("enum {") catch oom();
                    for (ty.tags.keys(), 0..) |k, i| {
                        const last = i < ty.tags.count() - 1;
                        w.print("{s}{s}", .{ interner.getKey(k).?, if (last) "" else ", " }) catch oom();
                    }
                    w.writeAll("}") catch oom();
                }
            },
            .error_union => |ty| {
                errdefer oom();
                try w.writeAll(ty.ok.toString(allocator, interner, mod_name, full));
                try w.writeAll("!");
                try w.writeAll(ty.err.toString(allocator, interner, mod_name, full));
            },
            .function => |ty| {
                w.writeAll("fn(") catch oom();
                for (ty.params.values(), 0..) |p, i| {
                    w.writeAll(p.type.toString(allocator, interner, mod_name, full)) catch oom();
                    if (i != ty.params.count() - 1) w.writeAll(", ") catch oom();
                }
                w.writeAll(") -> ") catch oom();
                w.writeAll(ty.return_type.toString(allocator, interner, mod_name, full)) catch oom();
            },
            .module => |interned| {
                const name = interner.getKey(interned).?;
                w.print("module: {s}", .{name}) catch oom();
            },
            .optional => |opt| {
                w.print("?{s}", .{opt.toString(allocator, interner, mod_name, full)}) catch oom();
            },
            .parametric => |child| {
                w.print("${s}", .{interner.getKey(child).?}) catch oom();
            },
            .pointer => |p| {
                w.print("{s}{s}", .{
                    if (p.is_const) "&" else "*",
                    p.child.toString(allocator, interner, mod_name, full),
                }) catch oom();
            },
            .slice => |s| {
                w.print("[{s}]{s}", .{
                    if (s.is_const) "&" else "*",
                    s.child.toString(allocator, interner, mod_name, full),
                }) catch oom();
            },
            .structure => |ty| locToString(w, ty.loc, interner, mod_name, full),
            .trait => |ty| locToString(w, ty.loc, interner, mod_name, full),
            .@"union" => |*ty| locToString(w, ty.loc, interner, mod_name, full),
            .inline_union => |u| {
                for (u.types, 0..) |ty, i| {
                    w.writeAll(ty.toString(allocator, interner, mod_name, full)) catch oom();
                    if (i < u.types.len - 1) w.writeAll("|") catch oom();
                }
            },
        }

        return w.buffered();
    }

    pub fn locToString(writer: *std.Io.Writer, loc: Loc, interner: *const Interner, mod_name: InternerIdx, full: bool) void {
        errdefer oom();

        if (loc.container == mod_name or !full) {
            try writer.print("{s}", .{interner.getKey(loc.name).?});
        } else {
            try writer.print("{s}.{s}", .{ interner.getKey(loc.container).?, interner.getKey(loc.name).? });
        }
    }
};

pub const TypeId = u16;
pub const TypeIds = AutoSet(*const Type);

pub const TypeInterner = struct {
    arena: std.heap.ArenaAllocator,
    interned: Map(u64, *Type),
    ids: AutoSet(*const Type),
    cache: Cache,

    const scalar_list: []const Type = &.{
        .any, .float, .int,    .bool, .str, .null, .void,
        .u8,  .uint,  .rawptr,
    };
    const trait_list: []const []const u8 = &.{"IsEnum"};

    pub const Cache = CreateCache();

    pub fn init(allocator: Allocator) TypeInterner {
        return .{
            .arena = std.heap.ArenaAllocator.init(allocator),
            .interned = .empty,
            .ids = .empty,
            .cache = undefined,
        };
    }

    pub fn deinit(self: *TypeInterner) void {
        self.arena.deinit();
    }

    pub fn CreateCache() type {
        var fields_names: [scalar_list.len + trait_list.len][]const u8 = undefined;

        var i: usize = 0;
        inline for (scalar_list) |ty| {
            fields_names[i] = @tagName(ty);
            i += 1;
        }
        inline for (trait_list) |name| {
            fields_names[i] = name;
            i += 1;
        }

        return @Struct(.auto, null, &fields_names, &@splat(*const Type), &@splat(.{}));
    }

    pub fn cacheFrequentTypes(self: *TypeInterner, interner: *Interner) void {
        inline for (scalar_list) |ty| {
            @field(self.cache, @tagName(ty)) = self.intern(ty);
        }
        inline for (trait_list) |name| {
            @field(self.cache, name) = self.intern(.{ .trait = .{
                .loc = .{ .name = interner.intern(name), .container = interner.intern("compiler") },
                .functions = .empty,
            } });
        }
    }

    pub fn getCached(self: *const TypeInterner, comptime ty: std.meta.FieldEnum(Cache)) *const Type {
        if (!@hasField(Cache, @tagName(ty))) {
            @compileError("Trying to get a non-cached type in interner");
        }

        return @field(self.cache, @tagName(ty));
    }

    pub fn intern(self: *TypeInterner, ty: Type) *Type {
        var hasher = std.hash.Wyhash.init(0);
        ty.hash(self.arena.allocator(), &hasher);
        const hash = hasher.final();

        if (self.interned.get(hash)) |interned| {
            return interned;
        }

        const new_type = self.arena.allocator().create(Type) catch oom();
        new_type.* = ty;
        self.interned.put(self.arena.allocator(), hash, new_type) catch oom();

        self.ids.add(self.arena.allocator(), new_type) catch oom();

        return new_type;
    }

    /// Gets type's id
    // TODO: protect cast
    pub fn typeId(self: *const TypeInterner, ty: *const Type) TypeId {
        // Safe unwrap because in `intern` we add every new type in `ids`
        return @intCast(self.ids.getIndex(ty).?);
    }

    pub fn newFunction(self: *TypeInterner, loc: Type.Loc, kind: Type.Function.Kind) *Type {
        return self.intern(.{ .function = .{
            .loc = loc,
            .params = .empty,
            .return_type = undefined,
            .kind = kind,
        } });
    }

    pub fn newEnum(self: *TypeInterner, loc: Type.Loc) *Type {
        return self.intern(.{ .@"enum" = .{
            .loc = loc,
            .tags = .empty,
            .functions = .empty,
            .traits = .empty,
        } });
    }

    pub fn newStruct(self: *TypeInterner, loc: Type.Loc, lang: Language) *Type {
        return self.intern(.{ .structure = .{
            .loc = loc,
            .fields = .empty,
            .functions = .empty,
            .traits = .empty,
            .lang = lang,
        } });
    }

    pub fn newUnion(self: *TypeInterner, loc: Type.Loc, is_err: bool) *Type {
        return self.intern(.{ .@"union" = .{
            .loc = loc,
            .tags = .empty,
            .is_err = is_err,
            .functions = .empty,
            .traits = .empty,
        } });
    }
};

// Type for runtime object
pub const ObjFns = std.StaticStringMap(ObjFnInfos);
pub const ObjFnInfos = struct {
    index: usize,
    type_info: ObjFnTypeInfo,
};
pub const ObjFnTypeInfo = struct {
    params: []const Param,
    return_type: FnType,

    /// Attribute that can be used by any type for registration logic
    ///  Array: if set to 'true', the method can be used by slices
    attr1: bool = false,

    pub const Param = struct {
        name: []const u8,
        ty: FnType,
    };
    pub const FnType = enum {
        bool,
        int,
        float,
        str,
        generic,
        void,
        array_int,
        array_float,
        array_str,
    };
};

pub fn getRuntimeObjFuncsApi(T: type) ObjFns {
    const KV = struct { []const u8, ObjFnInfos };

    const info = @typeInfo(T).@"struct";
    comptime var i: usize = 0;
    comptime var kvs: []const KV = &.{};

    inline for (info.decl_names) |name| {
        if (comptime std.mem.startsWith(u8, name, "_api_")) {
            const fn_name = name[5..];
            const def_name = "_defapi_" ++ fn_name;

            if (!@hasDecl(T, def_name)) {
                @compileError("Missing API type definition for function: " ++ fn_name);
            }

            kvs = kvs ++ .{KV{ fn_name, .{ .index = i, .type_info = @field(T, def_name) } }};
            i += 1;
        }
    }

    return .initComptime(kvs);
}

test "inline union" {
    const expect = std.testing.expect;
    const alloc = std.testing.allocator;

    var interner: Interner = .init(alloc);
    defer interner.deinit(alloc);

    var ti: TypeInterner = .init(alloc);
    defer ti.deinit();
    ti.cacheFrequentTypes(&interner);

    const union1 = &[_]*const Type{ ti.intern(.int), ti.intern(.bool) };
    const union2 = &[_]*const Type{ ti.intern(.bool), ti.intern(.int) };

    try expect(ti.intern(.{ .inline_union = .{ .types = union1 } }) == ti.intern(.{ .inline_union = .{ .types = union1 } }));
    try expect(ti.intern(.{ .inline_union = .{ .types = union2 } }) == ti.intern(.{ .inline_union = .{ .types = union2 } }));

    try expect(ti.intern(.{ .inline_union = .{ .types = union1 } }) == ti.intern(.{ .inline_union = .{ .types = union2 } }));
    try expect(ti.intern(.{ .inline_union = .{ .types = union2 } }) == ti.intern(.{ .inline_union = .{ .types = union1 } }));
}
