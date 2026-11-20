const std = @import("std");
const assert = std.debug.assert;
const Allocator = std.mem.Allocator;
const ArrayList = std.ArrayList;
const Writer = std.Io.Writer;

const options = @import("options");

const type_mod = @import("../analyzer/types.zig");
const TypeId = type_mod.TypeId;
const ObjFnInfos = type_mod.ObjFnInfos;
const ObjFnTypeInfo = type_mod.ObjFnTypeInfo;
const ObjFns = type_mod.ObjFns;

const Chunk = @import("../compiler/Chunk.zig");
const Artifacts = @import("../compiler/Artifacts.zig");
const oom = @import("misc").oom;
const Value = @import("values.zig").Value;
const Vm = @import("Vm.zig");
const ffi = @import("ffi");
const cffi = @import("../ffi/cffi.zig");
const zffi = @import("../ffi/zffi.zig");

kind: Kind,
next: ?*Obj,
type_id: TypeId,
is_marked: bool = false,

const Obj = @This();

const Kind = enum {
    array,
    c_array,
    box,
    closure,
    @"enum",
    @"error",
    function,
    ffi_function,
    c_function,
    zig_function,
    iterator,
    pointer,
    raw_pointer,
    string,
    structure,
    c_structure,
    zig_structure,
    trait_obj,
    @"union",

    pub fn fromType(T: type) Kind {
        return switch (T) {
            Array => .array,
            CArray => .c_array,
            Box => .box,
            Closure => .closure,
            Enum => .@"enum",
            Function => .function,
            FfiFn => .ffi_function,
            CFn => .c_function,
            ZigFn => .zig_function,
            Iterator => .iterator,
            Pointer => .pointer,
            RawPointer => .raw_pointer,
            String => .string,
            Structure => .structure,
            CStructure => .c_structure,
            ZigStructure => .zig_structure,
            TraitObj => .trait_obj,
            Union => .@"union",
            else => @compileError(@typeName(T) ++ " isn't a runtime object type"),
        };
    }
};

// TODO: report a runtime error for OOM
pub fn allocate(vm: *Vm, comptime T: type, type_id: TypeId) *T {
    comptime assert(@hasField(T, "obj"));
    comptime assert(@hasDecl(T, "asObj"));

    const ptr = vm.gc_alloc.create(T) catch oom();
    ptr.obj = .{ .kind = .fromType(T), .next = vm.objects, .type_id = type_id };

    vm.objects = &ptr.obj;

    if (comptime options.log_gc) {
        std.debug.print("{*} allocate {} bytes for: ", .{ ptr, @sizeOf(T) });
    }

    return ptr;
}

/// Another version of allocation but don't register the object into the VM linked list.
/// Used for objects that live for ever like symbols which are created at compile time
/// Dedicated function so that we don't add a bool check at runtime when allocating with `allocate`
// TODO: report a runtime error for OOM
fn allocateComptime(allocator: Allocator, comptime T: type, type_id: TypeId) *T {
    comptime assert(@hasField(T, "obj"));
    comptime assert(@hasDecl(T, "asObj"));

    const ptr = allocator.create(T) catch oom();
    ptr.obj = .{ .kind = .fromType(T), .next = null, .type_id = type_id };

    return ptr;
}

pub inline fn as(self: *Obj, comptime T: type) *T {
    comptime assert(@hasField(T, "obj"));

    return @alignCast(@fieldParentPtr("obj", self));
}

// ----
// Api
fn BuiltinFn(T: type) type {
    return *const fn (*T, *Vm, []Value) ?Value;
}

fn getApiFns(T: type) []const BuiltinFn(T) {
    const info = @typeInfo(T).@"struct";
    comptime var fns: []const BuiltinFn(T) = &.{};

    inline for (info.decl_names) |name| {
        if (comptime std.mem.startsWith(u8, name, "_api_")) {
            comptime fns = fns ++ .{@field(T, name)};
        }
    }

    return fns;
}

// ---------
//  Objects
pub const Array = struct {
    obj: Obj,
    values: []Value,
    storage: Storage,

    const Self = @This();
    pub const Storage = union(enum) {
        owned: std.ArrayList(Value),
        borrowed: *Self,
    };
    const funcs = getApiFns(Self);

    pub fn create(vm: *Vm, type_id: TypeId, values: []Value) *Self {
        var storage: Storage = .{ .owned = .empty };
        storage.owned.appendSlice(vm.gc_alloc, values) catch oom();

        const obj = Obj.allocate(vm, Self, type_id);
        obj.storage = storage;
        obj.sync();

        if (options.log_gc) std.debug.print("<array>\n", .{});

        return obj;
    }

    pub fn createComptime(allocator: Allocator, type_id: TypeId, values: []Value) *Self {
        const obj = Obj.allocateComptime(allocator, Self, type_id);
        obj.storage = .{ .owned = .fromOwnedSlice(values) };
        obj.sync();

        return obj;
    }

    pub fn slice(self: *Self, vm: *Vm, start: usize, end: usize) *Self {
        const root = switch (self.storage) {
            .owned => self,
            .borrowed => |r| r,
        };

        const obj = Obj.allocate(vm, Self, self.obj.type_id);
        obj.storage = .{ .borrowed = root };
        obj.values = self.values[start..end];

        return obj;
    }

    fn sync(self: *Self) void {
        self.values = self.storage.owned.items;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deepCopy(self: *const Self, vm: *Vm) *Self {
        var values: ArrayList(Value) = .empty;
        values.ensureTotalCapacity(vm.allocator, self.values.len) catch oom();

        const index = vm.gc.tmp_roots.items.len;
        defer vm.gc.tmp_roots.shrinkRetainingCapacity(index);

        vm.gc.tmp_roots.ensureUnusedCapacity(vm.allocator, self.values.len) catch oom();

        for (self.values) |val| {
            const value = val.deepCopy(vm);
            values.appendAssumeCapacity(value);
            if (value.asObj()) |obj| vm.gc.tmp_roots.appendAssumeCapacity(obj);
        }

        return Self.create(vm, self.obj.type_id, values.toOwnedSlice(vm.allocator) catch oom());
    }

    pub fn deinit(self: *Self, vm: *Vm) void {
        switch (self.storage) {
            .owned => |*l| l.deinit(vm.gc_alloc),
            .borrowed => {},
        }
        vm.gc_alloc.destroy(self);
    }

    // Api
    pub fn call(self: *Self, vm: *Vm, stack: []Value, fn_index: usize) ?Value {
        return funcs[fn_index](self, vm, stack);
    }

    pub const _defapi_push: ObjFnTypeInfo = .{
        .params = &.{.{ .name = "value", .ty = .generic }},
        .return_type = .void,
    };
    pub fn _api_push(self: *Self, vm: *Vm, stack: []Value) ?Value {
        self.storage.owned.append(vm.gc_alloc, stack[0]) catch oom();
        self.sync();
        return null;
    }

    pub const _defapi_pop: ObjFnTypeInfo = .{ .params = &.{}, .return_type = .generic };
    pub fn _api_pop(self: *Self, _: *Vm, _: []Value) ?Value {
        defer self.sync();
        return self.storage.owned.pop();
    }

    pub const _defapi_len: ObjFnTypeInfo = .{ .params = &.{}, .return_type = .int, .attr1 = true };
    pub fn _api_len(self: *Self, _: *Vm, _: []Value) ?Value {
        return .makeInt(@intCast(self.values.len));
    }
};

pub const CArray = struct {
    obj: Obj,
    data: []u8,
    count: usize,
    elem_type: ffi.Type,
    elem_size: usize,
    storage: Storage,

    const Self = @This();
    pub const Storage = union(enum) {
        owned: std.ArrayList(u8),
        borrowed: *Self,
    };
    const funcs = getApiFns(Self);

    pub fn create(vm: *Vm, parent: *const Array, elem_type: ffi.Type) *Self {
        const elem_ffi = elem_type.ffi(vm.allocator);
        defer vm.allocator.destroy(@as(*ffi.RawFfiType, @ptrCast(elem_ffi)));

        // Allocate before to not trigger GC
        const storage: Storage = .{ .owned = ArrayList(u8).initCapacity(
            vm.gc_alloc,
            elem_ffi.*.size * parent.values.len,
        ) catch oom() };

        const obj = Obj.allocate(vm, Self, parent.obj.type_id);
        obj.count = parent.values.len;
        obj.elem_type = elem_type;
        obj.elem_size = elem_ffi.*.size;
        obj.storage = storage;

        for (parent.values) |val| {
            obj.pushValueAssumeCapacity(val);
        }
        obj.sync();

        if (options.log_gc) std.debug.print("<c array>\n", .{});

        return obj;
    }

    pub fn createFromArray(vm: *Vm, parent: *const CArray, start: usize, end: usize) *Self {
        const count = end - start;
        const storage: Storage = .{ .owned = ArrayList(u8).initCapacity(
            vm.gc_alloc,
            parent.elem_size * count,
        ) catch oom() };

        const obj = Obj.allocate(vm, Self, parent.obj.type_id);
        obj.count = count;
        obj.elem_type = parent.elem_type;
        obj.elem_size = parent.elem_size;

        obj.storage = storage;
        obj.storage.owned.appendSliceAssumeCapacity(parent.data[start * obj.elem_size .. end * obj.elem_size]);
        obj.sync();

        if (options.log_gc) std.debug.print("<c array>\n", .{});

        return obj;
    }

    fn pushValueAssumeCapacity(self: *Self, value: Value) void {
        const asBytes = std.mem.asBytes;

        switch (self.elem_type) {
            .bool => self.storage.owned.appendSliceAssumeCapacity(asBytes(&@intFromBool(value.bool))),
            .int => self.storage.owned.appendSliceAssumeCapacity(asBytes(&@as(c_int, @intCast(value.int)))),
            .u8 => self.storage.owned.appendSliceAssumeCapacity(asBytes(&@as(u8, @intCast(value.int)))),
            .uint => self.storage.owned.appendSliceAssumeCapacity(asBytes(&@as(c_uint, @intCast(value.int)))),
            .f32 => self.storage.owned.appendSliceAssumeCapacity(asBytes(&@as(f32, @floatCast(value.float)))),
            .f64 => self.storage.owned.appendSliceAssumeCapacity(asBytes(&value.float)),
            .structure => self.storage.owned.appendSliceAssumeCapacity(value.obj.as(CStructure).bytes),
            else => unreachable,
        }
    }

    pub fn getAt(self: *const Self, vm: *Vm, index: usize) Value {
        const ptr = self.getPtr(index);
        return readFfiValue(vm, ptr, self.elem_type, true, null);
    }

    pub fn setAt(self: *const Self, index: usize, value: Value) void {
        const ptr = self.getPtr(index);
        setFfiValue(ptr, self.elem_type, value);
    }

    pub fn logValue(self: *const Self, index: usize, artifacts: *const Artifacts, writer: *Writer) void {
        const ptr = self.getPtr(index);
        printFfiValue(ptr, self.elem_type, index, artifacts, writer, null);
    }

    fn getPtr(self: *const Self, index: usize) [*]u8 {
        return self.data.ptr + self.elem_size * index;
    }

    pub fn slice(self: *Self, vm: *Vm, start: usize, end: usize) *Self {
        const root = switch (self.storage) {
            .owned => self,
            .borrowed => |r| r,
        };

        const obj = Obj.allocate(vm, Self, self.obj.type_id);
        obj.count = end - start;
        obj.elem_size = self.elem_size;
        obj.elem_type = self.elem_type;
        obj.storage = .{ .borrowed = root };
        obj.data = self.data[start * self.elem_size .. end * self.elem_size];

        return obj;
    }

    fn sync(self: *Self) void {
        self.data = self.storage.owned.items;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deepCopy(self: *const Self, vm: *Vm) *Self {
        // Avoids GC trigger doing it first
        var list = ArrayList(u8).initCapacity(vm.gc_alloc, self.data.len) catch oom();
        list.appendSliceAssumeCapacity(self.data);

        const obj = Obj.allocate(vm, Self, self.obj.type_id);
        obj.storage = .{ .owned = list };
        obj.count = self.count;
        obj.elem_type = self.elem_type;
        obj.elem_size = self.elem_size;
        obj.sync();

        if (options.log_gc) std.debug.print("<c array>\n", .{});

        return obj;
    }

    pub fn deinit(self: *Self, vm: *Vm) void {
        switch (self.storage) {
            .owned => |*l| l.deinit(vm.gc_alloc),
            .borrowed => {},
        }
        vm.gc_alloc.destroy(self);
    }

    // Api
    pub fn call(self: *Self, vm: *Vm, stack: []Value, fn_index: usize) ?Value {
        return funcs[fn_index](self, vm, stack);
    }

    pub const _defapi_push: ObjFnTypeInfo = .{
        .params = &.{.{ .name = "value", .ty = .generic }},
        .return_type = .void,
    };
    pub fn _api_push(self: *Self, vm: *Vm, stack: []Value) ?Value {
        self.storage.owned.ensureUnusedCapacity(vm.gc_alloc, self.elem_size) catch oom();
        self.pushValueAssumeCapacity(stack[0]);
        self.count += 1;
        self.sync();

        return null;
    }

    pub const _defapi_pop: ObjFnTypeInfo = .{ .params = &.{}, .return_type = .generic };
    pub fn _api_pop(self: *Self, vm: *Vm, _: []Value) ?Value {
        const ptr = self.getPtr(self.count - 1);
        const value = readFfiValue(vm, ptr, self.elem_type, true, null);

        self.count -= 1;
        _ = self.storage.owned.shrinkRetainingCapacity(self.count * self.elem_size);
        self.sync();

        return value;
    }

    pub const _defapi_len: ObjFnTypeInfo = .{ .params = &.{}, .return_type = .int, .attr1 = true };
    pub fn _api_len(self: *Self, _: *Vm, _: []Value) ?Value {
        return .makeInt(@intCast(self.count));
    }
};

pub const String = struct {
    obj: Obj,
    chars: []const u8,
    hash: u32,

    const Self = @This();
    const funcs = getApiFns(Self);

    fn create(vm: *Vm, str: []const u8, hash: u32) *String {
        var obj = Obj.allocate(vm, Self, undefined);
        obj.chars = str;
        obj.hash = hash;

        // The set method can trigger a GC to grow hashmap before
        // inserting. We put the value on the stack so that it is marked
        // as a root
        vm.gc.pushTmpRoot(obj.asObj());
        defer vm.gc.popTmpRoot();
        vm.strings.put(vm.allocator, hash, obj) catch oom();

        if (options.log_gc) obj.asObj().log();

        return obj;
    }

    /// **Warning**: Meant to be used at compile time only
    pub fn comptimeCopy(allocator: Allocator, interned: *std.AutoHashMapUnmanaged(usize, *Obj.String), str: []const u8) *String {
        const hash = String.hashString(str);
        const gop = interned.getOrPut(allocator, hash) catch oom();
        // TODO: as we intern constants at compile time, we are sure to not find an existing one
        if (gop.found_existing) {
            return gop.value_ptr.*;
        }

        const chars = allocator.alloc(u8, str.len) catch oom();
        @memcpy(chars, str);

        var obj = Obj.allocateComptime(allocator, Self, undefined);
        obj.chars = chars;
        obj.hash = hash;

        // Comptime constants have maximum lifetime
        obj.obj.is_marked = true;

        gop.value_ptr.* = obj;

        return obj;
    }

    /// Take a string allocated by calling Vm. If interned already, free
    /// the memory and return the interned one
    pub fn take(vm: *Vm, str: []const u8) *String {
        const hash = String.hashString(str);
        if (vm.strings.get(hash)) |interned| {
            vm.gc_alloc.free(str);
            return interned;
        }

        return String.create(vm, str, hash);
    }

    /// Take a string. If interned already, returns the interned one
    pub fn takeCopy(vm: *Vm, str: []const u8) *String {
        const hash = String.hashString(str);
        if (vm.strings.get(hash)) |interned| {
            return interned;
        }

        return String.create(vm, vm.gc_alloc.dupe(u8, str) catch oom(), hash);
    }

    pub fn asObj(self: *String) *Obj {
        return &self.obj;
    }

    fn hashString(chars: []const u8) u32 {
        var hash: u32 = 2166136261;
        for (chars) |c| {
            hash ^= c;
            hash *%= 16777619;
        }

        return hash;
    }

    pub fn deinit(self: *Self, allocator: Allocator) void {
        allocator.free(self.chars);
        allocator.destroy(self);
    }

    // Api
    pub fn call(self: *Self, vm: *Vm, stack: []Value, fn_index: usize) ?Value {
        return funcs[fn_index](self, vm, stack);
    }

    pub const _defapi_len: ObjFnTypeInfo = .{ .params = &.{}, .return_type = .int };
    pub fn _api_len(self: *Self, _: *Vm, _: []Value) ?Value {
        return .makeInt(@intCast(self.chars.len));
    }

    pub const _defapi_split: ObjFnTypeInfo = .{
        .params = &.{.{ .name = "splitter", .ty = .str }},
        .return_type = .array_str,
    };
    pub fn _api_split(self: *Self, vm: *Vm, stack: []Value) ?Value {
        const sep = stack[0].obj.as(String).chars;
        var split = std.mem.splitSequence(u8, self.chars, sep);

        var chunks: ArrayList(Value) = .empty;
        defer chunks.deinit(vm.allocator);

        while (split.next()) |chunk| {
            const s = String.takeCopy(vm, chunk).asObj();
            chunks.append(vm.allocator, .makeObj(s)) catch oom();
            vm.gc.pushTmpBuf(chunks.items);
        }
        defer vm.gc.popTmpBuf();

        return .makeObj(Array.create(vm, vm.arr_str_type_id, chunks.items).asObj());
    }
};

pub const Function = struct {
    obj: Obj,
    chunk: Chunk,
    name: []const u8,
    module_index: usize,

    const Self = @This();

    pub fn create(allocator: Allocator, name: []const u8, type_id: TypeId, module_index: usize) *Self {
        const obj = Obj.allocateComptime(allocator, Self, type_id);
        obj.chunk = .empty;
        obj.name = allocator.dupe(u8, name) catch oom();
        obj.module_index = module_index;

        return obj;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deinit(self: *Self, vm: *Vm) void {
        self.chunk.deinit(vm.allocator);
        // Name already in the linked list, don't free manually
        vm.gc_alloc.destroy(self);
    }
};

pub const Closure = struct {
    obj: Obj,
    function: *Function,
    captures: []Value,

    const Self = @This();

    pub fn create(vm: *Vm, function: *Function, captures: []Value) *Self {
        const obj = Obj.allocate(vm, Self, undefined);
        vm.gc.pushTmpRoot(&obj.obj);
        defer vm.gc.popTmpRoot();

        // Fix the size to zero to avoid GC bug
        obj.captures.len = 0;
        obj.function = function;
        obj.captures = vm.gc_alloc.alloc(Value, captures.len) catch oom();
        @memcpy(obj.captures, captures);

        if (options.log_gc) obj.asObj().log();

        return obj;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deinit(self: *Self, vm: *Vm) void {
        vm.gc_alloc.free(self.captures);
        vm.gc_alloc.destroy(self);
    }
};

pub const Box = struct {
    obj: Obj,
    value: Value,

    const Self = @This();

    pub fn create(vm: *Vm, value: Value) *Self {
        const obj = Obj.allocate(vm, Self, undefined);
        obj.value = value;

        if (options.log_gc) obj.asObj().log();

        return obj;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deinit(self: *Self, vm: *Vm) void {
        vm.gc_alloc.destroy(self);
    }
};

pub const FfiFn = struct {
    obj: Obj,
    name: []const u8,
    function: ffi.Fn,
    cif: ffi.Cif,
    bytes: []u8,
    avalues: [][*c]u8,
    rvalue: []u8,
    offsets: []usize,
    param_types: []const ffi.Type,
    param_ffi_types: []ffi.FfiType,
    return_type: ffi.Type,
    return_struct: ?*const Artifacts.CStructure,

    const Self = @This();

    pub fn create(
        alloc: Allocator,
        name: []const u8,
        function: ffi.Fn,
        param_types: []const ffi.Type,
        return_type: ffi.Type,
        return_struct: ?*const Artifacts.CStructure,
    ) *Self {
        const obj = Obj.allocateComptime(alloc, Self, undefined);
        obj.name = name;
        obj.function = function;
        obj.param_types = param_types;
        obj.return_type = return_type;
        obj.return_struct = return_struct;
        obj.avalues = alloc.alloc([*c]u8, param_types.len) catch oom();
        obj.param_ffi_types = ffi.sliceToFfi(alloc, param_types);

        const cif_res = ffi.prepCif(
            &obj.cif,
            ffi.getDefaultAbi(),
            @intCast(param_types.len),
            return_type.ffi(alloc),
            @ptrCast(obj.param_ffi_types),
        );

        if (cif_res != 0) {
            @panic("unable to prepare cif for libffi function");
        }

        obj.rvalue = alloc.alloc(u8, return_type.returnSize(alloc)) catch oom();
        obj.offsets = alloc.alloc(usize, param_types.len) catch oom();

        var offset: usize = 0;
        for (obj.param_ffi_types, obj.offsets) |ty, *off| {
            offset = std.mem.alignForward(usize, offset, ty.*.alignment);
            off.* = offset;
            offset += ty.*.size;
        }

        obj.bytes = alloc.alloc(u8, offset) catch oom();

        return obj;
    }

    pub fn call(self: *Self, vm: *Vm, values: []Value) ?Value {
        var arena = std.heap.ArenaAllocator.init(vm.gc_alloc);
        defer arena.deinit();
        const alloc = arena.allocator();

        for (self.param_types, self.offsets, values) |ty, off, val| {
            switch (ty) {
                .void => unreachable,
                .bool => self.writeValue(off, u8, @as(u8, @intFromBool(val.bool))),
                .u8 => self.writeValue(off, u8, @as(u8, @intCast(val.int))),
                .int => self.writeValue(off, c_int, @as(c_int, @intCast(val.int))),
                .uint => self.writeValue(off, c_uint, @as(c_uint, @intCast(val.int))),
                .f32 => self.writeValue(off, f32, @as(f32, @floatCast(val.float))),
                .f64 => self.writeValue(off, f64, val.float),
                .enum_tag => self.writeValue(off, c_int, @as(c_int, @intCast(val.obj.as(Enum).payload))),
                .string => {
                    const cstr = alloc.dupeSentinel(u8, val.obj.as(String).chars, 0) catch oom();
                    // bytes[0..@sizeOf(...)]: u8 -> *[N]u8
                    // @ptrCast(...): *[*]u8
                    const slot: *[*:0]u8 = @ptrCast(@alignCast(self.bytes[off..][0..@sizeOf(*[*:0]u8)]));
                    slot.* = cstr.ptr;
                },
                .array => self.writeValue(off, usize, @intFromPtr(val.obj.as(CArray).data.ptr)),
                .structure => {
                    const raw = val.obj.as(CStructure).bytes;
                    @memcpy(self.bytes[off..][0..raw.len], raw);
                },
                .pointer => {
                    const obj = val.obj;
                    const addr = switch (obj.kind) {
                        .pointer => switch (obj.as(Pointer).child.*) {
                            .int => |*i| @intFromPtr(i),
                            else => @panic("addressing anything else than an 'int' not yet implemented"),
                        },
                        .raw_pointer => @intFromPtr(obj.as(RawPointer).child),
                        else => unreachable,
                    };
                    self.writeValue(off, usize, addr);
                },
            }
        }

        // ffi_call can mutate 'avalue' on certain plateforms in case we pass
        // large structure arguments. It makes an internal copy of the structure
        // and makes 'avalue' slot points to the copy
        // We have to reset pointers ourselves
        for (self.offsets, 0..) |off, i| {
            self.avalues[i] = &self.bytes[off];
        }

        ffi.call(&self.cif, self.function, @ptrCast(self.rvalue), @ptrCast(self.avalues));

        return switch (self.return_type) {
            .void => null,
            .bool => .makeBool(self.readValue(u8) == @intFromBool(true)),
            .u8 => .makeInt(self.readValue(u8)),
            .int => .makeInt(self.readValue(c_int)),
            .uint => .makeInt(self.readValue(c_int)),
            .f32 => .makeFloat(self.readValue(f32)),
            .f64 => .makeFloat(self.readValue(f64)),
            .structure => {
                const return_struct = self.return_struct.?;
                var cstruct = Obj.allocate(vm, CStructure, return_struct.type_id);
                cstruct.parent = return_struct;
                cstruct.owned = true;
                const return_size = return_struct.ffi_type.*.size;
                cstruct.bytes = vm.gc_alloc.alloc(u8, return_size) catch oom();
                @memcpy(cstruct.bytes, self.rvalue[0..return_size]);

                return .makeObj(cstruct.asObj());
            },
            .array, .string, .enum_tag, .pointer => @panic("can't return those type from C function yet"),
        };
    }

    inline fn writeValue(self: *Self, offset: usize, T: type, value: T) void {
        @memcpy(self.bytes[offset..][0..@sizeOf(T)], std.mem.asBytes(&value));
    }

    inline fn readValue(self: *const Self, T: type) T {
        return @as(*T, @ptrCast(@alignCast(self.rvalue))).*;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deinit(self: *Self, allocator: Allocator) void {
        allocator.destroy(self);
    }
};

pub const CFn = struct {
    obj: Obj,
    name: []const u8,
    function: cffi.Fn,
    returns: bool,

    const Self = @This();

    pub fn create(allocator: Allocator, name: []const u8, function: cffi.Fn, returns: bool) *Self {
        const obj = Obj.allocateComptime(allocator, Self, undefined);
        obj.name = name;
        obj.function = function;
        obj.returns = returns;

        return obj;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deinit(self: *Self, allocator: Allocator) void {
        allocator.destroy(self);
    }
};

pub const ZigFn = struct {
    obj: Obj,
    name: []const u8,
    function: zffi.Fn,

    const Self = @This();

    pub fn create(allocator: Allocator, name: []const u8, function: zffi.Fn) *Self {
        const obj = Obj.allocateComptime(allocator, Self, undefined);
        obj.name = name;
        obj.function = function;

        return obj;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deinit(self: *Self, allocator: Allocator) void {
        allocator.destroy(self);
    }
};

pub const Structure = struct {
    obj: Obj,
    parent_index: usize,
    fields: []Value,

    const Self = @This();

    pub fn create(vm: *Vm, parent_index: usize) *Self {
        // Fields first for GC because other wise allocating fields after creation
        // of the instance may trigger GC in between
        const parent = vm.state.artifacts.get(.structure, parent_index);
        const alloc_fields = vm.gc_alloc.alloc(Value, parent.fields.len) catch oom();
        const obj = Obj.allocate(vm, Self, parent.type_id);

        obj.parent_index = parent_index;
        obj.fields = alloc_fields;

        if (options.log_gc) obj.asObj().log();

        return obj;
    }

    pub fn createComptime(alloc: Allocator, artifacts: *const Artifacts, parent_index: usize, fields: []Value) *Self {
        const parent = artifacts.get(.structure, parent_index);
        const obj = Obj.allocateComptime(alloc, Self, parent.type_id);
        obj.parent_index = parent_index;
        obj.fields = fields;

        return obj;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deepCopy(self: *Self, vm: *Vm) *Self {
        var obj = Self.create(vm, self.parent_index);
        vm.gc.pushTmpRoot(obj.asObj());
        defer vm.gc.popTmpRoot();

        // TODO: Still needed?
        obj.fields.len = 0;
        for (self.fields, 0..) |*field, i| {
            const value = field.deepCopy(vm);
            obj.fields.len += 1;
            obj.fields[i] = value;
        }

        return obj;
    }

    pub fn deinit(self: *Self, allocator: Allocator) void {
        allocator.free(self.fields);
        allocator.destroy(self);
    }
};

inline fn readValue(ptr: [*]u8, T: type) T {
    return @as(*const T, @ptrCast(@alignCast(ptr))).*;
}

fn readFfiValue(vm: *Vm, ptr: [*]u8, ty: ffi.Type, dup: bool, sym_index: ?usize) Value {
    return switch (ty) {
        .bool => .makeBool(readValue(ptr, u8) == @intFromBool(true)),
        .u8 => .makeInt(readValue(ptr, u8)),
        .int => .makeInt(readValue(ptr, c_int)),
        .uint => .makeInt(readValue(ptr, c_uint)),
        .f32 => .makeFloat(readValue(ptr, f32)),
        .structure => {
            const sym_type = vm.state.artifacts.get(.c_structure, sym_index.?);

            // Avoid pushing to tmp root
            const bytes = if (dup)
                vm.gc_alloc.dupe(u8, ptr[0..sym_type.ffi_type.*.size]) catch oom()
            else
                ptr[0..sym_type.ffi_type.*.size];

            var cstruct = Obj.allocate(vm, CStructure, undefined);
            cstruct.parent = sym_type;
            cstruct.bytes = bytes;
            cstruct.owned = dup;

            return .makeObj(cstruct.asObj());
        },
        else => @panic("type not yet supported in extern structure"),
    };
}

inline fn writeValue(ptr: [*]u8, T: type, value: T) void {
    @as(*T, @ptrCast(@alignCast(ptr))).* = value;
}

fn setFfiValue(ptr: [*]u8, ty: ffi.Type, value: Value) void {
    switch (ty) {
        .bool => writeValue(ptr, u8, @intCast(@intFromBool(value.bool))),
        .u8 => writeValue(ptr, u8, @intCast(value.int)),
        .int => writeValue(ptr, c_int, @intCast(value.int)),
        .uint => writeValue(ptr, c_uint, @intCast(value.int)),
        .f32 => writeValue(ptr, f32, @floatCast(value.float)),
        .pointer => {
            if (value == .null) {
                writeValue(ptr, usize, 0);
            } else {
                writeValue(ptr, usize, @intFromPtr(value.obj.as(RawPointer).child));
            }
        },
        .structure => @memcpy(ptr, value.obj.as(CStructure).bytes),
        else => @panic("type not yet supported in extern structure"),
    }
}

fn printFfiValue(
    ptr: [*]u8,
    ty: ffi.Type,
    index: usize,
    artifacts: *const Artifacts,
    writer: *Writer,
    structure: ?*const Artifacts.CStructure,
) void {
    errdefer oom();
    try switch (ty) {
        .bool => writer.print("{}", .{readValue(ptr, u8) == @intFromBool(true)}),
        .u8 => writer.print("{}", .{readValue(ptr, u8)}),
        .int => writer.print("{}", .{readValue(ptr, c_int)}),
        .uint => writer.print("{}", .{readValue(ptr, c_uint)}),
        .f32 => writer.print("{}", .{readValue(ptr, f32)}),
        .structure => {
            const sym_index = structure.?.field_structs.get(index).?;
            const sym_type = artifacts.get(.c_structure, sym_index);
            var cstruct = CStructure{
                .obj = .{ .kind = .fromType(CStructure), .next = null, .type_id = undefined },
                .parent = sym_type,
                .bytes = ptr[0..sym_type.ffi_type.*.size],
                .owned = false,
            };

            try cstruct.asObj().print(artifacts, writer);
        },
        .array => {
            @panic("TODO");
        },
        else => @panic("type not yet supported in printing ffi value"),
    };
}

pub const CStructure = struct {
    obj: Obj,
    bytes: []u8,
    parent: *const Artifacts.CStructure,
    owned: bool,

    const Self = @This();

    pub fn create(vm: *Vm, parent: *const Artifacts.CStructure, fields: []const Value) *Self {
        const obj = Obj.allocate(vm, Self, parent.type_id);
        obj.parent = parent;
        obj.bytes = vm.gc_alloc.alloc(u8, parent.ffi_type.*.size) catch oom();
        obj.owned = true;

        for (fields, 0..) |field, i| {
            obj.setField(i, field);
        }

        return obj;
    }

    pub fn createComptime(alloc: Allocator, parent: *const Artifacts.CStructure, fields: []const Value) *Self {
        const obj = Obj.allocateComptime(alloc, Self, parent.type_id);
        obj.parent = parent;
        obj.bytes = alloc.alloc(u8, parent.ffi_type.*.size) catch oom();
        obj.owned = true;

        for (fields, 0..) |field, i| {
            obj.setField(i, field);
        }

        return obj;
    }

    fn getPtrAndType(self: *const Self, index: usize) struct { ptr: [*]u8, ty: ffi.Type } {
        return .{
            .ptr = self.bytes.ptr + self.parent.offsets[index],
            .ty = self.parent.field_types[index],
        };
    }

    pub fn getField(self: *const Self, vm: *Vm, index: usize, dup: bool) Value {
        const info = self.getPtrAndType(index);
        const sym_index = if (info.ty == .structure)
            self.parent.field_structs.get(index).?
        else
            null;
        return readFfiValue(vm, info.ptr, info.ty, dup, sym_index);
    }

    pub fn logField(self: *const Self, index: usize, artifacts: *const Artifacts, writer: *Writer) void {
        const info = self.getPtrAndType(index);
        printFfiValue(info.ptr, info.ty, index, artifacts, writer, self.parent);
    }

    pub fn setField(self: *Self, index: usize, value: Value) void {
        const info = self.getPtrAndType(index);
        setFfiValue(info.ptr, info.ty, value);
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deepCopy(self: *Self, vm: *Vm) *Self {
        const bytes = vm.gc_alloc.alloc(u8, self.parent.ffi_type.*.size) catch oom();
        var obj = Obj.allocate(vm, Self, self.obj.type_id);
        obj.parent = self.parent;
        obj.bytes = bytes;
        obj.owned = true;
        @memcpy(obj.bytes, self.bytes);

        return obj;
    }

    pub fn deinit(self: *Self, allocator: Allocator) void {
        if (self.owned) {
            allocator.free(self.bytes);
        }

        allocator.destroy(self);
    }
};

pub const Enum = struct {
    obj: Obj,
    parent: *const Artifacts.Enum,
    tag_id: u8,
    payload: i64,

    const Self = @This();

    /// Creates an enum instance
    pub fn create(allocator: Allocator, parent: *const Artifacts.Enum, tag_id: u8) *Self {
        const obj = Obj.allocateComptime(allocator, Self, parent.type_id);
        obj.parent = parent;
        obj.tag_id = tag_id;
        obj.payload = parent.discriminants[tag_id];
        obj.obj.type_id = parent.type_id;

        return obj;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deinit(self: *Self, vm: *Vm) void {
        vm.gc_alloc.destroy(self);
    }
};

pub const Union = struct {
    obj: Obj,
    parent: *const Artifacts.Union,
    tag_id: u8,
    payload: Value,

    const Self = @This();

    /// Creates a compile time constant that is a naked enum field
    pub fn create(vm: *Vm, parent: *const Artifacts.Union, tag_id: u8, payload: Value) *Self {
        vm.gc.pushTmpBuf(&.{payload});
        defer vm.gc.popTmpBuf();

        const obj = Obj.allocate(vm, Self, parent.type_id);
        obj.parent = parent;
        obj.tag_id = tag_id;
        obj.payload = payload;
        obj.obj.kind = if (parent.is_err) .@"error" else .@"union";
        obj.obj.type_id = parent.type_id;

        return obj;
    }

    /// Creates a compile time constant that is a naked union field
    pub fn createComptime(allocator: Allocator, parent: *const Artifacts.Union, tag_id: u8, payload: Value) *Self {
        const obj = Obj.allocateComptime(allocator, Self, parent.type_id);
        obj.parent = parent;
        obj.tag_id = tag_id;
        obj.payload = payload;
        obj.obj.kind = if (parent.is_err) .@"error" else .@"union";
        obj.obj.type_id = parent.type_id;

        return obj;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deinit(self: *Self, vm: *Vm) void {
        vm.gc_alloc.destroy(self);
    }

    pub fn deepCopy(self: *Self, vm: *Vm) *Self {
        return create(vm, self.parent, self.tag_id, self.payload);
    }
};

pub const Iterator = struct {
    obj: Obj,
    parent: ?Value,
    ptr: *anyopaque,
    vtable: *const VTable,
    count: i64,

    const Self = @This();
    pub const VTable = struct {
        nextFn: *const fn (*anyopaque, *Vm) Value,
        deinitFn: *const fn (*anyopaque, Allocator) void,
    };

    pub fn create(vm: *Vm, ptr: *anyopaque, vtable: *const VTable, parent: ?Value) *Self {
        const obj = Obj.allocate(vm, Self, undefined);
        obj.ptr = ptr;
        obj.parent = parent;
        obj.vtable = vtable;
        obj.count = 0;

        if (options.log_gc) std.debug.print("<iterator>\n", .{});

        return obj;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deinit(self: *Self, allocator: Allocator) void {
        self.vtable.deinitFn(self.ptr, allocator);
        allocator.destroy(self);
    }

    pub fn next(self: *Self, vm: *Vm) Value {
        return self.vtable.nextFn(self.ptr, vm);
    }

    pub fn nextWithIndex(self: *Self, vm: *Vm) struct { i64, Value } {
        defer self.count += 1;
        return .{ self.count, self.vtable.nextFn(self.ptr, vm) };
    }
};

pub const ArrIterator = struct {
    values: []Value,
    index: usize,

    const Self = @This();

    pub fn create(vm: *Vm, parent: Value) *Obj {
        var self: *Self = vm.gc_alloc.create(Self) catch oom();
        self.values = parent.obj.as(Array).values;
        self.index = 0;

        return self.iterator(vm, parent).asObj();
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn next(self: *anyopaque, vm: *Vm) Value {
        const s: *Self = @ptrCast(@alignCast(self));
        if (s.index == s.values.len) {
            return .null;
        }

        defer s.index += 1;
        return s.values[s.index].deepCopy(vm);
    }

    pub fn deinit(self: *anyopaque, allocator: Allocator) void {
        const s: *Self = @ptrCast(@alignCast(self));
        allocator.destroy(s);
    }

    pub fn iterator(self: *Self, vm: *Vm, parent: Value) *Iterator {
        return Iterator.create(vm, self, &.{
            .nextFn = next,
            .deinitFn = deinit,
        }, parent);
    }
};

pub const ArrPtrIterator = struct {
    values: []Value,
    index: usize,

    const Self = @This();

    // When creating a pointer iterator 'for x in *arr {}', it gets a pointer
    // to 'arr' onto the stack (avoiding a copy btw), so we have to access
    // pointer's child
    pub fn create(vm: *Vm, parent: Value) *Obj {
        var self: *Self = vm.gc_alloc.create(Self) catch oom();
        self.values = parent.obj.as(Array).values;
        self.index = 0;

        return self.iterator(vm, parent).asObj();
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn next(self: *anyopaque, vm: *Vm) Value {
        const s: *Self = @ptrCast(@alignCast(self));
        if (s.index == s.values.len) {
            return .null;
        }

        defer s.index += 1;
        return .makeObj(Pointer.create(vm, &s.values[s.index]).asObj());
    }

    pub fn deinit(self: *anyopaque, allocator: Allocator) void {
        const s: *Self = @ptrCast(@alignCast(self));
        allocator.destroy(s);
    }

    pub fn iterator(self: *Self, vm: *Vm, parent: Value) *Iterator {
        return Iterator.create(vm, self, &.{
            .nextFn = next,
            .deinitFn = deinit,
        }, parent);
    }
};

pub const StrIterator = struct {
    string: *String,
    index: usize,

    const Self = @This();
    pub const empty: Self = .{ .string = undefined, .index = 0 };

    pub fn create(vm: *Vm, string: *String) *Obj {
        var self: *Self = vm.gc_alloc.create(Self) catch oom();
        self.string = string;
        self.index = 0;

        return self.iterator(vm).asObj();
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn next(self: *anyopaque, vm: *Vm) Value {
        const s: *Self = @ptrCast(@alignCast(self));
        if (s.index == s.string.chars.len) {
            return .null;
        }

        defer s.index += 1;
        return .makeObj(Obj.String.takeCopy(vm, &.{s.string.chars[s.index]}).asObj());
    }

    pub fn deinit(self: *anyopaque, allocator: Allocator) void {
        const s: *Self = @ptrCast(@alignCast(self));
        allocator.destroy(s);
    }

    pub fn iterator(self: *Self, vm: *Vm) *Iterator {
        return Iterator.create(vm, self, &.{
            .nextFn = next,
            .deinitFn = deinit,
        }, null);
    }
};

pub const RangeIterator = struct {
    obj: Obj,
    end: i64,
    current: i64,
    incr: i64,

    const Self = @This();

    pub fn create(vm: *Vm, range: Value.Range) *Obj {
        var self: *Self = vm.gc_alloc.create(Self) catch oom();
        self.end = range.end;
        self.current = range.start;
        self.incr = if (range.start < range.end) 1 else -1;

        return self.iterator(vm).asObj();
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn next(self: *anyopaque, _: *Vm) Value {
        const s: *Self = @ptrCast(@alignCast(self));
        if (s.current == s.end) {
            return .null;
        }

        defer s.current += s.incr;
        return .makeInt(s.current);
    }

    pub fn deinit(self: *anyopaque, allocator: Allocator) void {
        const s: *Self = @ptrCast(@alignCast(self));
        allocator.destroy(s);
    }

    pub fn iterator(self: *Self, vm: *Vm) *Iterator {
        return Iterator.create(vm, self, &.{
            .nextFn = next,
            .deinitFn = deinit,
        }, null);
    }
};

pub const ZigStructure = struct {
    obj: Obj,
    name: []const u8,
    child: *anyopaque,
    vtable: *const zffi.VTable,

    const Self = @This();

    pub fn create(vm: *Vm, name: []const u8, child: *anyopaque, vtable: *const zffi.VTable) *Self {
        // Fields first for GC because other wise allocating fields after creation
        // of the instance may trigger GC in between
        const obj = Obj.allocate(vm, Self, undefined);
        obj.name = name;
        obj.child = child;
        obj.vtable = vtable;

        return obj;
    }

    pub fn getField(self: *Self, vm: *Vm, index: usize) Value {
        return self.vtable.get_field(self.child, vm, index);
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deinit(self: *Self, vm: *Vm) void {
        self.vtable.deinit_fn(self.child, vm);
        vm.gc_alloc.destroy(self);
    }
};

pub const TraitObj = struct {
    obj: Obj,
    data: *Obj,
    vtable: *const Artifacts.VTable,

    const Self = @This();

    pub fn create(vm: *Vm, data: *Obj, vtable: *const Artifacts.VTable) *Self {
        const obj = Obj.allocate(vm, Self, undefined);
        obj.data = data;
        obj.vtable = vtable;

        return obj;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deinit(self: *Self, vm: *Vm) void {
        vm.gc_alloc.destroy(self);
    }
};

pub const Pointer = struct {
    obj: Obj,
    child: *Value,

    const Self = @This();

    pub fn create(vm: *Vm, child: *Value) *Self {
        const obj = Obj.allocate(vm, Self, undefined);
        obj.child = child;

        return obj;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deinit(self: *Self, vm: *Vm) void {
        vm.gc_alloc.destroy(self);
    }
};

pub const RawPointer = struct {
    obj: Obj,
    child: ?*anyopaque,

    const Self = @This();

    pub fn create(vm: *Vm, child: ?*anyopaque) *Self {
        const obj = Obj.allocate(vm, Self, undefined);
        obj.child = child;

        return obj;
    }

    pub fn createComptime(alloc: Allocator, child: ?*anyopaque) *Self {
        const obj = Obj.allocateComptime(alloc, Self, undefined);
        obj.child = child;

        return obj;
    }

    pub fn asObj(self: *Self) *Obj {
        return &self.obj;
    }

    pub fn deinit(self: *Self, vm: *Vm) void {
        vm.gc_alloc.destroy(self);
    }
};

pub fn deepCopy(self: *Obj, vm: *Vm) *Obj {
    return switch (self.kind) {
        .array => self.as(Array).deepCopy(vm).asObj(),
        .c_array => self.as(CArray).deepCopy(vm).asObj(),
        .@"error", .@"union" => self.as(Union).deepCopy(vm).asObj(),
        .structure => self.as(Structure).deepCopy(vm).asObj(),
        .c_structure => self.as(CStructure).deepCopy(vm).asObj(),
        // Immutable, shallow copy ok
        .box,
        .closure,
        .@"enum",
        .function,
        .iterator,
        .ffi_function,
        .c_function,
        .zig_function,
        .zig_structure,
        .string,
        .trait_obj,
        .pointer,
        .raw_pointer,
        => self,
    };
}

pub fn destroy(self: *Obj, vm: *Vm) void {
    switch (self.kind) {
        .array => self.as(Array).deinit(vm),
        .c_array => self.as(CArray).deinit(vm),
        .box => self.as(Box).deinit(vm),
        .closure => self.as(Closure).deinit(vm),
        .@"enum" => self.as(Enum).deinit(vm),
        .function => {
            const function = self.as(Function);
            function.deinit(vm);
        },
        .ffi_function => {
            const function = self.as(FfiFn);
            function.deinit(vm.gc_alloc);
        },
        .c_function => {
            const function = self.as(CFn);
            function.deinit(vm.gc_alloc);
        },
        .zig_function => {
            const function = self.as(ZigFn);
            function.deinit(vm.gc_alloc);
        },
        .iterator => {
            const iterator = self.as(Iterator);
            iterator.deinit(vm.gc_alloc);
        },
        .pointer => self.as(Pointer).deinit(vm),
        .raw_pointer => self.as(RawPointer).deinit(vm),
        .string => self.as(String).deinit(vm.gc_alloc),
        .structure => {
            const instance = self.as(Structure);
            instance.deinit(vm.gc_alloc);
        },
        .c_structure => {
            const object = self.as(CStructure);
            object.deinit(vm.gc_alloc);
        },
        .zig_structure => {
            const object = self.as(ZigStructure);
            object.deinit(vm);
        },
        .trait_obj => self.as(TraitObj).deinit(vm),
        .@"error", .@"union" => self.as(Union).deinit(vm),
    }
}

pub fn print(self: *Obj, artifacts: *const Artifacts, writer: *Writer) Writer.Error!void {
    switch (self.kind) {
        .array => {
            const array = self.as(Array);
            try writer.writeAll("[");
            for (array.values, 0..) |val, i| {
                val.print(artifacts, writer);
                if (i < array.values.len - 1) try writer.writeAll(", ");
            }
            try writer.writeAll("]");
        },
        .c_array => {
            const array = self.as(CArray);
            try writer.writeAll("[");
            for (0..array.count) |i| {
                array.logValue(i, artifacts, writer);
                if (i < array.count - 1) try writer.writeAll(", ");
            }
            try writer.writeAll("]");
        },
        .box => {
            const box = self.as(Box);
            if (comptime @import("builtin").mode == .debug) {
                try writer.writeAll("Box ");
            }
            box.value.print(artifacts, writer);
        },
        .closure => {
            const closure = self.as(Closure);

            if (comptime @import("builtin").mode == .debug) {
                try writer.print("<closure {s}>", .{closure.function.name});
            } else {
                try writer.print("<fn {s}>", .{closure.function.name});
            }
        },
        .@"enum" => {
            const instance = self.as(Enum);
            try writer.print("{s}.{s}", .{
                instance.parent.name,
                instance.parent.tags[instance.tag_id],
            });
        },
        .function => {
            const function = self.as(Function);
            try writer.print("<function {s}>", .{function.name});
        },
        .ffi_function => try writer.print("<ffi function {s}>", .{self.as(FfiFn).name}),
        .c_function => try writer.print("<c function {s}>", .{self.as(CFn).name}),
        .zig_function => try writer.print("<zig function {s}>", .{self.as(ZigFn).name}),
        .iterator => try writer.writeAll("<iterator>"),
        .pointer => try writer.print("<pointer 0x{x}>", .{@intFromPtr(self.as(Pointer).child)}),
        .raw_pointer => try writer.print("<raw pointer 0x{x}>", .{@intFromPtr(self.as(RawPointer).child)}),
        .string => try writer.print("{s}", .{self.as(String).chars}),
        .structure => {
            const structure = self.as(Structure);
            const parent = artifacts.get(.structure, structure.parent_index);

            if (parent.fields.len == 0) {
                try writer.print("{s}{{}}", .{parent.name});
            } else {
                try writer.print("{s}{{ ", .{parent.name});
                for (structure.fields, 0..) |f, i| {
                    try writer.print("{s} = ", .{parent.fields[i]});
                    f.print(artifacts, writer);
                    if (i < structure.fields.len - 1) try writer.writeAll(", ");
                }
                try writer.writeAll(" }");
            }
        },
        .c_structure => {
            const cstruct = self.as(CStructure);
            const parent = cstruct.parent;

            if (parent.field_types.len == 0) {
                try writer.print("{s}{{}}", .{parent.name});
            } else {
                try writer.print("{s}{{ ", .{parent.name});
                for (0..parent.field_types.len) |i| {
                    try writer.print("{s} = ", .{parent.field_names[i]});
                    cstruct.logField(i, artifacts, writer);
                    if (i < parent.field_types.len - 1) try writer.writeAll(", ");
                }
                try writer.writeAll(" }");
            }
        },
        .zig_structure => try writer.print("<zig structure {s}>", .{self.as(ZigStructure).name}),
        .trait_obj => try writer.print("<trait obj {s}>", .{self.as(TraitObj).vtable.name}),
        .@"union", .@"error" => {
            const instance = self.as(Union);
            try writer.print("{s}.{s}", .{
                instance.parent.name,
                instance.parent.tags[instance.tag_id],
            });
        },
    }
}

pub fn log(self: *Obj) void {
    switch (self.kind) {
        .array => std.debug.print("<array>", .{}),
        .box => std.debug.print("box", .{}),
        .closure => std.debug.print("<closure {s}>", .{self.as(Closure).function.name}),
        .@"enum", .@"error" => std.debug.print(
            "<{s} {s}>",
            .{ if (self.kind == .@"error") "error" else "enum", self.as(Enum).parent.name },
        ),
        .function => std.debug.print("<function {s}>", .{self.as(Function).name}),
        .structure => std.debug.print("<structure {s}>", .{self.as(Structure).parent_index.name}),
        .iterator => std.debug.print("<iterator>", .{}),
        .ffi_function => std.debug.print("<c function {s}>", .{self.as(FfiFn).name}),
        .zig_function => std.debug.print("<zig function {s}>", .{self.as(ZigFn).name}),
        .zig_structure => std.debug.print("<zig structure {s}>", .{self.as(ZigStructure).name}),
        .pointer => std.debug.print("<pointer 0x{x}>", .{@intFromPtr(self.as(Pointer).child)}),
        .string => std.debug.print("{s}", .{self.as(String).chars}),
        .trait_obj => std.debug.print("<trait obj {s}>", .{self.as(TraitObj).vtable.name}),
        .@"union" => std.debug.print("<union {s}>", .{self.as(Enum).parent.name}),
    }
}
