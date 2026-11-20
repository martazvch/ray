const std = @import("std");
const Allocator = std.mem.Allocator;
const ArrayList = std.ArrayList;
const oom = @import("misc").oom;

code: ArrayList(u8),
offsets: ArrayList(usize),

const Self = @This();
pub const empty: Self = .{ .code = .empty, .offsets = .empty };

pub fn deinit(self: *Self, allocator: Allocator) void {
    self.code.deinit(allocator);
    self.offsets.deinit(allocator);
}

pub fn writeOp(self: *Self, allocator: Allocator, op: OpCode, offset: usize) void {
    errdefer oom();
    try self.code.append(allocator, @backingInt(op));
    try self.offsets.append(allocator, offset);
}

pub fn writeByte(self: *Self, allocator: Allocator, byte: u8, offset: usize) void {
    errdefer oom();
    try self.code.append(allocator, byte);
    try self.offsets.append(allocator, offset);
}

pub const OpCode = enum(u8) {
    add_int,
    add_float,
    array_new,
    array_set,
    c_array_set,
    c_array,
    arr_to_slice,

    binary_and,
    binary_or,
    binary_xor,
    binary_neg,
    shift_left,
    shift_right,

    bound_method,
    box,

    /// Calls a ray function
    call,
    /// Calls a libffi function
    call_ffi,
    /// Calls an embedded c function
    call_c,
    /// Calls an embedded Zig function
    call_zig,
    /// Runtime calling convention dispatch
    call_dyn,
    /// Calling a virtual function on a trait object
    call_virtual,
    /// Calls a method on an array
    call_array,
    /// Calls a method on a c array
    call_c_array,
    /// Calls a method on a string
    call_string,

    closure,
    deref,
    div_float,
    div_int,
    dup,
    eq_bool,
    eq_float,
    eq_int,
    eq_null,
    eq_ptr,
    eq_str,
    exit_repl,
    fallback_err,
    fallback_opt,
    ge_float,
    ge_int,
    get_capt_frame,
    get_capt_local,
    get_field,
    get_field_dup,
    get_field_zig,
    get_field_c,
    get_field_c_dup,
    get_global,
    get_global_dup,
    get_local,
    get_local_dup,
    get_enum_tag,
    get_union_tag,
    gt_float,
    gt_int,

    index_arr,
    index_c_arr,
    index_range_arr,
    index_range_c_arr,
    index_arr_dup,
    index_str,
    index_range_str,

    in_array,
    in_range,
    in_str,
    int_to_float,
    is_bool,
    is_float,
    is_int,
    is_str,
    is_type,

    iter_new_arr,
    iter_new_arr_ptr,
    iter_new_range,
    iter_new_str,
    iter_next,
    iter_next_index,

    jump,
    jump_false,
    jump_true,
    jump_no_err,
    jump_null,
    le_int,
    le_float,
    lt_int,
    lt_float,
    load_blk_val,
    load_const,
    load_fn,
    load_fn_zig,
    loop,
    mod_float,
    mod_int,
    mul_float,
    mul_int,
    ne_bool,
    ne_float,
    ne_int,
    ne_null,
    ne_null_push,
    ne_ptr,
    ne_str,
    neg_float,
    neg_int,
    not,
    pop,
    pop2,
    pop3,
    popn,
    ptr_array_item,
    ptr_local,
    ptr_global,
    ptr_field,
    ptr_store,
    push_false,
    push_null,
    push_true,
    range_new,
    range_new_no_start,
    range_new_no_end,
    raw_ptr,
    ret,
    ret_naked,
    set_field,
    set_field_c,
    set_global,
    set_local,
    set_local_box,
    slice_arr,
    slice_c_arr,
    store_blk_val,
    str_cat,
    str_mul,
    string_interp,
    struct_lit,
    struct_lit_c,
    struct_lit_zig,
    sub_float,
    sub_int,
    trait_obj,
    union_constr,
    union_unwrap,
    swap_pop,
    unbox,
    wide,
};
