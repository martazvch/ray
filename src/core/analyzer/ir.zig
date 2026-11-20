const std = @import("std");
const TagLit = @import("ConstantInterner.zig").Constant.TagLit;
const ConstIdx = @import("ConstantInterner.zig").ConstIdx;
const ModIndex = @import("../pipeline/ModuleManager.zig").Index;
const Language = @import("types.zig").Language;
const ffi = @import("ffi");

pub const Scope = enum {
    global,
    local,
    /// Function parameter
    param,
    /// For loop iterated value
    iter,
};
pub const Type = enum(u2) { float, int };

pub const Index = usize;

pub const TypeId = @import("types.zig").TypeId;
pub const CallKind = @import("types.zig").Type.Function.Kind;
pub const SymbolIndex = usize;

pub const Instruction = struct {
    data: Data,
    offset: usize,

    pub const Data = union(enum) {
        array: Array,
        assignment: Assignment,
        binop: Binop,
        block: Block,
        box: Index,
        bound_method: BoundMethod,
        @"break": Break,
        call: Call,
        c_array: CArray,
        @"continue": Continue,
        constant: Constant,
        deref: Index,
        discard: Index,
        enum_decl: EnumDecl,
        enum_tag: Index,
        fail: Return,
        field: Field,
        fn_decl: FnDecl,
        cfn_decl: CFnDecl,
        for_loop: For,
        identifier: Variable,
        @"if": If,
        in: In,
        indexing: Indexing,
        arr_to_slice: Index,
        int_to_float: Index,
        load_symbol: LoadSymbol,
        match: Match,
        match_type: MatchType,
        multiple_decls: []const Index,
        obj_func: ObjFn,
        pat_nullable: Index,
        pointer: Pointer,
        pop: Index,
        range: Range,
        raw_ptr: Index,
        @"return": Return,
        string_interp: StringInterp,
        struct_decl: StructDecl,
        cstruct_decl: CStructDecl,
        struct_literal: StructLiteral,
        trait_decl: TraitDecl,
        trait_obj: TraitObj,
        trap: Trap,
        unary: Unary,
        unbox: Index,
        union_constr: UnionConstr,
        union_decl: UnionDecl,
        union_tag: Index,
        union_unwrap: UnionUnwrap,
        var_decl: VarDecl,
        @"while": While,

        /// Used by 'use' and 'defer' statements as they don't produce any instructions
        noop,
    };

    pub const Binop = struct {
        lhs: Index,
        rhs: Index,
        op: Op,

        pub const Op = enum {
            add_float,
            add_int,
            add_str,
            @"and",
            binary_and,
            binary_or,
            binary_xor,
            bang_bang,
            div_float,
            div_int,
            eq_bool,
            eq_float,
            eq_int,
            eq_null,
            eq_ptr,
            eq_str,
            ge_float,
            ge_int,
            gt_float,
            gt_int,
            le_float,
            le_int,
            lt_float,
            lt_int,
            mod_float,
            mod_int,
            mul_float,
            mul_int,
            mul_str,
            ne_bool,
            ne_float,
            ne_int,
            ne_null,
            ne_ptr,
            ne_str,
            @"or",
            question_mark_question_mark,
            shift_left,
            shift_right,
            sub_float,
            sub_int,
        };
    };

    pub const Array = struct {
        values: []const Index,
        type_id: TypeId,
    };
    pub const Assignment = struct {
        assigne: Index,
        value: Index,
    };
    pub const Block = struct {
        instrs: []const Index,
        pop_count: u8,
        is_expr: bool,
    };
    pub const BoundMethod = struct {
        structure: Index,
        index: usize,
        /// Self parameter was a pointer
        self_ptr: bool,
    };
    pub const Break = struct { instr: ?Index, depth: usize, pop_count: usize };
    pub const Call = struct {
        callee: Index,
        args: []const Arg,
        module: ModIndex,
        kind: CallKind,
    };
    pub const CArray = struct {
        value: Index,
        elem_type: ffi.Type,
    };
    pub const Arg = union(enum) {
        instr: Index,
        default: struct {
            constant: ConstIdx,
            module: ModIndex,
        },
    };
    pub const Continue = struct {
        depth: usize,
        pop_count: usize,
    };
    pub const Constant = struct {
        index: ConstIdx,
    };
    pub const EnumDecl = struct {
        name: usize,
        tags: []const []const u8,
        discriminants: []const i64,
        sym_index: SymbolIndex,
        type_id: TypeId,
        functions: []const Index,
        traits: []const Trait,
    };
    pub const Field = struct {
        structure: Index,
        index: usize,
        kind: Kind,

        pub const Kind = enum { ray, zig, c, function, virtual };
    };
    pub const FnDecl = struct {
        sym_index: SymbolIndex,
        type_id: TypeId,
        name: ?usize,
        body: []const Index,
        defaults: []const Index,
        captures: []const Capture,
        returns: bool,

        pub const Capture = struct { index: usize, local: bool };
    };
    pub const CFnDecl = struct {
        func: ffi.Fn,
        sym_index: SymbolIndex,
        type_id: TypeId,
        name: usize,
        param_types: []const ffi.Type,
        return_type: ffi.Type,
        /// In case the function returns a structure, we need information
        /// about it to be able to assign layout when on stack
        return_struct: ?LoadSymbol,
    };
    pub const For = struct {
        expr: Index,
        body: Index,
        kind: Kind,
        use_index: bool,

        pub const Kind = enum { array, array_ptr, str, range };
    };
    pub const Indexing = struct {
        expr: Index,
        index: Index,
        kind: Kind,
        index_kind: IndexKind,

        pub const Kind = enum { array, c_array, slice, str };
        pub const IndexKind = enum { scalar, range };
    };
    pub const If = struct {
        cond: Index,
        then: Index,
        @"else": ?Index,
    };
    pub const In = struct {
        needle: Index,
        haystack: Index,
        kind: Kind,

        pub const Kind = enum { array, range, string };
    };
    pub const LoadSymbol = struct {
        symbol: u8,
        module: ModIndex,
        lang: Language = .ray,
    };
    pub const Match = struct {
        expr: Index,
        arms: []const Arm,
        wildcard: ?Index,
        is_expr: bool,
        kind: Kind,

        pub const Arm = struct { expr: Index, body: Index };
        pub const Kind = enum { bool, float, int, @"enum", string, @"union" };
    };
    pub const MatchType = struct {
        expr: Index,
        arms: []const Arm,
        wildcard: ?Index,
        is_expr: bool,

        pub const Arm = struct {
            type_id: TypeId,
            body: Index,
            kind: Kind,

            pub const Kind = enum { int, float, bool, str, obj };
        };
    };
    pub const ObjFn = struct {
        obj: Index,
        fn_index: usize,
        kind: Kind,

        pub const Kind = enum { array, c_array, slice, string };
    };
    pub const Range = struct {
        start: ?Index,
        end: ?Index,
    };
    pub const Pointer = Index;
    pub const Return = struct {
        value: ?Index,
    };
    pub const StringInterp = struct {
        literals: []const ConstIdx,
        exprs: []const Index,
    };
    pub const StructDecl = struct {
        name: usize,
        sym_index: SymbolIndex,
        type_id: TypeId,
        fields: []const []const u8,
        default_fields: []const Index,
        functions: []const Index,
        traits: []const Trait,
    };
    pub const CStructDecl = struct {
        name: usize,
        sym_index: SymbolIndex,
        type_id: TypeId,
        field_names: []const []const u8,
        field_types: []ffi.Type,
        /// Map of all fields that are an extern structure
        field_structs: FieldStructs,

        /// Key is field index
        pub const FieldStructs = std.AutoHashMapUnmanaged(usize, LoadSymbol);
    };
    pub const StructLiteral = struct {
        structure: LoadSymbol,
        values: []const Arg,
        lang: Language,
    };
    pub const TraitDecl = struct {
        name: usize,
        sym_index: SymbolIndex,
        type_id: TypeId,
        functions: []const Index,
    };
    pub const TraitObj = struct {
        variable: Index,
        vtable_index: usize,
    };
    pub const Trait = struct {
        name: usize,
        vtable_index: usize,
        funcs: []const TraitFn,

        pub const TraitFn = struct {
            index: usize,
            func: union(enum) {
                compiled: struct {
                    sym_index: SymbolIndex,
                    mod_index: ?ModIndex,
                },
                instr: Index,
            },
        };
    };
    pub const Trap = struct {
        lhs: Index,
        rhs: Index,
        kind: Kind,

        pub const Kind = enum { expr, match, match_is };
    };
    pub const Unary = struct {
        op: Op,
        typ: Type,
        instr: Index,

        pub const Op = enum { minus, bang, tilde };
    };
    pub const UnionDecl = struct {
        name: usize,
        tags: []const []const u8,
        sym_index: SymbolIndex,
        type_id: TypeId,
        functions: []const Index,
        traits: []const Trait,
        is_err: bool,
    };
    pub const UnionConstr = struct {
        tag_lit: TagLit,
        arg: Index,
    };
    pub const UnionUnwrap = struct {
        @"union": usize,
        tag_index: usize,
    };
    pub const VarDecl = struct {
        box: bool,
        variable: Variable,
        value: ?Index,
    };
    pub const Variable = struct {
        index: u64,
        kind: Kind,

        pub const Kind = union(enum) {
            /// Duplicate variables that aren't constant and whose type is heap
            local: struct { duplicate: bool },
            global: struct { module: ModIndex },
        };
    };
    pub const While = struct { cond: Index, body: Index };
};
