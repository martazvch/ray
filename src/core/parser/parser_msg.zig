const Writer = @import("std").Io.Writer;

pub const ParserMsg = union(enum) {
    already_in_extern,
    array_type_not_c_ident: struct { found: []const u8 },
    cant_chain_op,
    default_value_self,
    empty_error_set,
    implicit_select_non_ident,
    empty_string_interp,
    err_type_not_ident,
    expect_brace_end_container: struct { kind: []const u8 },
    expect_brace_after: struct { what: []const u8, kind: []const u8 },
    expect_arrow_before_arm_body,
    expect_arrow_before_fn_type,
    expect_arrow_or_brace_before_arm_body,
    expect_brace_before: struct { what: []const u8 },
    expect_block_or_do: struct { what: []const u8 },
    expect_closing_pipe,
    expect_comma_array_values,
    expect_equal_struct_lit,
    expect_equal_enum_discr,
    expect_expr: struct { found: []const u8 },
    expect_extern_lib_name,
    expect_field_type_or_default,
    expect_fn_end_container: struct { kind: []const u8 },
    expect_fn_name,
    expect_identifier_for_binding,
    expect_in,
    expect_name: struct { name: []const u8 },
    expect_name_after_dot,
    expect_new_line,
    expect_new_line_pm_arm,
    expect_paren_after_fn_args,
    expect_paren_after_fn_name,
    expect_paren_after_fn_params,
    expect_ternary_colon,
    extern_fn_has_body,
    extern_sym_has_decl: struct {
        name: []const u8,
        sym: enum { @"enum", structure },
        decl: enum { functions, traits },
    },
    invalid_extern,
    import_alias_with_items,
    invalid_discard,
    invalid_module_path,
    invalid_struct_literal,
    match_duplicate_wildcard,
    match_wildcard_not_last,
    missing_array_close_bracket,
    missing_array_access_close_bracket,
    missing_brace_items_import,
    missing_bracket_array_type,
    missing_comma_after_field,
    missing_fn_param_type,
    missing_paren_array_type,
    non_ident_tag_name,
    non_ident_in_type,
    non_ident_alias,
    non_ident_label,
    parapoly_extern_fn,
    parapoly_parametric_return,
    positional_after_default_param,
    range_both_null,
    self_as_non_first_param,
    struct_lit_non_ident_field,
    too_many_fn_args: struct { what: []const u8 },
    trait_impl_trait,
    trap_no_block_after_binding,
    trap_no_ident_or_match,
    typed_self,
    unclosed_brace,
    unclosed_paren,
    unknow_char_escape: struct { found: []const u8 },
    wrong_value_count_var_decl: struct { expect: usize },

    const Self = @This();

    pub fn getMsg(self: Self, writer: *Writer) !void {
        try switch (self) {
            .already_in_extern => writer.writeAll("already in an 'extern' context"),
            .array_type_not_c_ident => writer.writeAll("wrong array type syntax"),
            .cant_chain_op => writer.writeAll("can't chain this operator"),
            .default_value_self => writer.writeAll("can't assign a default value to 'self'"),
            .empty_error_set => writer.writeAll("error set can't be empty"),
            .implicit_select_non_ident => writer.writeAll("expect an identifier for implicit selector syntax"),
            .empty_string_interp => writer.writeAll("empty string interpolation value"),
            .err_type_not_ident => writer.writeAll("expect identifier when parsing error types"),
            .expect_arrow_before_fn_type => writer.writeAll("expect arrow '->' before function type"),
            .expect_arrow_before_arm_body => writer.writeAll("expect arrow '=>' before pattern matching arm's body"),
            .expect_arrow_or_brace_before_arm_body => writer.writeAll("expect arrow '=>' or '{' before pattern matching arm's body"),
            .expect_block_or_do => |e| writer.print("expect a block or 'do' after '{s}' condition", .{e.what}),
            .expect_brace_end_container => |e| writer.print("expect closing brace after {s}'s body", .{e.kind}),
            .expect_brace_after => |e| writer.print("expect {s} brace after {s}", .{ e.kind, e.what }),
            .expect_brace_before => |e| writer.print("expect opening brace before {s}'s body", .{e.what}),
            .expect_closing_pipe => writer.writeAll("expect closing '|' after closure's parameters list"),
            .expect_comma_array_values => writer.writeAll("expect a ',' between array values"),
            .expect_equal_struct_lit => writer.writeAll("expect either '=' or '}' in structure literal field value"),
            .expect_equal_enum_discr => writer.writeAll("expect '=' before tag's value or nothing"),
            .expect_expr => |e| writer.print("expected expression, found \"{s}\"", .{e.found}),
            .expect_extern_lib_name => writer.writeAll("expect external library's name"),
            .expect_field_type_or_default => writer.writeAll("structure fileds must be typed or have a default value"),
            .expect_fn_end_container => writer.writeAll("expect functions declaration or nothing"),
            .expect_fn_name => writer.writeAll("expect function's name"),
            .expect_identifier_for_binding => writer.writeAll("expect an identifier to bind the current value of the loop"),
            .expect_in => writer.writeAll("expect 'in' keyword to declare the 'for' loop"),
            .expect_name => |e| writer.print("expect {s}'s name", .{e.name}),
            .expect_name_after_dot => writer.writeAll("expect field name after dot"),
            .expect_new_line => writer.writeAll("expect new line after statement"),
            .expect_new_line_pm_arm => writer.writeAll("expect new line after each arm of pattern matching"),
            .expect_paren_after_fn_args => writer.writeAll("expect closing parenthesis ')' after function's arguments"),
            .expect_paren_after_fn_name => writer.writeAll("expect opening parenthesis '(' after function's name"),
            .expect_paren_after_fn_params => writer.writeAll("expect closing parenthesis ')' after function's parameters"),
            .expect_ternary_colon => writer.writeAll("expect a ':' after 'then' branch of ternary expression"),
            .extern_fn_has_body => writer.writeAll("unexpected extern function's body"),
            .extern_sym_has_decl => |e| writer.print("extern {t} '{s}' has {t} declarations", .{ e.sym, e.name, e.decl }),
            .invalid_extern => writer.writeAll("can only declare extern functions, enums and structures"),
            .import_alias_with_items => writer.writeAll("can't use a module alias when importing specific items"),
            .invalid_discard => writer.writeAll("invalid discard expression"),
            .invalid_module_path => writer.writeAll("module path can contain only identifiers and '^' characters"),
            .invalid_struct_literal => writer.writeAll("structure literal can only be used on literals and members"),
            .match_duplicate_wildcard => writer.writeAll("there already is a wildcard arm"),
            .match_wildcard_not_last => writer.writeAll("wildcard must be the last arm"),
            .missing_array_close_bracket => writer.writeAll("missing ']' to end array values"),
            .missing_array_access_close_bracket => writer.writeAll("missing ']' to end array indexing"),
            .missing_brace_items_import => writer.writeAll("missing '}' to end specific items imports"),
            .missing_bracket_array_type => writer.writeAll("missing ']' in array type"),
            .missing_comma_after_field => writer.writeAll("comma might be missing between fields"),
            .missing_fn_param_type => writer.writeAll("missing function's parameter's type"),
            .missing_paren_array_type => writer.writeAll("missing closing parenthesis for array's child type"),
            .non_ident_tag_name => writer.writeAll("expect an identifier"),
            .non_ident_in_type => writer.writeAll("non-identifier in type name"),
            .non_ident_alias => writer.writeAll("alias must be an identifier"),
            .non_ident_label => writer.writeAll("labels of blocks must be identifiers"),
            .parapoly_extern_fn => writer.writeAll("extern function can't have parametric arguments"),
            .parapoly_parametric_return => writer.writeAll("can't declare a parametric type as a function's return type"),
            .positional_after_default_param => writer.writeAll("non default parameter after default ones"),
            .range_both_null => writer.writeAll("both range bounds are missing"),
            .self_as_non_first_param => writer.writeAll("'self' parameter not in first position"),
            .struct_lit_non_ident_field => writer.writeAll("trying to assign to a non-field in structure literal"),
            .too_many_fn_args => |e| writer.print("functions can't have more than 255 {s}", .{e.what}),
            .trait_impl_trait => writer.writeAll("traits can't implement other traits"),
            .trap_no_block_after_binding => writer.writeAll("expect a block after error binding"),
            .trap_no_ident_or_match => writer.writeAll("expect an identifier or 'match' keyword after trapping an error"),
            .typed_self => writer.writeAll("can't specify a type for 'self', it's a keyword whose type is known by the compiler"),
            .unclosed_brace => writer.writeAll("unclosed brace"),
            .unclosed_paren => writer.writeAll("unclosed parenthesis"),
            .unknow_char_escape => |e| writer.print("unknow character escape '{s}'", .{e.found}),
            .wrong_value_count_var_decl => |e| writer.print(
                "value count mismatch variable count, expect {} values",
                .{e.expect},
            ),
        };
    }

    pub fn getHelp(self: Self, writer: *Writer) !void {
        try switch (self) {
            .already_in_extern => writer.writeAll("keyword 'extern' is redundant in this scope"),
            .array_type_not_c_ident => |e| writer.print("expect either 'c', '*', '&', '*c' or '&c' inside brackets, found: '{s}'", .{e.found}),
            .cant_chain_op => writer.writeAll("if using comparisons, split them with 'and' and 'or' operators"),
            .default_value_self => writer.writeAll(
                "'self' is the only parameter than can't have a default value, as it's value is infered by the compiler",
            ),
            .empty_error_set => writer.writeAll("error sets must define at least one field, otherwise they can't be used"),
            .implicit_select_non_ident => writer.writeAll("implicit selector syntax is: '.tag_name' for enums and '.tag_name(value...)' for unions"),
            .err_type_not_ident => writer.writeAll("when declaring an error union type, error type names should be an identifier"),
            .expect_arrow_before_fn_type => writer.writeAll("add an arrow '->' between function's arguments list and type"),
            .expect_arrow_before_arm_body => writer.writeAll(
                "syntax is: <pattern> => <body> with optional binding like <pattern> :: binding => <body>",
            ),
            .expect_arrow_or_brace_before_arm_body => writer.writeAll(
                \\pattern matching on types with 'is' requires one of the two syntaxes:
                \\  Arm as a statement:         <type> => <expr> with optional binding like <pattern> :: binding => <body>
                \\  Arm as a sub pattern match: <type> {
                \\                                  <pattern> => <expr>,
                \\                              }
            ),
            .expect_brace_before => writer.writeAll("add an opening brace '{'"),
            .expect_brace_end_container => writer.writeAll("add an closing brace '}'"),
            .expect_brace_after => |e| writer.print("add a {s} brace", .{e.kind}),
            .expect_block_or_do => writer.writeAll("open a block (labelled or not) with ':label {' or use 'do' keyword before statement"),
            .expect_closing_pipe => writer.writeAll("add a closing '|' to end closure's parameters list"),
            .expect_comma_array_values => writer.writeAll(
                "values must be separated with commas in array declaration. Maybe you just forgot to close the declaration with ']'?",
            ),
            .expect_equal_struct_lit => writer.writeAll("syntax is either: Foo{ x=value } or Foo{ x } (if a variable 'x' is in scope)"),
            .expect_equal_enum_discr => writer.writeAll(
                \\enum declaration syntax is:
                \\enum <name> {
                \\    <name>,           // no explicit value
                \\    <name> = <value>, // explicit value
                \\}
            ),
            .expect_extern_lib_name => writer.writeAll(
                \\when using 'extern' for a function or a block, a library name must be given
                \\  if it is used with a function, the function will be fetched in the library
                \\  if it is used with a block, all the function declarations within the block will be fetched in the library
                ,
            ),
            .expect_paren_after_fn_args => writer.writeAll("add an closing parenthesis ')' after function call"),
            .expect_paren_after_fn_name => writer.writeAll("add an opening parenthesis '(' between function's name and arguments list"),
            .expect_paren_after_fn_params => writer.writeAll("add an closing parenthesis ')' between function's parameters and return type"),
            .expect_field_type_or_default => writer.writeAll("add a type to the field like: 'field: type' or add a default value like: 'field = value'"),
            .expect_fn_end_container => |e| writer.print("a {s} must end its declaration with functions, nothing more", .{e.kind}),
            .expect_fn_name => writer.writeAll("function's name can be any identifier or the tokens '-', '+', '*' and '/' for operator overloading"),
            .expect_name => writer.writeAll("define an identifier after keyword"),
            .expect_identifier_for_binding, .expect_in => writer.writeAll(
                "'for' loop syntax is: for <identifier> in <expression> { ... }",
            ),
            .expect_name_after_dot => writer.writeAll("field access syntax is: 'Structure.field'"),
            .expect_new_line_pm_arm => writer.writeAll("each arm of pattern matching construct (match and when) have to be on their own line"),
            .expect_ternary_colon => writer.writeAll("ternary expression syntax is: <condition> ? <then> : <else>"),
            .extern_fn_has_body => writer.writeAll(
                \\extern functions can't have body, they only declare function prototypes that will be found in native dynamic libraries
            ),
            .extern_sym_has_decl => writer.writeAll("extern symbols (enums, structures) can't declare functions or traits"),
            .import_alias_with_items => writer.writeAll(
                "you can either alias the whole module without importing specific items or alias each specific items",
            ),
            .invalid_discard => writer.writeAll("add '=' token: _ = call()"),
            .invalid_module_path => writer.writeAll(
                \\valid module path syntaxes are:
                \\  relative: starts with a '.': '.dir1.dir2.file'
                \\  absolute: starts with an identifier: 'dir1.dir2.file'
                \\  go into a parent folder with '^': '.^.^.dir'
                \\  it can fetch either a directory or a file
            ),
            .invalid_struct_literal => writer.writeAll("structure literals can only be acheived on types"),
            .match_duplicate_wildcard => writer.writeAll("there can only be one wildcard arm in a pattern matching expression"),
            .match_wildcard_not_last => writer.writeAll("wildcard prong must be the last one"),
            .missing_array_close_bracket => writer.writeAll("syntax to decalre array is: 'var array = [<value>, <value>, ...]'"),
            .missing_array_access_close_bracket => writer.writeAll("syntax to index array is: 'array[<index>]'"),
            .missing_brace_items_import => writer.writeAll("syntax to import specific items from module is: use foo{ item1, ... }"),
            .missing_bracket_array_type => writer.writeAll("syntax to define array type is: '[]<type-name>'"),
            .missing_comma_after_field => writer.writeAll("structure fields have ot be separated by commas"),
            .missing_fn_param_type => writer.writeAll("function's paramters' types are mandatory, add it after ':'"),
            .missing_paren_array_type => writer.writeAll("when using parenthesis for array's child type, it must be closed"),
            .non_ident_tag_name => writer.writeAll("unions and enums tags must be identifiers"),
            .non_ident_in_type => writer.writeAll("type names must be either one identifier or multiple ones separated with '.'"),
            .non_ident_alias => writer.writeAll("change alias name to a valid identifier"),
            .non_ident_label => writer.writeAll("change block's label to an identifier like ':b {}'"),
            .parapoly_parametric_return => writer.writeAll("return type can't be inferred from function's body, it has to be explicit"),
            .positional_after_default_param => writer.writeAll("positional parameters must be declared before default value ones"),
            .range_both_null => writer.writeAll("ranges can have either missing start or end bound but not both"),
            .self_as_non_first_param => writer.writeAll("'self' parameter must always be in first place. Change function's declaration"),
            .struct_lit_non_ident_field => writer.writeAll("structure literal must define a value for all fields that doesn't have a default one"),
            .too_many_fn_args => |e| writer.print(
                "split your function into multiple small ones or pass your {s} in structures / arrays",
                .{e.what},
            ),
            .trap_no_ident_or_match, .trap_no_block_after_binding => writer.writeAll(
                \\'trap' syntaxes are:
                \\  binding and block:    trap <error_binding> { ... }
                \\  no binding and block: trap _ { ... }
                \\  trap match:           trap match <error_binding> { ... }
                \\
                \\  All error bindings must be identifiers
                \\  If you just want to provdie a fallback value when using an error union, use '!!'
            ),
            .typed_self => writer.writeAll("remove the type, the compiler infers the type for 'self' on its own"),
            .unclosed_brace => writer.writeAll("close the opening brace"),
            .unclosed_paren => writer.writeAll("close the opening parenthesis"),
            .unknow_char_escape => writer.writeAll("valid escape characters are '\\t', '\\n', '\\\\', '\\r', '\\\""),
            .wrong_value_count_var_decl => writer.writeAll(
                "you must either provide no value, 1 value that will assigned to each variable or one per variable",
            ),
            else => {},
        };
    }

    pub fn expectBraceAfter(name: []const u8, kind: enum { openning, closing }) Self {
        return .{ .expect_brace_after = .{ .what = name, .kind = @tagName(kind) } };
    }

    pub fn expectBraceBefore(name: []const u8) Self {
        return .{ .expect_brace_before = .{ .what = name } };
    }

    pub fn expectName(name: []const u8) Self {
        return .{ .expect_name = .{ .name = name } };
    }
};
