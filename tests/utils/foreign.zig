const std = @import("std");

export fn acos(value: f64) callconv(.c) f64 {
    return std.math.acos(value);
}

/// Checks that zdef forwards Buzz double arguments as numeric f32 values.
export fn validate_f32_args(x: f32, y: f32) callconv(.c) c_int {
    return @intFromBool(x == 0.5 and y == 1.0);
}

/// Returns a known f32 value for zdef return conversion coverage.
export fn get_f32_value() callconv(.c) f32 {
    return 0.5;
}

export fn fprint(msg: [*:0]const u8) callconv(.c) void {
    std.debug.print("{s}\n", .{msg});
}

export fn sum(values: [*]i32, len: i32) callconv(.c) i32 {
    var total: i32 = 0;
    for (0..@intCast(len)) |i| {
        total += values[i];
    }

    return total;
}

/// Returns a marker used to test zdef loading from zig-out/lib.
export fn zig_out_lib_value() callconv(.c) i32 {
    return 41;
}

/// Returns a marker used to test zdef loading from zig-out/bin.
export fn zig_out_bin_value() callconv(.c) i32 {
    return 42;
}

pub const Data = extern struct {
    id: i32,
    msg: [*:0]u8,
    value: f64,
};

var retained_foreign_data: ?*Data = null;

/// Retains an owned Buzz container pointer to emulate handing it to C code.
export fn retain_foreign_data(data: *Data) callconv(.c) void {
    retained_foreign_data = data;
}

/// Reads the retained pointer after Buzz collection to verify ownership transfer.
export fn validate_retained_foreign_data() callconv(.c) c_int {
    const data = retained_foreign_data orelse return 0;
    return @intFromBool(data.id == 123 and data.value == 42.0);
}

/// C-compatible RGB color used to verify nested FFI pointer fields.
pub const ColorRGB = extern struct {
    /// Red channel.
    r: u8,
    /// Green channel.
    g: u8,
    /// Blue channel.
    b: u8,
};

/// C-compatible print parameters with pointers following four integers.
pub const PrintParamsRGB = extern struct {
    /// Horizontal position.
    x: c_int,
    /// Vertical position.
    y: c_int,
    /// Print area width.
    width: c_int,
    /// Print area height.
    height: c_int,
    /// Foreground color pointer.
    fg: ?*const ColorRGB,
    /// Background color pointer.
    bg: ?*const ColorRGB,
    /// Print flags.
    flag: c_int,
    /// Print alignment.
    alignment: c_int,
};

/// Checks the expected C ABI layout and reads fields after the aligned pointers.
export fn validate_print_params_rgb(params: *PrintParamsRGB) callconv(.c) c_int {
    if (@sizeOf(PrintParamsRGB) != 40 or
        @offsetOf(PrintParamsRGB, "fg") != 16 or
        @offsetOf(PrintParamsRGB, "bg") != 24 or
        @offsetOf(PrintParamsRGB, "flag") != 32 or
        @offsetOf(PrintParamsRGB, "alignment") != 36)
    {
        return 0;
    }

    const fg = params.fg orelse return 0;
    const bg = params.bg orelse return 0;

    return @intFromBool(
        params.x == 11 and
            params.y == 12 and
            params.width == 80 and
            params.height == 24 and
            fg.r == 1 and fg.g == 2 and fg.b == 3 and
            bg.r == 4 and bg.g == 5 and bg.b == 6 and
            params.flag == 7 and
            params.alignment == 8,
    );
}

/// Checks null RGB pointers and the trailing fields at their native C ABI offsets.
export fn validate_null_print_params_rgb(params: *PrintParamsRGB) callconv(.c) c_int {
    if (@sizeOf(PrintParamsRGB) != 40 or
        @offsetOf(PrintParamsRGB, "fg") != 16 or
        @offsetOf(PrintParamsRGB, "bg") != 24 or
        @offsetOf(PrintParamsRGB, "flag") != 32 or
        @offsetOf(PrintParamsRGB, "alignment") != 36)
    {
        return 0;
    }

    return @intFromBool(
        params.x == 11 and
            params.y == 12 and
            params.width == 80 and
            params.height == 24 and
            params.fg == null and
            params.bg == null and
            params.flag == 7 and
            params.alignment == 8,
    );
}

/// C-compatible BSP tree links used to verify nested pointer field layouts.
pub const BspTreeLinks = extern struct {
    next: ?*anyopaque,
    father: ?*anyopaque,
    sons: ?*anyopaque,
};

/// C-compatible BSP node layout, including its trailing byte and boolean fields.
pub const BspNode = extern struct {
    tree: BspTreeLinks,
    x: c_int,
    y: c_int,
    w: c_int,
    h: c_int,
    position: c_int,
    level: u8,
    horizontal: bool,
};

/// Checks the BSP node's native offsets and values after Buzz field access.
export fn validate_bsp_node(node: *BspNode) callconv(.c) c_int {
    if (@sizeOf(BspNode) != 48 or
        @offsetOf(BspNode, "x") != 24 or
        @offsetOf(BspNode, "level") != 44 or
        @offsetOf(BspNode, "horizontal") != 45)
    {
        return 0;
    }

    return @intFromBool(
        node.tree.next == null and
            node.tree.father == null and
            node.tree.sons == null and
            node.x == 42 and
            node.y == 22 and
            node.w == 33 and
            node.h == 44 and
            node.position == 55 and
            node.level == 9 and
            !node.horizontal,
    );
}

export fn get_data_msg(data: *Data) callconv(.c) [*:0]u8 {
    return data.msg;
}

export fn set_data_id(data: *Data) callconv(.c) void {
    data.id *= 2;
}

pub const Flag = extern struct {
    id: i32,
    value: bool,
};

pub const Misc = extern union {
    id: i32,
    data: Data,
    flag: Flag,
};

export fn get_misc_msg(misc: *Misc) callconv(.c) [*:0]u8 {
    return misc.data.msg;
}

export fn get_misc_flag(misc: *Misc) callconv(.c) bool {
    std.debug.print(
        "> {x:0>2}\n",
        .{
            std.mem.asBytes(misc),
        },
    );
    return misc.flag.value;
}

export fn set_misc_id(misc: *Misc, new_id: i32) callconv(.c) void {
    misc.id = new_id;
}
