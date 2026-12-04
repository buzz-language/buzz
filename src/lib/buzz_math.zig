const std = @import("std");
const api = @import("buzz_api.zig");

const builtin = @import("builtin");
const is_wasm = builtin.cpu.arch.isWasm();

pub const os = if (is_wasm)
    @import("wasm.zig")
else
    std.os;

pub export fn abs(ctx: *api.NativeCtx) callconv(.c) c_int {
    const n_f = ctx.vm.bz_peek(0).double();

    ctx.vm.bz_push(.fromDouble(if (n_f < 0) n_f * -1 else n_f));

    return 1;
}

pub export fn acos(ctx: *api.NativeCtx) callconv(.c) c_int {
    const n_f = ctx.vm.bz_peek(0).double();

    ctx.vm.bz_push(.fromDouble(std.math.acos(n_f)));

    return 1;
}

pub export fn asin(ctx: *api.NativeCtx) callconv(.c) c_int {
    const n_f = ctx.vm.bz_peek(0).double();

    ctx.vm.bz_push(.fromDouble(std.math.asin(n_f)));

    return 1;
}

pub export fn atan(ctx: *api.NativeCtx) callconv(.c) c_int {
    const n_f = ctx.vm.bz_peek(0).double();

    ctx.vm.bz_push(.fromDouble(std.math.atan(n_f)));

    return 1;
}

pub export fn bzceil(ctx: *api.NativeCtx) callconv(.c) c_int {
    const n_f = ctx.vm.bz_peek(0).double();

    ctx.vm.bz_push(.fromInteger(@intFromFloat(std.math.ceil(n_f))));

    return 1;
}

pub export fn bzcos(ctx: *api.NativeCtx) callconv(.c) c_int {
    const n_f = ctx.vm.bz_peek(0).double();

    ctx.vm.bz_push(.fromDouble(std.math.cos(n_f)));

    return 1;
}

pub export fn bzexp(ctx: *api.NativeCtx) callconv(.c) c_int {
    const n_f = ctx.vm.bz_peek(0).double();

    ctx.vm.bz_push(.fromDouble(std.math.exp(n_f)));

    return 1;
}

pub export fn bzfloor(ctx: *api.NativeCtx) callconv(.c) c_int {
    const n_f = ctx.vm.bz_peek(0).double();

    ctx.vm.bz_push(.fromInteger(@intFromFloat(std.math.floor(n_f))));

    return 1;
}

pub export fn bzlog(ctx: *api.NativeCtx) callconv(.c) c_int {
    const base_i = ctx.vm.bz_peek(1).double();
    const n_f = ctx.vm.bz_peek(0).double();

    ctx.vm.bz_push(.fromDouble(std.math.log(api.Double, base_i, n_f)));

    return 1;
}

pub export fn maxDouble(ctx: *api.NativeCtx) callconv(.c) c_int {
    const a_f = ctx.vm.bz_peek(0).double();
    const b_f = ctx.vm.bz_peek(1).double();

    ctx.vm.bz_push(.fromDouble(@max(a_f, b_f)));

    return 1;
}

pub export fn minDouble(ctx: *api.NativeCtx) callconv(.c) c_int {
    const a_f = ctx.vm.bz_peek(0).double();
    const b_f = ctx.vm.bz_peek(1).double();

    ctx.vm.bz_push(.fromDouble(@min(a_f, b_f)));

    return 1;
}

pub export fn maxInt(ctx: *api.NativeCtx) callconv(.c) c_int {
    const a_f = ctx.vm.bz_peek(0).integer();
    const b_f = ctx.vm.bz_peek(1).integer();

    ctx.vm.bz_push(.fromInteger(@max(a_f, b_f)));

    return 1;
}

pub export fn minInt(ctx: *api.NativeCtx) callconv(.c) c_int {
    const a_f = ctx.vm.bz_peek(0).integer();
    const b_f = ctx.vm.bz_peek(1).integer();

    ctx.vm.bz_push(.fromInteger(@min(a_f, b_f)));

    return 1;
}

pub export fn maxUInt(ctx: *api.NativeCtx) callconv(.c) c_int {
    const a_f = ctx.vm.bz_peek(0).unsignedInteger();
    const b_f = ctx.vm.bz_peek(1).unsignedInteger();

    ctx.vm.bz_push(.fromUnsignedInteger(@max(a_f, b_f)));

    return 1;
}

pub export fn minUInt(ctx: *api.NativeCtx) callconv(.c) c_int {
    const a_f = ctx.vm.bz_peek(0).unsignedInteger();
    const b_f = ctx.vm.bz_peek(1).unsignedInteger();

    ctx.vm.bz_push(.fromUnsignedInteger(@min(a_f, b_f)));

    return 1;
}

pub export fn bzsin(ctx: *api.NativeCtx) callconv(.c) c_int {
    const n = ctx.vm.bz_peek(0).double();

    ctx.vm.bz_push(.fromDouble(std.math.sin(n)));

    return 1;
}

pub export fn bzsqrt(ctx: *api.NativeCtx) callconv(.c) c_int {
    const n_f = ctx.vm.bz_peek(0).double();

    ctx.vm.bz_push(.fromDouble(std.math.sqrt(n_f)));

    return 1;
}

pub export fn bztan(ctx: *api.NativeCtx) callconv(.c) c_int {
    const n = ctx.vm.bz_peek(0).double();

    ctx.vm.bz_push(.fromDouble(std.math.tan(n)));

    return 1;
}

pub export fn pow(ctx: *api.NativeCtx) callconv(.c) c_int {
    const n = ctx.vm.bz_peek(1);
    const p = ctx.vm.bz_peek(0);

    const n_i = if (n.isInteger()) n.integer() else null;
    const n_f = if (n.isDouble()) n.double() else null;

    const p_i = if (p.isInteger()) p.integer() else null;
    const p_f = if (p.isDouble()) p.double() else null;

    if (p_f) |pf| {
        ctx.vm.bz_push(.fromDouble(
            std.math.pow(api.Double, n_f orelse @as(api.Double, @floatFromInt(n_i.?)), pf),
        ));
    } else if (n_f) |nf| {
        ctx.vm.bz_push(.fromDouble(
            std.math.pow(api.Double, nf, p_f orelse @as(api.Double, @floatFromInt(p_i.?))),
        ));
    } else {
        ctx.vm.bz_push(
            .fromInteger(
                std.math.powi(api.Integer, n_i.?, p_i.?) catch |err| {
                    switch (err) {
                        error.Overflow => ctx.vm.pushError("errors.OverflowError", null),
                        error.Underflow => ctx.vm.pushError("errors.UnderflowError", null),
                    }

                    return -1;
                },
            ),
        );
    }

    return 1;
}

pub const library = api.BuzzApi(
    "math",
    &.{
        &.{ "abs", abs },
        &.{ "acos", acos },
        &.{ "asin", asin },
        &.{ "atan", atan },
        &.{ "bzceil", bzceil },
        &.{ "bzcos", bzcos },
        &.{ "bzexp", bzexp },
        &.{ "bzfloor", bzfloor },
        &.{ "bzlog", bzlog },
        &.{ "maxDouble", maxDouble },
        &.{ "minDouble", minDouble },
        &.{ "maxInt", maxInt },
        &.{ "minInt", minInt },
        &.{ "maxUInt", maxUInt },
        &.{ "minUInt", minUInt },
        &.{ "bzsin", bzsin },
        &.{ "bzsqrt", bzsqrt },
        &.{ "bztan", bztan },
        &.{ "pow", pow },
    },
){};
