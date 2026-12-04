const obj = @import("../obj.zig");
const v = @import("../value.zig");

pub fn toList(ctx: *obj.NativeCtx) callconv(.c) c_int {
    const range = ctx.vm.peek(0).obj().access(obj.ObjRange, .Range, ctx.vm.gc).?;

    var list = ctx.vm.gc.allocateObject(
        obj.ObjList.init(
            ctx.vm.gc.allocator,
            ctx.vm.gc.type_registry.getTypeDef(
                .{
                    .def_type = .List,
                    .resolved_type = .{
                        .List = obj.ObjList.ListDef.init(
                            ctx.vm.gc.type_registry.int_type,
                            false,
                        ),
                    },
                },
            ) catch {
                ctx.vm.panic("Out of memory");
                unreachable;
            },
        ) catch {
            ctx.vm.panic("Out of memory");
            unreachable;
        },
    ) catch {
        ctx.vm.panic("Out of memory");
        unreachable;
    };

    ctx.vm.push(v.Value.fromObj(list.toObj()));

    if (range.low < range.high) {
        var i: v.Integer = range.low;
        while (i < range.high) : (i += 1) {
            list.rawAppend(ctx.vm.gc, v.Value.fromInteger(i)) catch {
                ctx.vm.panic("Out of memory");
                unreachable;
            };
        }
    } else {
        var i: v.Integer = range.low;
        while (i > range.high) : (i -= 1) {
            list.rawAppend(ctx.vm.gc, v.Value.fromInteger(i)) catch {
                ctx.vm.panic("Out of memory");
                unreachable;
            };
        }
    }

    return 1;
}

pub fn len(ctx: *obj.NativeCtx) callconv(.c) c_int {
    const range = ctx.vm.peek(0).obj().access(obj.ObjRange, .Range, ctx.vm.gc).?;

    ctx.vm.push(
        v.Value.fromUnsignedInteger(
            @intCast(
                if (range.low < range.high)
                    range.high - range.low
                else
                    range.low - range.high,
            ),
        ),
    );

    return 1;
}

pub fn invert(ctx: *obj.NativeCtx) callconv(.c) c_int {
    const range = ctx.vm.peek(0).obj().access(obj.ObjRange, .Range, ctx.vm.gc).?;

    ctx.vm.push(
        v.Value.fromObj((ctx.vm.gc.allocateObject(
            obj.ObjRange{
                .high = range.low,
                .low = range.high,
            },
        ) catch {
            ctx.vm.panic("Out of memory");
            unreachable;
        }).toObj()),
    );

    return 1;
}

pub fn subsetOf(ctx: *obj.NativeCtx) callconv(.c) c_int {
    const rangeA = ctx.vm.peek(1).obj().access(obj.ObjRange, .Range, ctx.vm.gc).?;
    const rangeB = ctx.vm.peek(0).obj().access(obj.ObjRange, .Range, ctx.vm.gc).?;

    ctx.vm.push(
        v.Value.fromBoolean(
            @min(rangeA.low, rangeA.high) >= @min(rangeB.low, rangeB.high) and
                @max(rangeA.low, rangeA.high) <= @max(rangeB.low, rangeB.high),
        ),
    );

    return 1;
}

pub fn intersect(ctx: *obj.NativeCtx) callconv(.c) c_int {
    const rangeA = ctx.vm.peek(1).obj().access(obj.ObjRange, .Range, ctx.vm.gc).?;
    const rangeB = ctx.vm.peek(0).obj().access(obj.ObjRange, .Range, ctx.vm.gc).?;

    ctx.vm.push(
        v.Value.fromObj((ctx.vm.gc.allocateObject(
            obj.ObjRange{
                .high = @max(
                    @min(rangeB.low, rangeB.high),
                    @min(rangeA.low, rangeA.high),
                ),
                .low = @min(
                    @max(rangeB.low, rangeB.high),
                    @max(rangeA.low, rangeA.high),
                ),
            },
        ) catch {
            ctx.vm.panic("Out of memory");
            unreachable;
        }).toObj()),
    );

    return 1;
}

pub fn @"union"(ctx: *obj.NativeCtx) callconv(.c) c_int {
    const rangeA = ctx.vm.peek(1).obj().access(obj.ObjRange, .Range, ctx.vm.gc).?;
    const rangeB = ctx.vm.peek(0).obj().access(obj.ObjRange, .Range, ctx.vm.gc).?;

    ctx.vm.push(
        v.Value.fromObj((ctx.vm.gc.allocateObject(
            obj.ObjRange{
                .high = @min(
                    @min(rangeB.low, rangeB.high),
                    @min(rangeA.low, rangeA.high),
                ),
                .low = @max(
                    @max(rangeB.low, rangeB.high),
                    @max(rangeA.low, rangeA.high),
                ),
            },
        ) catch {
            ctx.vm.panic("Out of memory");
            unreachable;
        }).toObj()),
    );

    return 1;
}

pub fn high(ctx: *obj.NativeCtx) callconv(.c) c_int {
    ctx.vm.push(
        v.Value.fromInteger(
            ctx.vm.peek(0).obj().access(obj.ObjRange, .Range, ctx.vm.gc).?.high,
        ),
    );

    return 1;
}

pub fn low(ctx: *obj.NativeCtx) callconv(.c) c_int {
    ctx.vm.push(
        v.Value.fromInteger(
            ctx.vm.peek(0).obj().access(obj.ObjRange, .Range, ctx.vm.gc).?.low,
        ),
    );

    return 1;
}

pub fn contains(ctx: *obj.NativeCtx) callconv(.c) c_int {
    const range = ctx.vm.peek(1).obj().access(obj.ObjRange, .Range, ctx.vm.gc).?;
    const match_value = ctx.vm.peek(0);
    const value = if (match_value.isInteger())
        @as(v.Double, @floatFromInt(match_value.integer()))
    else if (match_value.isUnsignedInteger())
        @as(v.Double, @floatFromInt(match_value.unsignedInteger()))
    else
        match_value.double();
    const low_value: v.Double = @floatFromInt(range.low);
    const high_value: v.Double = @floatFromInt(range.high);

    ctx.vm.push(
        v.Value.fromBoolean(
            (high_value >= low_value and value >= low_value and value < high_value) or
                (low_value >= high_value and value >= high_value and value < low_value),
        ),
    );

    return 1;
}
