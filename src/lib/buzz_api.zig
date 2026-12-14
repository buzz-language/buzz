const std = @import("std");
const builtin = @import("builtin");
const is_wasm = builtin.cpu.arch.isWasm();
const BuildOptions = @import("build_options");
const jmp = if (!is_wasm) @import("jmp.zig") else void;
const Io = if (is_wasm)
    void
else
    std.Io;

pub const os = if (is_wasm)
    @import("wasm.zig")
else
    std.os;

pub const Native = fn (ctx: *NativeCtx) callconv(.c) c_int;
pub const NativeFn = *const Native;

/// Static representation of a buzz library (useful to statically import buzz api)
pub fn BuzzApi(comptime name: []const u8, comptime methods: anytype) type {
    return struct {
        comptime name: []const u8 = name,
        comptime methods: std.StaticStringMap(NativeFn) = .initComptime(methods),
    };
}

pub const Double = f64;
pub const Integer = i48;
pub const UnsignedInteger = u48;

// FIXME: can we avoid duplicating this code from value.zig?
// Internal runtime-only tagged immediates may exist without being surfaced here.
const Tag = u3;
pub const TagBoolean: Tag = 0;
pub const TagInteger: Tag = 1;
pub const TagUnsignedInteger: Tag = 2;
pub const TagNull: Tag = 3;
pub const TagVoid: Tag = 4;
pub const TagObj: Tag = 5;
pub const TagError: Tag = 6;
pub const TagSentinel: Tag = 7;

/// Most significant bit.
const SignMask: u64 = 1 << 63;

/// QNAN and one extra bit to the right.
const TaggedValueMask: u64 = 0x7ffc000000000000;
pub const TaggedUpperValueMask: u64 = 0xffff000000000000;

/// TaggedMask + Sign bit indicates a pointer value.
const PointerMask: u64 = TaggedValueMask | SignMask;

const BooleanMask: u64 = TaggedValueMask | (@as(u64, TagBoolean) << 32);
const FalseMask: u64 = BooleanMask;
const TrueBitMask: u64 = 1;
const TrueMask: u64 = BooleanMask | TrueBitMask;
const IntegerMask: u64 = TaggedValueMask | (@as(u64, TagInteger) << 48);
const UnsignedIntegerMask: u64 = TaggedValueMask | (@as(u64, TagUnsignedInteger) << 48);
const NullMask: u64 = TaggedValueMask | (@as(u64, TagNull) << 32);
const VoidMask: u64 = TaggedValueMask | (@as(u64, TagVoid) << 32);
const ErrorMask: u64 = TaggedValueMask | (@as(u64, TagError) << 32);
const SentinelMask: u64 = TaggedValueMask | (@as(u64, TagSentinel) << 32);

const TagMask: u32 = (1 << 3) - 1;
const TaggedPrimitiveMask = TaggedValueMask |
    (@as(u64, TagMask) << 32) |
    IntegerMask |
    UnsignedIntegerMask;

pub const Value = extern struct {
    val: u64,

    pub const Null = Value{ .val = NullMask };
    pub const Void = Value{ .val = VoidMask };
    pub const True = Value{ .val = TrueMask };
    pub const False = Value{ .val = FalseMask };
    // We only need this so that an NativeFn can see the error returned by its raw function
    pub const Error = Value{ .val = ErrorMask };
    pub const Sentinel = Value{ .val = SentinelMask };

    pub fn fromBoolean(val: bool) Value {
        return if (val) True else False;
    }

    pub fn fromInteger(val: Integer) Value {
        return .{ .val = IntegerMask | @as(u48, @bitCast(val)) };
    }

    pub fn fromUnsignedInteger(val: UnsignedInteger) Value {
        return .{ .val = UnsignedIntegerMask | val };
    }
    pub fn fromDouble(val: Double) Value {
        return .{ .val = @as(u64, @bitCast(val)) };
    }

    pub fn fromObj(val: *anyopaque) Value {
        return .{ .val = PointerMask | @intFromPtr(val) };
    }

    pub fn getTag(self: Value) u3 {
        return @intCast(@as(u32, @intCast(self.val >> 32)) & TagMask);
    }

    pub fn isBool(self: Value) bool {
        return self.val & (TaggedPrimitiveMask | SignMask) == BooleanMask;
    }

    pub fn isInteger(self: Value) bool {
        return self.val & (TaggedUpperValueMask | SignMask) == IntegerMask;
    }

    pub fn isUnsignedInteger(self: Value) bool {
        return self.val & (TaggedUpperValueMask | SignMask) == UnsignedIntegerMask;
    }

    pub fn isDouble(self: Value) bool {
        return self.val & TaggedValueMask != TaggedValueMask;
    }

    pub fn isNumber(self: Value) bool {
        return self.isDouble() or self.isInteger() or self.isUnsignedInteger();
    }

    pub fn isObj(self: Value) bool {
        return self.val & PointerMask == PointerMask;
    }

    pub fn isNull(self: Value) bool {
        return self.val == NullMask;
    }

    pub fn isVoid(self: Value) bool {
        return self.val == VoidMask;
    }

    pub fn isError(self: Value) bool {
        return self.val == ErrorMask;
    }

    pub fn isSentinel(self: Value) bool {
        return self.val == SentinelMask;
    }

    pub fn boolean(self: Value) bool {
        return self.val == TrueMask;
    }

    pub fn integer(self: Value) Integer {
        return @bitCast(@as(u48, @intCast(self.val & 0xffffffffffff)));
    }

    pub fn unsignedInteger(self: Value) UnsignedInteger {
        return @bitCast(@as(UnsignedInteger, @intCast(self.val & 0xffffffffffff)));
    }

    pub fn double(self: Value) Double {
        return @bitCast(self.val);
    }

    pub fn obj(self: Value) *anyopaque {
        return @ptrFromInt(@as(usize, @truncate(self.val & ~PointerMask)));
    }

    pub extern fn bz_valueToString(value: Value, len: *usize) callconv(.c) ?[*]const u8;
    pub extern fn bz_valueToCString(value: Value) callconv(.c) ?[*:0]const u8;
    pub extern fn bz_valueToForeignContainerPtr(value: Value) callconv(.c) [*]u8;
    pub extern fn bz_valueIsForeignContainer(value: Value) callconv(.c) bool;
    /// Transfers responsibility for freeing an owned foreign container's bytes.
    pub extern fn bz_foreignContainerSurrenderOwnership(value: Value) callconv(.c) bool;
    pub extern fn bz_valueDump(value: Value, vm: *VM) callconv(.c) void;
    pub extern fn bz_valueEqual(self: Value, other: Value) callconv(.c) Value;
    pub extern fn bz_rangeContains(range: Value, value: Value) callconv(.c) Value;
    pub extern fn bz_patternMatches(vm: *VM, pattern: Value, subject: Value) callconv(.c) Value;
    pub extern fn bz_valueIs(self: Value, type_def: Value) callconv(.c) Value;
    pub extern fn bz_valueTypeOf(self: Value, vm: *VM) callconv(.c) Value;
    pub extern fn bz_getUserDataPtr(userdata: Value) callconv(.c) u64;
    pub extern fn bz_containerTypeSize(container: Value) callconv(.c) usize;
    pub extern fn bz_containerTypeAlign(type_def: Value) callconv(.c) usize;
    pub extern fn bz_valueCastToString(value: Value, vm: *VM) callconv(.c) Value;
    pub extern fn bz_stringConcat(string: Value, other: Value, vm: *VM) callconv(.c) Value;
    pub extern fn bz_stringSubscript(obj_string: Value, index_value: Value, checked: bool, vm: *VM) callconv(.c) Value;
    pub extern fn bz_stringNext(string_value: Value, index: *Value, vm: *VM) callconv(.c) Value;
    pub extern fn bz_rangeNext(range_value: Value, index_slot: Value) callconv(.c) Value;
    pub extern fn bz_getRangeProperty(range_value: Value, property_idx: usize, bind: bool, vm: *VM) callconv(.c) Value;
    pub extern fn bz_listAppend(list: Value, value: Value, vm: *VM) callconv(.c) void;
    pub extern fn bz_listGet(list: Value, index: i64, checked: bool) callconv(.c) Value;
    pub extern fn bz_listSet(list: Value, index: usize, value: Value, vm: *VM) callconv(.c) void;
    pub extern fn bz_listLen(list: Value) callconv(.c) usize;
    pub extern fn bz_listConcat(list: Value, other_list: Value, vm: *VM) callconv(.c) Value;
    pub extern fn bz_listNext(list_value: Value, index: *Value, vm: *VM) callconv(.c) Value;
    pub extern fn bz_mapSet(map: Value, key: Value, value: Value, vm: *VM) callconv(.c) void;
    pub extern fn bz_mapGet(map: Value, key: Value) callconv(.c) Value;
    pub extern fn bz_mapConcat(map: Value, other_map: Value, vm: *VM) callconv(.c) Value;
    pub extern fn bz_mapNext(map_value: Value, index: *Value) callconv(.c) Value;
    pub extern fn bz_mapForeachNext(map_value: Value, key: *Value, value: *Value, index: *Value, vm: *VM) callconv(.c) void;
    pub extern fn bz_setObjectInstanceProperty(instance_value: Value, property_idx: usize, value: Value, vm: *VM) callconv(.c) void;
    pub extern fn bz_getObjectInstanceProperty(instance_value: Value, property_idx: usize) callconv(.c) Value;
    pub extern fn bz_getObjectInstanceMethod(instance_value: Value, method_idx: usize, bind: bool, vm: *VM) callconv(.c) Value;
    pub extern fn bz_getProtocolMethod(instance_value: Value, method_name: Value, vm: *VM) callconv(.c) Value;
    pub extern fn bz_getObjectField(object_value: Value, field_idx: usize) callconv(.c) Value;
    pub extern fn bz_setObjectField(object_value: Value, field_idx: usize, value: Value, vm: *VM) callconv(.c) void;
    pub extern fn bz_getEnumInstanceValue(enum_instance_value: Value) callconv(.c) Value;
    pub extern fn bz_getEnumCase(enum_value: Value, case_name_value: Value, vm: *VM) callconv(.c) Value;
    pub extern fn bz_getEnumCaseByIndex(enum_value: Value, case_index: usize, vm: *VM) callconv(.c) Value;
    pub extern fn bz_getEnumCaseFromValue(enum_value: Value, case_value: Value, vm: *VM) callconv(.c) Value;
    pub extern fn bz_enumNext(enum_value: Value, case: Value, vm: *VM) callconv(.c) Value;
    pub extern fn bz_foreignContainerGet(value: Value, field_idx: usize, vm: *VM) callconv(.c) Value;
    pub extern fn bz_foreignContainerSet(value: Value, field_idx: usize, new_value: Value, vm: *VM) callconv(.c) void;
    pub extern fn bz_foreignContainerSlice(container_value: Value, len: *usize) callconv(.c) [*]u8;
};

const Threaded = if (is_wasm) struct {} else std.Io.Threaded;

/// Because error set are not stable accross targets, we can't use std.Io instance from host
/// So we use this lazily initialized singleton instead
var api_single_thread: ?Threaded = null;

/// std.process.Init
pub const Init = opaque {};

pub const NativeCtx = extern struct {
    vm: *VM,
    process: *Init,
    globals: [*]Value,
    upvalues: [*]*anyopaque,
    base: [*]Value,
    // Pointer to the stack_top field of the current fiber
    // !! Needs to change when current fiber changes !!
    stack_top: *[*]Value,
    callee: Value,
    arg_count: usize,

    pub fn getIo(self: *@This()) Io {
        if (is_wasm) return {};

        api_single_thread = api_single_thread orelse .init(
            VM.allocator,
            .{
                .environ = @as(*std.process.Init, @ptrCast(@alignCast(self.process))).minimal.environ,
            },
        );

        return api_single_thread.?.io();
    }

    pub fn getEnv(self: *@This()) *std.process.Environ.Map {
        return @as(*std.process.Init, @ptrCast(@alignCast(self.process))).environ_map;
    }
};

pub const TryCtx = extern struct {
    previous: ?*TryCtx,
    env: jmp.jmp_buf = undefined,
};

pub const ZigType = opaque {
    pub extern fn bz_zigTypeSize(self: *ZigType) callconv(.c) usize;
    pub extern fn bz_zigTypeAlignment(self: *ZigType) callconv(.c) u16;
    pub extern fn bz_zigTypeToCString(self: *ZigType, vm: *VM) callconv(.c) Value;
};

pub const VM = opaque {
    var gpa = std.heap.DebugAllocator(.{
        .safety = builtin.mode == .debug,
    }){};

    pub const allocator = if (builtin.mode == .debug or is_wasm)
        gpa.allocator()
    else if (BuildOptions.mimalloc)
        @import("mimalloc.zig").mim_allocator
    else
        std.heap.c_allocator;

    pub extern fn bz_newVM(host: *VM) callconv(.c) *VM;
    pub extern fn bz_deinitVM(self: *VM) callconv(.c) void;
    pub extern fn bz_panic(vm: *VM, msg: [*]const u8, len: usize) callconv(.c) void;
    pub extern fn bz_run(self: *VM, source: ?[*]const u8, source_len: usize, file_name: ?[*]const u8, file_name_len: usize) callconv(.c) bool;
    pub extern fn bz_call(self: *VM, closure: Value, arguments: ?[*]const *const Value, len: usize, catch_value: ?*Value) callconv(.c) bool;
    pub extern fn bz_push(self: *VM, value: Value) callconv(.c) void;
    pub extern fn bz_pop(self: *VM) callconv(.c) Value;
    pub extern fn bz_peek(self: *VM, distance: u32) callconv(.c) Value;
    pub extern fn bz_at(vm: *VM, at: u32) callconv(.c) Value;
    pub extern fn bz_pushError(self: *VM, qualified_name: [*]const u8, len: usize, message: ?[*]const u8, mlen: usize) callconv(.c) void;
    pub extern fn bz_pushErrorEnum(self: *VM, qualified_name: [*]const u8, name_len: usize, case: [*]const u8, case_len: usize) callconv(.c) void;
    pub extern fn bz_stringToValue(vm: *VM, string: ?[*]const u8, len: usize) callconv(.c) Value;
    pub extern fn bz_stringToValueZ(vm: *VM, string: ?[*:0]const u8) callconv(.c) Value;
    pub extern fn bz_newUserData(vm: *VM, userdata: u64) callconv(.c) Value;
    pub fn pushError(self: *VM, qualified_name: []const u8, message: ?[]const u8) void {
        self.bz_pushError(
            qualified_name.ptr,
            qualified_name.len,
            if (message) |m| m.ptr else null,
            if (message) |m| m.len else 0,
        );
    }
    pub fn pushErrorEnum(self: *VM, qualified_name: []const u8, case: []const u8) void {
        self.bz_pushErrorEnum(
            qualified_name.ptr,
            qualified_name.len,
            case.ptr,
            case.len,
        );
    }
    pub extern fn bz_serialize(vm: *VM, value: Value, error_value: *Value) callconv(.c) Value;
    pub extern fn bz_throw(vm: *VM, value: Value) callconv(.c) void;
    pub extern fn bz_rethrow(vm: *VM) callconv(.c) void;
    pub extern fn bz_getQualified(self: *VM, qualified_name: [*]const u8, len: usize) callconv(.c) Value;
    pub extern fn bz_allocated(self: *VM) callconv(.c) usize;
    pub extern fn bz_collect(self: *VM) callconv(.c) void;
    pub extern fn bz_setTryCtx(self: *VM) callconv(.c) *TryCtx;
    pub extern fn bz_popTryCtx(self: *VM) callconv(.c) void;
    pub extern fn bz_closeUpValues(vm: *VM, last: *Value) callconv(.c) void;
    pub extern fn bz_getUpValue(ctx: *NativeCtx, slot: usize) callconv(.c) Value;
    pub extern fn bz_setUpValue(ctx: *NativeCtx, slot: usize, value: Value) callconv(.c) void;
    pub extern fn bz_closure(ctx: *NativeCtx, function_node: u32, native: *anyopaque, native_raw: *anyopaque) callconv(.c) Value;
    pub extern fn bz_bindMethod(vm: *VM, receiver: Value, method_value: Value, native_value: Value) callconv(.c) Value;
    pub extern fn bz_context(ctx: *NativeCtx, closure_value: Value, new_ctx: *NativeCtx, arg_count: usize) callconv(.c) *anyopaque;
    pub extern fn bz_clone(vm: *VM, value: Value) callconv(.c) Value;
    pub extern fn bz_currentFiber(vm: *VM) callconv(.c) Value;
    pub extern fn bz_dumpStack(vm: *VM) callconv(.c) void;
    pub extern fn bz_zigType(vm: *VM, ztype: [*]const u8, len: usize, expected_type: *Value) callconv(.c) ?*ZigType;
    pub extern fn bz_stringType(vm: *VM) callconv(.c) Value;
    pub extern fn bz_intType(vm: *VM) callconv(.c) Value;
    pub extern fn bz_uintType(vm: *VM) callconv(.c) Value;
    pub extern fn bz_mapType(vm: *VM, key_type: Value, value_type: Value, mutable: bool) callconv(.c) Value;
    pub extern fn bz_listType(vm: *VM, item_type: Value, mutable: bool) callconv(.c) Value;
    pub extern fn bz_getStringProperty(vm: *VM, string: Value, method_idx: usize) callconv(.c) Value;
    pub extern fn bz_getListProperty(vm: *VM, list: Value, property_idx: usize, bind: bool) callconv(.c) Value;
    pub extern fn bz_getMapProperty(vm: *VM, map: Value, property_idx: usize, bind: bool) callconv(.c) Value;
    pub extern fn bz_getPatternProperty(vm: *VM, pattern: Value, property_idx: usize) callconv(.c) Value;
    pub extern fn bz_getFiberProperty(vm: *VM, fiber: Value, property_idx: usize) callconv(.c) Value;
    pub extern fn bz_newRange(vm: *VM, low: i64, high: i64) callconv(.c) Value;
    pub extern fn bz_newList(vm: *VM, list_type: Value) callconv(.c) Value;
    pub extern fn bz_newMap(vm: *VM, map_type: Value) callconv(.c) Value;
    pub extern fn bz_newQualifiedObjectInstance(self: *VM, qualified_name: [*]const u8, len: usize, mutable: bool) callconv(.c) Value;
    pub extern fn bz_newObjectInstance(vm: *VM, object_value: Value, typedef_value: Value) callconv(.c) Value;
    pub extern fn bz_newForeignContainerInstance(vm: *VM, typedef_value: Value) callconv(.c) Value;
    pub extern fn bz_newForeignContainerFromSlice(vm: *VM, type_def: Value, ptr: [*]u8, len: usize) callconv(.c) Value;
    pub extern fn bz_readZigValueFromBuffer(vm: *VM, ztype: *ZigType, at: usize, buf: [*]u8, len: usize) callconv(.c) Value;
    pub extern fn bz_writeZigValueToBuffer(vm: *VM, value: Value, ztype: *const ZigType, at: usize, buf: [*]u8, capacity: usize) callconv(.c) void;
};

pub extern fn bz_memcpy(dest: [*]u8, dest_len: usize, source: [*]u8, source_len: usize) callconv(.c) void;
