const std = @import("std");
const BuildOptions = @import("build_options");
const bz_io = @import("io.zig");
const _vm = @import("vm.zig");
const VM = _vm.VM;
const GC = @import("GC.zig");
const TryCtx = _vm.TryCtx;
const Init = _vm.Init;
const Ast = @import("Ast.zig");
const o = @import("obj.zig");
const m = @import("mir.zig");
const Chunk = @import("Chunk.zig");
const ExternApi = @import("jit_extern_api.zig").ExternApi;
const SpscQueue = @import("spsc_queue.zig").SpscQueue;
const _v = @import("value.zig");
const Value = _v.Value;
const Double = _v.Double;
const Token = @import("Token.zig");
const ZigType = @import("zigtypes.zig").Type;
const api = @import("buzz_api.zig");
const Perf = @import("Perf.zig");

const log = std.log.scoped(.jit);

const Self = @This();

pub const Error = error{
    CantCompile,
    UnwrappedNull,
    OutOfBound,
    DivisionByZero,
    ReachedMaximumMemoryUsage,
    WriteFailed,
} || std.mem.Allocator.Error || std.fmt.BufPrintError;

pub const StartError = Error || error{CantStartJit};

const Job = struct {
    /// Ast node being compiled (can be the closure's function node or a hotspot)
    node: Ast.Node.Index,
    /// Closure in which the compiled ptr must be set
    closure: *o.ObjClosure,
    /// AST
    ast: Ast.Slice,
};

const OptJump = struct {
    current_insn: std.ArrayList(m.MIR_insn_t),
    alloca: m.MIR_reg_t,

    pub fn deinit(self: *OptJump, allocator: std.mem.Allocator) void {
        self.current_insn.deinit(allocator);
    }
};

const Break = struct {
    break_label: m.MIR_insn_t,
    continue_label: m.MIR_insn_t,
    node: Ast.Node.Index,
};

const Breaks = std.ArrayList(Break);

const State = struct {
    module: m.MIR_module_t,
    prototypes: std.AutoHashMapUnmanaged(ExternApi, m.MIR_item_t) = .empty,

    /// Root closure (not necessarily the one being compiled)
    closure: *o.ObjClosure,
    opt_jumps: std.ArrayList(OptJump) = .empty,

    // Frame related stuff, since we compile one function at a time, we don't stack frames while compiling
    ast: Ast.Slice,
    ast_node: Ast.Node.Index,
    return_counts: bool = false,
    return_emitted: bool = false,

    try_should_handle: ?std.AutoHashMapUnmanaged(*o.ObjTypeDef, void) = null,

    function: ?m.MIR_item_t = null,
    function_native: ?m.MIR_item_t = null,
    function_native_proto: ?m.MIR_item_t = null,

    /// Convenience registers
    ctx_reg: ?m.MIR_reg_t = null,
    vm_reg: ?m.MIR_reg_t = null,

    /// Avoid register name collisions
    registers: std.AutoHashMapUnmanaged([*:0]const u8, usize) = .empty,

    /// Label to jump to when breaking a loop without a label
    break_label: m.MIR_insn_t = null,
    /// Label to jump to when continuing a loop whithout a label
    continue_label: m.MIR_insn_t = null,

    /// Label reached by `out` statements in the current block expression.
    block_expression_out_label: m.MIR_insn_t = null,
    /// Register holding the value produced by `out` in the current block expression.
    block_expression_out_value: ?m.MIR_reg_t = null,

    breaks_label: Breaks = .empty,

    args_buffer: [255]m.MIR_op_t = undefined,

    pub fn deinit(self: *State, allocator: std.mem.Allocator) void {
        self.prototypes.deinit(allocator);
        self.registers.deinit(allocator);
        if (self.try_should_handle) |*try_should_handle| {
            try_should_handle.deinit(allocator);
        }
        self.breaks_label.deinit(allocator);
        for (self.opt_jumps.items) |*opt_jump| {
            opt_jump.deinit(allocator);
        }
        self.opt_jumps.deinit(allocator);
    }
};

process: Init,
perf: ?*Perf = null,
/// We only read the interned strings map, the worker thread can allocate buzz objects since it's not thread safe.
/// But it does not make sense for the Jit to have to allocate any buzz constant since it must have been done by CodeGen first.
gc: *GC,
/// Current compilation state
state: ?State = null,
/// MIR context (only read by worker thread)
ctx: m.MIR_context_t,
/// Call count of all functions
call_count: usize = 0,
/// Queue of things to compile
jobs: SpscQueue(Job),
/// Completed jobs ready to be published by the VM thread
completed_jobs: SpscQueue(CompletedJob),
/// Worker thread
worker: ?std.Thread = null,
/// To stop the worker,
worker_stopped: std.atomic.Value(bool) = .{ .raw = true },
/// MIR doesn't allow generating multiple functions at once, so we keep a set of function to compile
/// Once compiled, the value is set to an array of the native and raw native func_items
functions_queue: std.AutoHashMapUnmanaged(
    Ast.Node.Index,
    ?struct {
        native: ?m.MIR_item_t,
        native_raw: ?m.MIR_item_t,
    },
) = .empty,
/// ObjClosures for which we later compiled the function and need to set it's native and native_raw fields
objclosures_queue: std.AutoHashMapUnmanaged(Ast.Node.Index, *o.ObjClosure) = .empty,
/// External api to link
required_ext_api: std.AutoHashMapUnmanaged(ExternApi, void) = .empty,
/// Modules to load when linking/generating
modules: std.ArrayList(m.MIR_module_t) = .empty,
/// Amount of time passed in JIT
duration: std.Io.Duration = .fromMilliseconds(0),

pub fn init(process: Init, gc: *GC) Error!Self {
    return .{
        .gc = gc,
        .ctx = m.MIR_init(),
        .process = process,
        .jobs = try .initCapacity(gc.allocator, 256),
        .completed_jobs = try .initCapacity(gc.allocator, 256),
    };
}

fn reset(self: *Self) void {
    self.functions_queue.clearRetainingCapacity();
    self.objclosures_queue.clearRetainingCapacity();
    self.required_ext_api.clearRetainingCapacity();
    self.modules.clearRetainingCapacity();

    if (self.state) |*state| {
        state.deinit(self.gc.allocator);
        self.state = null;
    }
}

pub fn deinit(self: *Self) void {
    if (self.worker) |worker| {
        while (!self.worker_stopped.load(.acquire)) {
            self.publishCompleted();
            std.atomic.spinLoopHint();
        }
        worker.join();
    }
    self.publishCompleted();

    self.jobs.deinit(self.gc.allocator);
    self.completed_jobs.deinit(self.gc.allocator);
    self.functions_queue.deinit(self.gc.allocator);
    self.objclosures_queue.deinit(self.gc.allocator);
    self.required_ext_api.deinit(self.gc.allocator);
    self.modules.deinit(self.gc.allocator);
    m.MIR_finish(self.ctx);
}

pub fn compileFunctionIfNeeded(self: *Self, closure: *o.ObjClosure) StartError!bool {
    self.publishCompleted();

    self.call_count += 1;

    switch (closure.function.type_def.resolved_type.?.Function.function_type) {
        .Extern,
        .Script,
        .ScriptEntryPoint,
        .EntryPoint,
        .Repl,
        => return false,
        else => {},
    }

    const function_ast = closure.function.chunk.ast;

    if (function_ast.nodes.items(.jit_status)[closure.function.node] != .compilable or
        function_ast.nodes.items(.compiled)[closure.function.node] != null)
    {
        return false;
    }

    if (BuildOptions.jit_always_on or closure.function.call_count > BuildOptions.jit_call_threshold) {
        const score = closure.function.call_count * function_ast.jitComplexity(closure.function.node).?.score;
        if (score == 0) {
            function_ast.nodes.items(.jit_status)[closure.function.node] = .blacklisted;

            if (BuildOptions.jit_debug) {
                log.info(
                    "Blacklisted function `{s}` for JIT compilation",
                    .{
                        closure.function.type_def.resolved_type.?.Function.name.string,
                    },
                );
            }

            return false;
        }

        if (BuildOptions.jit_always_on or score > BuildOptions.jit_score_threshold) {
            self.compile(function_ast, closure, null) catch |err| {
                if (err == Error.CantCompile) {
                    return false;
                } else {
                    return err;
                }
            };

            return true;
        }
    }

    return false;
}

pub fn compileHotspotIfNeeded(self: *Self, ast: Ast.Slice, frame_closure: *o.ObjClosure, node: Ast.Node.Index) StartError!void {
    self.publishCompleted();

    if (ast.nodes.items(.jit_status)[node] != .compilable or
        ast.nodes.items(.compiled)[node] != null)
    {
        return;
    }

    if (BuildOptions.jit_hotspot_always_on or ast.nodes.items(.count)[node] > BuildOptions.jit_hotspot_threshold) {
        const score = ast.nodes.items(.count)[node] * ast.jitComplexity(node).?.score;
        if (score == 0) {
            ast.nodes.items(.jit_status)[node] = .blacklisted;

            if (BuildOptions.jit_debug) {
                log.info(
                    "Blacklisted hotspot {} ({s}) for JIT compilation",
                    .{
                        node,
                        @tagName(ast.nodes.items(.tag)[node]),
                    },
                );
            }

            return;
        }

        if (BuildOptions.jit_hotspot_always_on or score > BuildOptions.jit_hotspot_score_threshold) {
            self.compile(ast, frame_closure, node) catch |err| {
                if (err == Error.CantCompile) {
                    return;
                } else {
                    return err;
                }
            };
        }
    }
}

pub fn compile(self: *Self, ast: Ast.Slice, closure: *o.ObjClosure, hotspot_node: ?Ast.Node.Index) StartError!void {
    const ast_node = hotspot_node orelse closure.function.node;

    // Is the node already compiled or blacklisted
    switch (ast.nodes.items(.jit_status)[ast_node]) {
        .blacklisted => return error.CantCompile,
        .queued, .generated, .compiled => return,
        .compilable => {},
    }

    if (ast.jitComplexity(ast_node).?.score == 0) {
        if (BuildOptions.jit_debug) {
            log.debug(
                "Not compiling node {s}#{}, it has zero JIT complexity\n",
                .{
                    @tagName(ast.nodes.items(.tag)[ast_node]),
                    ast_node,
                },
            );
        }

        ast.nodes.items(.jit_status)[ast_node] = .blacklisted;

        return error.CantCompile;
    }

    const job = Job{
        .ast = ast,
        .closure = closure,
        .node = ast_node,
    };

    // Mark as not compilable now that it's in the job queue
    ast.nodes.items(.jit_status)[ast_node] = .queued;

    if (BuildOptions.jit_asynchronous) {
        // Put new job in queue
        self.jobs.push(job);

        if (BuildOptions.jit_debug) {
            log.debug(
                "Job queued for node {} and closure {*}",
                .{
                    ast_node,
                    closure,
                },
            );
        }

        // If the worker is not working, start it again
        try self.start();
    } else {
        var completed_job = try self.doJob(&job);
        defer completed_job.deinit(self.gc.allocator);

        self.publishCompletedJob(&completed_job);
        self.reset();
    }
}

pub fn compileFunctionSynchronously(self: *Self, closure: *o.ObjClosure) Error!void {
    self.publishCompleted();

    if (closure.function.native_raw != null) {
        return;
    }

    if (BuildOptions.jit_asynchronous and !self.worker_stopped.load(.acquire)) {
        return error.CantCompile;
    }

    const function_ast = closure.function.chunk.ast;
    const function_node = closure.function.node;

    switch (function_ast.nodes.items(.jit_status)[function_node]) {
        .blacklisted, .generated, .queued => return error.CantCompile,
        .compiled => return,
        .compilable => {},
    }

    if (function_ast.jitComplexity(function_node).?.score == 0) {
        function_ast.nodes.items(.jit_status)[function_node] = .blacklisted;

        return error.CantCompile;
    }

    const job = Job{
        .ast = function_ast,
        .closure = closure,
        .node = function_node,
    };

    function_ast.nodes.items(.jit_status)[function_node] = .queued;

    var completed_job = try self.doJob(&job);
    defer completed_job.deinit(self.gc.allocator);

    self.publishCompletedJob(&completed_job);
    self.reset();
}

pub fn start(self: *Self) StartError!void {
    if (BuildOptions.jit_asynchronous and (self.worker == null or self.worker_stopped.load(.acquire))) {
        if (self.worker) |*worker| {
            worker.detach();
        }

        self.worker_stopped.store(false, .release);

        self.worker = std.Thread.spawn(
            .{},
            work,
            .{self},
        ) catch return error.CantStartJit;

        if (BuildOptions.jit_debug) {
            log.debug("Worker spawned", .{});
        }
    }
}

fn work(self: *Self) Error!void {
    defer self.worker_stopped.store(true, .release);

    while (self.jobs.front()) |job| {
        switch (job.ast.nodes.items(.jit_status)[job.node]) {
            .blacklisted, .generated, .compiled => {
                self.jobs.pop();
                self.reset();
                continue;
            },
            .queued, .compilable => {},
        }

        if (BuildOptions.jit_debug) {
            if (job.node == job.closure.function.node)
                log.info(
                    "Worker starting for compiling function `{s}` with score {}",
                    .{
                        job.closure.function.type_def.resolved_type.?.Function.name.string,
                        job.closure.function.call_count * job.ast.jitComplexity(job.node).?.score,
                    },
                )
            else
                log.info(
                    "Worker starting for hostpot node {} ({s}) witch score {} in function `{s}`",
                    .{
                        job.node,
                        @tagName(job.ast.nodes.items(.tag)[job.node]),
                        job.ast.nodes.items(.count)[job.node] * job.ast.jitComplexity(job.node).?.score,
                        job.closure.function.type_def.resolved_type.?.Function.name.string,
                    },
                );
        }

        const completed_job = self.doJob(job) catch |err| {
            if (err != Error.CantCompile) {
                return err;
            }

            self.jobs.pop();
            self.reset();
            continue;
        };

        self.completed_jobs.push(completed_job);
        self.jobs.pop();
        self.reset();
    }

    if (BuildOptions.jit_debug) {
        log.debug("Worker done", .{});
    }
}

const GeneratedFunction = struct {
    node: Ast.Node.Index,
    closure: ?*o.ObjClosure,
    native: ?*anyopaque,
    native_raw: ?*anyopaque,
};

const CompletedJob = struct {
    root_node: Ast.Node.Index,
    ast: Ast.Slice,
    functions: []GeneratedFunction,

    fn deinit(self: *CompletedJob, allocator: std.mem.Allocator) void {
        allocator.free(self.functions);
    }
};

fn publishCompleted(self: *Self) void {
    while (self.completed_jobs.front()) |completed_job| {
        self.publishCompletedJob(completed_job);
        completed_job.deinit(self.gc.allocator);
        self.completed_jobs.pop();
    }
}

fn publishCompletedJob(_: *Self, completed_job: *CompletedJob) void {
    for (completed_job.functions) |generated| {
        if (generated.closure) |closure| {
            closure.function.native_raw = generated.native_raw;
            closure.function.native = generated.native;
        } else if (generated.node == completed_job.root_node) {
            completed_job.ast.nodes.items(.compiled)[generated.node] = generated.native_raw;
        }

        completed_job.ast.nodes.items(.jit_status)[generated.node] = .compiled;
    }
}

fn queueCollateralFunction(self: *Self, node: Ast.Node.Index, closure: ?*o.ObjClosure) Error!void {
    if (self.state.?.ast.nodes.items(.compiled)[node] != null) {
        return;
    }

    switch (self.state.?.ast.nodes.items(.jit_status)[node]) {
        .blacklisted => return error.CantCompile,
        .generated, .compiled => return,
        .compilable, .queued => {},
    }

    if (closure) |uclosure| {
        try self.objclosures_queue.put(self.gc.allocator, node, uclosure);
    }

    if (!self.functions_queue.contains(node)) {
        try self.functions_queue.put(self.gc.allocator, node, null);
    }

    self.state.?.ast.nodes.items(.jit_status)[node] = .queued;
}

fn queueObjectMethodCollateral(self: *Self, object_type: *o.ObjTypeDef, method_index: usize) Error!void {
    for (self.state.?.closure.globals.items) |global| {
        if (!global.isObj()) {
            continue;
        }

        const object = o.ObjObject.cast(global.obj()) orelse continue;
        if (object.type_def != object_type) {
            continue;
        }

        const method_value = object.fields[method_index];
        if (!method_value.isObj()) {
            return;
        }

        const closure = o.ObjClosure.cast(method_value.obj()) orelse return;
        try self.queueCollateralFunction(closure.function.node, closure);

        return;
    }
}

fn doJob(self: *Self, job: *const Job) Error!CompletedJob {
    var perf_scope = Perf.start(self.perf, .jit);
    defer perf_scope.end();

    const start_timestamp = std.Io.Clock.Timestamp.now(self.process.io, .awake);
    defer {
        const duration = start_timestamp.untilNow(self.process.io).raw;

        if (BuildOptions.jit_debug) {
            const time = duration.toMilliseconds();

            if (job.node == job.closure.function.node) {
                log.info(
                    "Finished job function `{s}` with score {} in {}ms",
                    .{
                        job.closure.function.type_def.resolved_type.?.Function.name.string,
                        job.closure.function.call_count * job.ast.jitComplexity(job.node).?.score,
                        time,
                    },
                );
            } else {
                log.info(
                    "Finished job for hostpot node {} ({s}) witch score {} in function `{s}` in {}ms",
                    .{
                        job.node,
                        @tagName(job.ast.nodes.items(.tag)[job.node]),
                        job.ast.nodes.items(.count)[job.node] * job.ast.jitComplexity(job.node).?.score,
                        job.closure.function.type_def.resolved_type.?.Function.name.string,
                        time,
                    },
                );
            }
        }
    }

    // Remember we need to set this function's fields. Hotspot jobs are tied to
    // a closure for context, but their native code belongs to the AST node, not
    // to the enclosing function.
    if (!job.ast.nodes.items(.tag)[job.node].isHotspot()) {
        try self.objclosures_queue.put(
            self.gc.allocator,
            job.node,
            job.closure,
        );
    }

    // Build the function
    try self.buildFunction(job.ast, job.closure, job.node);

    // Did we encounter other functions to compile?
    var it = self.functions_queue.iterator();
    while (it.next()) |kv| {
        const node = kv.key_ptr.*;

        if (kv.value_ptr.* == null) {
            // Does it have an associated closure?
            const sub_closure = self.objclosures_queue.get(node);

            if (BuildOptions.jit_debug) {
                log.debug(
                    "Building collateral function node #{}\n",
                    .{
                        node,
                    },
                );
            }

            try self.buildFunction(job.ast, sub_closure, node);

            // Building a new function might have added functions in the queue, so we reset the iterator
            it = self.functions_queue.iterator();
        }
    }

    // Load modules
    for (self.modules.items) |module| {
        m.MIR_load_module(self.ctx, module);
    }

    try self.loadRequiredExternalApi();

    // Link everything together
    m.MIR_link(self.ctx, m.MIR_set_lazy_gen_interface, null);

    m.MIR_gen_init(self.ctx);
    defer m.MIR_gen_finish(self.ctx);

    var generated_functions = std.ArrayList(GeneratedFunction).empty;
    errdefer generated_functions.deinit(self.gc.allocator);

    // Generate all needed functions before publishing them on the VM thread.
    var it2 = self.functions_queue.iterator();
    while (it2.next()) |kv| {
        const node = kv.key_ptr.*;
        const items = kv.value_ptr.*.?;

        try generated_functions.append(
            self.gc.allocator,
            .{
                .node = node,
                .closure = self.objclosures_queue.get(node),
                .native = if (items.native) |item| m.MIR_gen(self.ctx, item) else null,
                .native_raw = if (items.native_raw) |item| m.MIR_gen(self.ctx, item) else null,
            },
        );

        job.ast.nodes.items(.jit_status)[node] = .generated;
    }

    if (BuildOptions.jit_debug) {
        log.debug(
            "Job for node {} and closure {*} finished",
            .{
                job.node,
                job.closure,
            },
        );
    }

    return .{
        .root_node = job.node,
        .ast = job.ast,
        .functions = try generated_functions.toOwnedSlice(self.gc.allocator),
    };
}

fn getString(self: *Self, string: []const u8) Error!*o.ObjString {
    return self.gc.strings.get(string) orelse if (BuildOptions.jit_always_on)
        try self.gc.copyString(string) // In this case, we did not run bytecode even once so strings are likely not interned
    else
        error.CantCompile;
}

fn loadRequiredExternalApi(self: *Self) Error!void {
    var it_ext = self.required_ext_api.iterator();
    while (it_ext.next()) |kv| {
        switch (kv.key_ptr.*) {
            .RawFn, .NativeFn => {},
            else => m.MIR_load_external(
                self.ctx,
                kv.key_ptr.*.name(),
                kv.key_ptr.*.ptr(),
            ),
        }
    }
}

fn getQualifiedName(self: *Self, node: Ast.Node.Index, raw: bool) ![]const u8 {
    const tag = self.state.?.ast.nodes.items(.tag)[node];

    switch (tag) {
        .Function => {
            const components = self.state.?.ast.nodes.items(.components)[node].Function;
            const type_defs = self.state.?.ast.nodes.items(.type_def);

            const function_def = type_defs[node].?.resolved_type.?.Function;
            const function_type = function_def.function_type;
            const name = function_def.name.string;

            var qualified_name = std.Io.Writer.Allocating.init(self.gc.allocator);

            try qualified_name.writer.writeAll(name);

            // Main and script are not allowed to be compiled
            std.debug.assert(function_type != .ScriptEntryPoint and function_type != .Script);

            // Don't qualify extern functions
            if (function_type != .Extern) {
                try qualified_name.writer.print(
                    ".{}.n{}",
                    .{
                        components.id,
                        node,
                    },
                );
            }
            if (function_type != .Extern and raw) {
                try qualified_name.writer.writeAll(".raw");
            }
            try qualified_name.writer.writeByte(0);

            return qualified_name.toOwnedSlice();
        },

        .For,
        .ForEach,
        .While,
        => {
            var qualified_name = std.Io.Writer.Allocating.init(self.gc.allocator);

            try qualified_name.writer.print(
                "{s}#{d}\x00",
                .{
                    @tagName(tag),
                    node,
                },
            );

            return qualified_name.toOwnedSlice();
        },

        else => {
            if (BuildOptions.debug) {
                bz_io.print(
                    self.vm.io,
                    "Ast {s} node are not valid hotspots",
                    .{
                        @tagName(tag),
                    },
                );
            }

            unreachable;
        },
    }
}

fn buildFunction(self: *Self, ast: Ast.Slice, closure: ?*o.ObjClosure, ast_node: Ast.Node.Index) Error!void {
    self.state = .{
        .ast = ast,
        .module = undefined,
        .ast_node = ast_node,
        .closure = closure orelse self.state.?.closure,
    };

    const tag = self.state.?.ast.nodes.items(.tag)[ast_node];
    const qualified_name = try self.getQualifiedName(
        ast_node,
        false,
    );
    defer self.gc.allocator.free(qualified_name);
    const raw_qualified_name = try self.getQualifiedName(
        ast_node,
        true,
    );
    defer self.gc.allocator.free(raw_qualified_name);

    const module = m.MIR_new_module(self.ctx, @ptrCast(qualified_name));
    defer m.MIR_finish_module(self.ctx);

    try self.modules.append(self.gc.allocator, module);

    self.state.?.module = module;

    _ = (if (tag.isHotspot())
        self.generateHotspotFunction(ast_node)
    else
        self.generateNode(ast_node)) catch |err| {
        if (err == Error.CantCompile) {
            if (BuildOptions.jit_debug) {
                log.debug("Not compiling `{s}`, likely because it uses a fiber\n", .{qualified_name});
            }

            m.MIR_finish_func(self.ctx);

            _ = self.functions_queue.remove(ast_node);
            _ = self.objclosures_queue.remove(ast_node);
            ast.nodes.items(.jit_status)[ast_node] = .blacklisted;
        }

        return err;
    };

    // Export generated function so it can be linked
    _ = m.MIR_new_export(self.ctx, @ptrCast(raw_qualified_name));
    _ = m.MIR_new_export(self.ctx, @ptrCast(qualified_name));

    if (BuildOptions.jit_debug) {
        _ = std.mem.replace(
            u8,
            qualified_name,
            "/",
            ".",
            @constCast(qualified_name),
        );

        self.outputModule(qualified_name, module);
    }
}

const Generator = *const fn (self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t;

const generators = std.EnumArray(Ast.Node.Tag, Generator).initDefault(
    shouldNotBeGenerated,
    .{
        .Boolean = generateBoolean,
        .Double = generateDouble,
        .Integer = generateInteger,
        .UnsignedInteger = generateUnsignedInteger,
        .StringLiteral = generateStringLiteral,
        .Null = generateNull,
        .Void = generateVoid,
        .String = generateString,
        .Expression = generateExpression,
        .GenericResolve = generateGenericResolve,
        .Grouping = generateGrouping,
        .Function = generateFunction,
        .FunDeclaration = generateFunDeclaration,
        .VarDeclaration = generateVarDeclaration,
        .Block = generateBlock,
        .BlockExpression = generateBlockExpression,
        .Out = generateOut,
        .Call = generateCall,
        .NamedVariable = generateNamedVariable,
        .Return = generateReturn,
        .If = generateIf,
        .Binary = generateBinary,
        .While = generateWhile,
        .DoUntil = generateDoUntil,
        .For = generateFor,
        .Break = generateBreak,
        .Continue = generateContinue,
        .List = generateList,
        .Range = generateRange,
        .Dot = generateDot,
        .Subscript = generateSubscript,
        .Map = generateMap,
        .Match = generateMatch,
        .Is = generateIs,
        .As = generateAs,
        .Try = generateTry,
        .Throw = generateThrow,
        .Unwrap = generateUnwrap,
        .ObjectInit = generateObjectInit,
        .ForceUnwrap = generateForceUnwrap,
        .Unary = generateUnary,
        .Pattern = generatePattern,
        .ForEach = generateForEach,
        .TypeExpression = generateTypeExpression,
        .TypeOfExpression = generateTypeOfExpression,
        .AnonymousEnumCase = generateAnonymousEnumCase,
        .AsyncCall = cantCompile,
        .Resume = cantCompile,
        .Resolve = cantCompile,
        .Yield = cantCompile,
    },
);

fn generateNode(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const tag = self.state.?.ast.nodes.items(.tag)[node];
    const constant = if (!BuildOptions.jit_always_on) // If jit always on, we avoid constant folding to check that every path works once jit compiled
        self.state.?.ast.nodes.items(.value)[node] orelse
            // When async, we can't do toValue
            if (!BuildOptions.jit_asynchronous and try self.state.?.ast.isConstant(self.gc.allocator, node))
                try self.state.?.ast.toValue(node, self.gc)
            else
                null
    else
        null;

    var value = if (constant != null)
        m.MIR_new_uint_op(self.ctx, constant.?.val)
    else
        try generators.get(tag)(self, node);

    if (tag != .Break and tag != .Continue and tag != .Out) {
        // Patch opt jumps if needed
        if (self.state.?.ast.nodes.items(.patch_opt_jumps)[node]) {
            value = try self.patchOptJumps(node, value.?);
        }
        // Close scope if needed
        if (constant == null or tag != .Range) { // Range creates locals for its limits, but we don't push anything if its constant
            try self.closeScope(node);
        }
    }

    return value;
}

/// Patches pending optional-chain jumps and returns the register containing the resolved value.
fn patchOptJumps(self: *Self, node: Ast.Node.Index, value: m.MIR_op_t) !m.MIR_op_t {
    std.debug.assert(self.state.?.ast.nodes.items(.patch_opt_jumps)[node]);
    std.debug.assert(self.state.?.opt_jumps.items.len > 0);

    var opt_jump = self.state.?.opt_jumps.pop().?;
    const out_label = m.MIR_new_label(self.ctx);

    // We reached here, means nothing was null, set the alloca with the value and use it as the node return value.
    self.MOV(
        m.MIR_new_reg_op(self.ctx, opt_jump.alloca),
        value,
    );

    self.JMP(out_label);

    // Patch opt blocks with the branching.
    for (opt_jump.current_insn.items) |current_insn| {
        m.MIR_insert_insn_after(
            self.ctx,
            self.state.?.function.?,
            current_insn,
            m.MIR_new_insn_arr(
                self.ctx,
                @backingInt(m.MIR_Instruction.BEQ),
                3,
                &.{
                    m.MIR_new_label_op(self.ctx, out_label),
                    m.MIR_new_reg_op(self.ctx, opt_jump.alloca),
                    m.MIR_new_uint_op(self.ctx, Value.Null.val),
                },
            ),
        );
    }

    self.append(out_label);

    opt_jump.deinit(self.gc.allocator);

    return m.MIR_new_reg_op(self.ctx, opt_jump.alloca);
}

fn closeScope(self: *Self, node: Ast.Node.Index) !void {
    if (self.state.?.ast.nodes.items(.ends_scope)[node]) |closing| {
        for (closing) |close| {
            if (close.opcode == .OP_CLOSE_UPVALUE) {
                try self.buildCloseUpValues();
            } else if (close.opcode == .OP_POP) {
                try self.buildPop(null);
            } else {
                unreachable;
            }
        }
    }
}

fn buildCloseUpValues(self: *Self) !void {
    const ctx_reg = self.state.?.ctx_reg.?;
    const stack_top_ptr_base = try self.REG("stack_top_ptr_base", m.MIR_T_I64);
    const stack_top_base = try self.REG("stack_top_base", m.MIR_T_I64);
    const index = try self.REG("index", m.MIR_T_I64);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    // *[*]Value
    const stack_top_ptr = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        @offsetOf(o.NativeCtx, "stack_top"),
        ctx_reg,
        index,
        1,
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_ptr_base),
        stack_top_ptr,
    );

    // [*]Value
    const stack_top = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        0,
        stack_top_ptr_base,
        index,
        1,
    );

    // Store value on stack top
    self.SUB(
        m.MIR_new_reg_op(self.ctx, stack_top_base),
        stack_top,
        m.MIR_new_uint_op(self.ctx, @sizeOf(u64)),
    );

    try self.buildExternApiCall(
        .bz_closeUpValues,
        null,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            m.MIR_new_reg_op(self.ctx, stack_top_base),
        },
    );
}

fn buildStackPtr(self: *Self, distance: usize) !m.MIR_op_t {
    const ctx_reg = self.state.?.ctx_reg.?;
    const stack_top_ptr_base = try self.REG("stack_top_ptr_base", m.MIR_T_I64);
    const stack_top_base = try self.REG("stack_top_base", m.MIR_T_I64);
    const index = try self.REG("index", m.MIR_T_I64);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    // *[*]Value
    const stack_top_ptr = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        @offsetOf(o.NativeCtx, "stack_top"),
        ctx_reg,
        index,
        1,
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_ptr_base),
        stack_top_ptr,
    );

    // [*]Value
    const stack_top = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        0,
        stack_top_ptr_base,
        index,
        1,
    );

    // Store value on stack top
    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_base),
        stack_top,
    );

    const ptr = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("ptr", m.MIR_T_I64),
    );

    self.SUB(
        ptr,
        stack_top,
        m.MIR_new_uint_op(self.ctx, (1 + distance) * @sizeOf(u64)),
    );

    return ptr;
}

/// Writes a value into a live VM stack slot below the current stack top.
fn buildStackSet(self: *Self, distance: usize, value: m.MIR_op_t) !void {
    const stack_ptr = try self.buildStackPtr(distance);
    const index = try self.REG("index", m.MIR_T_I64);
    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    self.MOV(
        m.MIR_new_mem_op(self.ctx, m.MIR_T_I64, 0, stack_ptr.u.reg, index, 1),
        value,
    );
}

fn buildPush(self: *Self, value: m.MIR_op_t) !void {
    const ctx_reg = self.state.?.ctx_reg.?;
    const stack_top_ptr_base = try self.REG("stack_top_ptr_base", m.MIR_T_I64);
    const stack_top_base = try self.REG("stack_top_base", m.MIR_T_I64);
    const index = try self.REG("index", m.MIR_T_I64);

    // Avoid intertwining the push and its value expression
    const value_reg = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("value", m.MIR_T_I64),
    );
    self.MOV(value_reg, value);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    // *[*]Value
    const stack_top_ptr = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        @offsetOf(o.NativeCtx, "stack_top"),
        ctx_reg,
        index,
        1,
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_ptr_base),
        stack_top_ptr,
    );

    // [*]Value
    const stack_top = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        0,
        stack_top_ptr_base,
        index,
        1,
    );

    // Store value on stack top
    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_base),
        stack_top,
    );

    const top = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        0,
        stack_top_base,
        index,
        1,
    );

    self.MOV(
        top,
        value_reg,
    );

    // Increment stack top
    self.ADD(
        stack_top,
        m.MIR_new_reg_op(self.ctx, stack_top_base),
        m.MIR_new_uint_op(self.ctx, @sizeOf(u64)),
    );
}

// FIXME: we should not need 3 MOV to get to the value?
fn buildPop(self: *Self, dest: ?m.MIR_op_t) !void {
    const ctx_reg = self.state.?.ctx_reg.?;
    const stack_top_ptr_base = try self.REG("stack_top_ptr_base", m.MIR_T_I64);
    const stack_top_base = try self.REG("stack_top_base", m.MIR_T_I64);
    const index = try self.REG("index", m.MIR_T_I64);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    // *[*]Value
    const stack_top_ptr = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        @offsetOf(o.NativeCtx, "stack_top"),
        ctx_reg,
        index,
        1,
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_ptr_base),
        stack_top_ptr,
    );

    // [*]Value
    const stack_top = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        0,
        stack_top_ptr_base,
        index,
        1,
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_base),
        stack_top,
    );

    // Decrement stack top
    self.SUB(
        stack_top,
        m.MIR_new_reg_op(self.ctx, stack_top_base),
        m.MIR_new_uint_op(self.ctx, @sizeOf(u64)),
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_base),
        stack_top,
    );

    // Store new top in result reg
    if (dest) |into| {
        const top = m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_P,
            0,
            stack_top_base,
            index,
            1,
        );

        self.MOV(
            into,
            top,
        );
    }
}

fn buildPeek(self: *Self, distance: u32, dest: m.MIR_op_t) !void {
    const ctx_reg = self.state.?.ctx_reg.?;
    const stack_top_ptr_base = try self.REG("stack_top_ptr_base", m.MIR_T_I64);
    const stack_top_base = try self.REG("stack_top_base", m.MIR_T_I64);
    const index = try self.REG("index", m.MIR_T_I64);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    // *[*]Value
    const stack_top_ptr = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        @offsetOf(o.NativeCtx, "stack_top"),
        ctx_reg,
        index,
        1,
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_ptr_base),
        stack_top_ptr,
    );

    // [*]Value
    const stack_top = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        0,
        stack_top_ptr_base,
        index,
        1,
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_base),
        stack_top,
    );

    const top = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        (-1 - @as(i32, @intCast(distance))) * @sizeOf(u64),
        stack_top_base,
        index,
        1,
    );

    self.MOV(dest, top);
}

fn buildGetLocal(self: *Self, slot: usize) !m.MIR_op_t {
    const ctx_reg = self.state.?.ctx_reg.?;
    const index = try self.REG("index", m.MIR_T_I64);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    const base = try self.REG("base", m.MIR_T_I64);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, base),
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_U64,
            @offsetOf(o.NativeCtx, "base"),
            ctx_reg,
            index,
            @sizeOf(u64),
        ),
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, slot),
    );

    // Avoid intertwining the get local and its value expression
    const value_reg = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("value", m.MIR_T_I64),
    );
    self.MOV(
        value_reg,
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_U64,
            0,
            base,
            index,
            @sizeOf(u64),
        ),
    );

    return value_reg;
}

fn buildSetLocal(self: *Self, slot: usize, value: m.MIR_op_t) !void {
    const ctx_reg = self.state.?.ctx_reg.?;
    const index = try self.REG("index", m.MIR_T_I64);
    const base = try self.REG("base", m.MIR_T_I64);

    // Avoid intertwining the set local and its value expression
    const value_reg = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("value", m.MIR_T_I64),
    );
    self.MOV(value_reg, value);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, base),
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_U64,
            @offsetOf(o.NativeCtx, "base"),
            ctx_reg,
            index,
            0,
        ),
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, slot),
    );

    const local = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_U64,
        0,
        base,
        index,
        @sizeOf(u64),
    );

    self.MOV(local, value_reg);
}

fn buildGetGlobal(self: *Self, slot: usize) !m.MIR_op_t {
    const ctx_reg = self.state.?.ctx_reg.?;
    const index = try self.REG("index", m.MIR_T_I64);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    const globals = try self.REG("globals", m.MIR_T_I64);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, globals),
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_P,
            @offsetOf(o.NativeCtx, "globals"),
            ctx_reg,
            index,
            @sizeOf(u64),
        ),
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, slot),
    );

    return m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_U64,
        0,
        globals,
        index,
        @sizeOf(u64),
    );
}

fn buildSetGlobal(self: *Self, slot: usize, value: m.MIR_op_t) !void {
    const ctx_reg = self.state.?.ctx_reg.?;
    const index = try self.REG("index", m.MIR_T_I64);
    const globals = try self.REG("globals", m.MIR_T_I64);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, globals),
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_U64,
            @offsetOf(o.NativeCtx, "globals"),
            ctx_reg,
            index,
            0,
        ),
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, slot),
    );

    const global = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_U64,
        0,
        globals,
        index,
        @sizeOf(u64),
    );

    self.MOV(global, value);
}

fn buildValueToBoolean(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) void {
    self.EQ(
        dest,
        value,
        m.MIR_new_uint_op(self.ctx, Value.TrueMask),
    );
}

fn buildValueFromBoolean(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) void {
    const true_label = m.MIR_new_label(self.ctx);
    const out_label = m.MIR_new_label(self.ctx);

    self.BEQ(
        m.MIR_new_label_op(self.ctx, true_label),
        value,
        m.MIR_new_uint_op(self.ctx, 1),
    );

    self.MOV(
        dest,
        m.MIR_new_uint_op(self.ctx, Value.False.val),
    );

    self.JMP(out_label);

    self.append(true_label);

    self.MOV(
        dest,
        m.MIR_new_uint_op(self.ctx, Value.True.val),
    );

    self.append(out_label);
}

fn buildValueToInteger(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    const inter = m.MIR_new_reg_op(
        self.ctx,
        try self.REG(
            "inter",
            m.MIR_T_I64,
        ),
    );

    // Extract i48
    self.AND(
        inter,
        value,
        m.MIR_new_uint_op(self.ctx, 0xffffffffffff),
    );

    const is_neg = m.MIR_new_reg_op(
        self.ctx,
        try self.REG(
            "is_neg",
            m.MIR_T_I64,
        ),
    );

    const out_label = m.MIR_new_label(self.ctx);
    self.AND(
        is_neg,
        inter,
        m.MIR_new_uint_op(self.ctx, 1 << 47),
    );

    // If 48th bit is 1, means the i48 is negative
    self.BEQ(
        m.MIR_new_label_op(self.ctx, out_label),
        is_neg,
        m.MIR_new_uint_op(self.ctx, 0),
    );

    // Extend sign by filling upper bits with 1s
    self.OR(
        inter,
        inter,
        m.MIR_new_uint_op(self.ctx, @bitCast(~@as(i64, 0xFFFFFFFFFFFF))),
    );

    self.append(out_label);

    self.MOV(dest, inter);
}

fn buildValueFromInteger(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) void {
    // Get rid of upper bits
    self.AND(
        dest,
        value,
        m.MIR_new_uint_op(self.ctx, @bitCast(@as(i64, 0xFFFFFFFFFFFF))),
    );

    self.OR(
        dest,
        m.MIR_new_uint_op(self.ctx, Value.IntegerMask),
        dest,
    );
}

fn buildValueToUnsignedInteger(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    const inter = m.MIR_new_reg_op(
        self.ctx,
        try self.REG(
            "inter_unsigned",
            m.MIR_T_I64,
        ),
    );

    // Extract u48
    self.AND(
        inter,
        value,
        m.MIR_new_uint_op(self.ctx, 0xffffffffffff),
    );

    self.MOV(dest, inter);
}

fn buildValueFromUnsignedInteger(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    const inter = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("inter_unsigned_value", m.MIR_T_I64),
    );

    // Get rid of upper bits
    self.AND(
        inter,
        value,
        m.MIR_new_uint_op(self.ctx, 0xffffffffffff),
    );

    self.OR(
        inter,
        m.MIR_new_uint_op(self.ctx, Value.UnsignedIntegerMask),
        inter,
    );

    self.MOV(dest, inter);
}

fn buildValueToObj(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) void {
    self.NOT(dest, m.MIR_new_uint_op(self.ctx, Value.PointerMask));
    self.AND(dest, value, dest);
}

fn buildValueFromObj(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) void {
    self.OR(
        dest,
        m.MIR_new_uint_op(self.ctx, Value.PointerMask),
        value,
    );
}

fn buildValueToCString(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    try self.buildExternApiCall(
        .bz_valueToCString,
        dest,
        &.{value},
    );
}

fn buildValueToOptionalCString(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    const null_label = m.MIR_new_label(self.ctx);

    self.MOV(
        dest,
        m.MIR_new_uint_op(self.ctx, 0),
    );

    self.BEQ(
        m.MIR_new_label_op(self.ctx, null_label),
        value,
        m.MIR_new_uint_op(self.ctx, Value.Null.val),
    );

    try self.buildExternApiCall(
        .bz_valueToCString,
        dest,
        &.{value},
    );

    self.append(null_label);
}

fn buildValueFromCString(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    try self.buildExternApiCall(
        .bz_stringToValueZ,
        dest,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            value,
        },
    );
}

fn buildValueFromOptionalCString(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    const null_label = m.MIR_new_label(self.ctx);

    self.MOV(
        dest,
        m.MIR_new_uint_op(self.ctx, Value.Null.val),
    );

    self.BEQ(
        m.MIR_new_label_op(self.ctx, null_label),
        value,
        m.MIR_new_uint_op(self.ctx, 0),
    );

    try self.buildExternApiCall(
        .bz_stringToValueZ,
        dest,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            value,
        },
    );

    self.append(null_label);
}

fn buildValueToUserData(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    try self.buildExternApiCall(
        .bz_getUserDataPtr,
        dest,
        &.{value},
    );
}

fn buildValueToForeignContainerPtr(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    try self.buildExternApiCall(
        .bz_valueToForeignContainerPtr,
        dest,
        &.{value},
    );
}

fn buildValueFromForeignContainerPtr(self: *Self, type_def: *o.ObjTypeDef, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    try self.buildExternApiCall(
        .bz_newForeignContainerFromSlice,
        dest,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            m.MIR_new_uint_op(self.ctx, @intFromPtr(type_def)),
            value,
            m.MIR_new_uint_op(self.ctx, type_def.resolved_type.?.ForeignContainer.zig_type.size()),
        },
    );
}

fn buildValueFromOptionalForeignContainerPtr(self: *Self, type_def: *o.ObjTypeDef, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    const null_label = m.MIR_new_label(self.ctx);

    self.MOV(
        dest,
        m.MIR_new_uint_op(self.ctx, Value.Null.val),
    );

    self.BEQ(
        m.MIR_new_label_op(self.ctx, null_label),
        value,
        m.MIR_new_uint_op(self.ctx, 0),
    );

    try self.buildExternApiCall(
        .bz_newForeignContainerFromSlice,
        dest,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            m.MIR_new_uint_op(self.ctx, @intFromPtr(type_def)),
            value,
            m.MIR_new_uint_op(self.ctx, type_def.resolved_type.?.ForeignContainer.zig_type.size()),
        },
    );

    self.append(null_label);
}

fn buildValueToOptionalForeignContainerPtr(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    const null_label = m.MIR_new_label(self.ctx);

    self.MOV(
        dest,
        m.MIR_new_uint_op(self.ctx, 0),
    );

    self.BEQ(
        m.MIR_new_label_op(self.ctx, null_label),
        value,
        m.MIR_new_uint_op(self.ctx, Value.Null.val),
    );

    try self.buildExternApiCall(
        .bz_valueToForeignContainerPtr,
        dest,
        &.{value},
    );

    self.append(null_label);
}

fn buildValueFromUserData(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    try self.buildExternApiCall(
        .bz_newUserData,
        dest,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            value,
        },
    );
}

fn buildValueFromOptionalUserData(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    const null_label = m.MIR_new_label(self.ctx);

    self.MOV(
        dest,
        m.MIR_new_uint_op(self.ctx, Value.Null.val),
    );

    self.BEQ(
        m.MIR_new_label_op(self.ctx, null_label),
        value,
        m.MIR_new_uint_op(self.ctx, 0),
    );

    try self.buildExternApiCall(
        .bz_newUserData,
        dest,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            value,
        },
    );

    self.append(null_label);
}

fn buildValueToOptionalUserData(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    const null_label = m.MIR_new_label(self.ctx);

    self.MOV(
        dest,
        m.MIR_new_uint_op(self.ctx, 0),
    );

    self.BEQ(
        m.MIR_new_label_op(self.ctx, null_label),
        value,
        m.MIR_new_uint_op(self.ctx, Value.Null.val),
    );

    try self.buildExternApiCall(
        .bz_getUserDataPtr,
        dest,
        &.{value},
    );

    self.append(null_label);
}

fn buildValueFromFloat(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    // Buzz stores numbers as f64, so widen the Zig f32 result before tagging it.
    const tmp_double = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("tmp_double", m.MIR_T_D),
    );
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.F2D),
            2,
            &.{ tmp_double, value },
        ),
    );
    try self.buildValueFromDouble(tmp_double, dest);
}

fn buildValueFromDouble(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    // Allocate memory
    const block = try self.REG("call_block", m.MIR_T_I64);
    self.BSTART(block);
    defer self.BEND(block); // release alloca after result is put in dest registry
    const addr = self.REG("cast", m.MIR_T_I64) catch unreachable;
    self.ALLOCA(addr, @sizeOf(u64));

    // Put the value in it as double
    self.DMOV(
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_D,
            0,
            addr,
            0,
            0,
        ),
        value,
    );

    // Take it out as u64
    self.MOV(
        dest,
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_U64,
            0,
            addr,
            0,
            0,
        ),
    );
}

fn buildValueToDouble(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    // Allocate memory
    const block = try self.REG("call_block", m.MIR_T_I64);
    self.BSTART(block);
    defer self.BEND(block); // release alloca after result is put in dest registry
    const addr = self.REG("cast", m.MIR_T_I64) catch unreachable;
    self.ALLOCA(addr, @sizeOf(u64));

    // Put the value in it as u64
    self.MOV(
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_U64,
            0,
            addr,
            0,
            0,
        ),
        value,
    );

    // Take it out as double
    self.DMOV(
        dest,
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_D,
            0,
            addr,
            0,
            0,
        ),
    );
}

fn buildValueToFloat(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    // Read the Buzz f64 payload, then narrow it numerically to Zig's f32.
    const block = try self.REG("call_block", m.MIR_T_I64);
    self.BSTART(block);
    defer self.BEND(block); // release alloca after result is put in dest registry
    const addr = self.REG("cast", m.MIR_T_I64) catch unreachable;
    self.ALLOCA(addr, @sizeOf(u64));

    self.MOV(
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_U64,
            0,
            addr,
            0,
            0,
        ),
        value,
    );

    const tmp_double = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("tmp_double", m.MIR_T_D),
    );
    self.DMOV(
        tmp_double,
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_D,
            0,
            addr,
            0,
            0,
        ),
    );
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.D2F),
            2,
            &.{ dest, tmp_double },
        ),
    );
}

fn buildValueToForeignContainer(self: *Self, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    const index = try self.REG("index", m.MIR_T_I64);
    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    const foreign = try self.REG("foreign", m.MIR_T_P);
    try self.buildExternApiCall(
        .bz_valueToForeignContainerPtr,
        m.MIR_new_reg_op(self.ctx, foreign),
        &.{value},
    );

    self.MOV(
        dest,
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_P,
            0,
            foreign,
            index,
            0,
        ),
    );
}

fn buildReturn(self: *Self, value: m.MIR_op_t) !void {
    const ctx_reg = self.state.?.ctx_reg.?;
    const index = try self.REG("index", m.MIR_T_I64);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    // Get base
    // [*]Value
    const base = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        @offsetOf(o.NativeCtx, "base"),
        ctx_reg,
        index,
        1,
    );

    try self.buildExternApiCall(
        .bz_closeUpValues,
        null,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            base,
        },
    );

    // *[*]Value
    const stack_top_ptr = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        @offsetOf(o.NativeCtx, "stack_top"),
        ctx_reg,
        index,
        1,
    );

    // Reset stack_top to base
    self.MOV(try self.LOAD(stack_top_ptr), base);

    // If return whithin hotspot, push value, return 1 so the return is forwarded to caller
    if (self.state.?.ast.nodes.items(.tag)[self.state.?.ast_node].isHotspot()) {
        try self.buildPush(value);

        self.RET(m.MIR_new_int_op(self.ctx, 1));

        return;
    }

    // Do return
    self.RET(value);
}

// Unwrap buzz value to its raw mir Value
fn unwrap(self: *Self, def_type: o.ObjTypeDef.Type, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    return switch (def_type) {
        .Boolean => self.buildValueToBoolean(value, dest),
        .Integer => self.buildValueToInteger(value, dest),
        .UnsignedInteger => self.buildValueToUnsignedInteger(value, dest),
        .Double => try self.buildValueToDouble(value, dest),
        .Void => self.MOV(dest, value),
        .String,
        .Pattern,
        .ObjectInstance,
        .Object,
        .Protocol,
        .ProtocolInstance,
        .Enum,
        .EnumInstance,
        .List,
        .Map,
        .Function,
        .Type,
        .Fiber,
        .UserData,
        .Range,
        => self.buildValueToObj(value, dest),
        .ForeignContainer => try self.buildValueToForeignContainer(value, dest),
        .Placeholder,
        .Generic,
        .Any,
        => unreachable,
    };
}

// Wrap mir value to buzz Value
fn wrap(self: *Self, def_type: o.ObjTypeDef.Type, value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    return switch (def_type) {
        .Boolean => self.buildValueFromBoolean(value, dest),
        .Integer => self.buildValueFromInteger(value, dest),
        .UnsignedInteger => try self.buildValueFromUnsignedInteger(value, dest),
        .Double => try self.buildValueFromDouble(value, dest),
        .Void => self.MOV(dest, m.MIR_new_uint_op(self.ctx, Value.Void.val)),
        .String,
        .Pattern,
        .ObjectInstance,
        .Object,
        .Protocol,
        .ProtocolInstance,
        .Enum,
        .EnumInstance,
        .List,
        .Map,
        .Function,
        .Type,
        .Fiber,
        .UserData,
        .Range,
        => self.buildValueFromObj(value, dest),
        .ForeignContainer,
        .Placeholder,
        .Generic,
        .Any,
        => unreachable,
    };
}

fn buildExternApiCall(self: *Self, method: ExternApi, dest: ?m.MIR_op_t, args: []const m.MIR_op_t) !void {
    self.state.?.args_buffer[0] = m.MIR_new_ref_op(self.ctx, try method.declare(self));
    self.state.?.args_buffer[1] = m.MIR_new_ref_op(self.ctx, m.MIR_new_import(self.ctx, method.name()));
    if (dest) |udest| {
        self.state.?.args_buffer[2] = udest;
    }
    const off: usize = if (dest != null) 3 else 2;
    std.mem.copyForwards(
        m.MIR_op_t,
        self.state.?.args_buffer[off..],
        args,
    );

    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.CALL),
            off + args.len,
            &self.state.?.args_buffer,
        ),
    );
}

fn cantCompile(_: *Self, _: Ast.Node.Index) Error!?m.MIR_op_t {
    return Error.CantCompile;
}

fn shouldNotBeGenerated(_: *Self, _: Ast.Node.Index) Error!?m.MIR_op_t {
    unreachable;
}

fn generateBoolean(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    return m.MIR_new_uint_op(
        self.ctx,
        Value.fromBoolean(self.state.?.ast.nodes.items(.components)[node].Boolean).val,
    );
}

fn generateDouble(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    return m.MIR_new_uint_op(
        self.ctx,
        Value.fromDouble(self.state.?.ast.nodes.items(.components)[node].Double).val,
    );
}

fn generateInteger(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    return m.MIR_new_uint_op(
        self.ctx,
        Value.fromInteger(self.state.?.ast.nodes.items(.components)[node].Integer).val,
    );
}

/// Generates an unsigned integer literal as a tagged Buzz value.
fn generateUnsignedInteger(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    return m.MIR_new_uint_op(
        self.ctx,
        Value.fromUnsignedInteger(self.state.?.ast.nodes.items(.components)[node].UnsignedInteger).val,
    );
}

fn generateStringLiteral(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    return m.MIR_new_uint_op(
        self.ctx,
        self.state.?.ast.nodes.items(.components)[node].StringLiteral.literal.toValue().val,
    );
}

fn generateNull(self: *Self, _: Ast.Node.Index) Error!?m.MIR_op_t {
    return m.MIR_new_uint_op(
        self.ctx,
        Value.Null.val,
    );
}

fn generateExpression(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    return self.generateNode(self.state.?.ast.nodes.items(.components)[node].Expression);
}

fn generateGenericResolve(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    return self.generateNode(self.state.?.ast.nodes.items(.components)[node].GenericResolve.expression);
}

fn generateGrouping(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    return self.generateNode(self.state.?.ast.nodes.items(.components)[node].Grouping);
}

fn generateVoid(self: *Self, _: Ast.Node.Index) Error!?m.MIR_op_t {
    return m.MIR_new_uint_op(
        self.ctx,
        Value.Void.val,
    );
}

fn generateString(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const elements = self.state.?.ast.nodes.items(.components)[node].String;
    const type_defs = self.state.?.ast.nodes.items(.type_def);

    if (elements.len == 0) {
        return m.MIR_new_uint_op(
            self.ctx,
            self.state.?.closure.function.chunk.constants.items[0].val,
        ); // Constant 0 is the empty string
    }

    var previous: ?m.MIR_op_t = null;
    for (elements) |element| {
        var value = (try self.generateNode(element)).?;

        if (type_defs[element].?.def_type != .String or type_defs[element].?.optional) {
            const dest = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("result", m.MIR_T_I64),
            );

            try self.buildExternApiCall(
                .bz_valueCastToString,
                dest,
                &.{
                    value,
                    m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                },
            );

            value = dest;
        }

        if (previous) |uprevious| {
            const dest = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("result", m.MIR_T_I64),
            );

            // The current element can be a freshly allocated cast result. Keep
            // it visible to the GC while concat allocates the combined string.
            try self.buildPush(value);

            try self.buildExternApiCall(
                .bz_stringConcat,
                dest,
                &.{
                    uprevious,
                    value,
                    m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                },
            );

            value = dest;
        }

        if (previous != null) {
            try self.buildPop(null);
            try self.buildPop(null);
        }

        previous = value;

        try self.buildPush(previous.?);
    }

    try self.buildPop(null);

    return previous.?;
}

fn generateNamedVariable(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].NamedVariable;
    const type_def = self.state.?.ast.nodes.items(.type_def)[node];
    const tags = self.state.?.ast.tokens.items(.tag);

    const function_type = if (type_def.?.def_type == .Function)
        type_def.?.resolved_type.?.Function.function_type
    else
        null;
    const is_constant_fn = function_type != null and function_type.? != .Extern and function_type.? != .Anonymous;

    const value = if (components.value) |val|
        try self.generateNode(val)
    else
        null;

    switch (components.slot_type) {
        .Global => {
            if (value) |val| {
                std.debug.assert(!is_constant_fn);

                if (tags[components.assign_token.?] != .Equal) {
                    // buildGetGlobal returns the actual address of the global so no need to buildSetGlobal after
                    const global = try self.buildGetGlobal(components.slot);
                    try self.buildBinary(
                        tags[components.assign_token.?],
                        type_def.?.def_type,
                        global,
                        val,
                        global,
                    );
                } else {
                    try self.buildSetGlobal(components.slot, val);
                }

                return null;
            } else if (is_constant_fn) {
                // Get the actual Value as it is right now (which is correct since a function doesn't change)
                const closure = o.ObjClosure.cast(self.state.?.closure.globals.items[components.slot].obj()).?;

                try self.queueCollateralFunction(closure.function.node, closure);

                return m.MIR_new_uint_op(self.ctx, closure.toValue().val);
            } else {
                return try self.buildGetGlobal(components.slot);
            }
        },
        .Local => {
            if (value) |val| {
                if (tags[components.assign_token.?] != .Equal) {
                    const local = try self.buildGetLocal(components.slot);

                    try self.buildBinary(
                        tags[components.assign_token.?],
                        type_def.?.def_type,
                        local,
                        val,
                        local,
                    );

                    try self.buildSetLocal(components.slot, local);
                } else {
                    try self.buildSetLocal(components.slot, val);
                }

                return null;
            }

            return try self.buildGetLocal(components.slot);
        },
        .UpValue => {
            if (value) |val| {
                if (tags[components.assign_token.?] != .Equal) {
                    const upvalue = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("upvalue", m.MIR_T_I64),
                    );

                    try self.buildExternApiCall(
                        .bz_getUpValue,
                        upvalue,
                        &.{
                            m.MIR_new_reg_op(self.ctx, self.state.?.ctx_reg.?),
                            m.MIR_new_uint_op(self.ctx, components.slot),
                        },
                    );

                    try self.buildBinary(
                        tags[components.assign_token.?],
                        type_def.?.def_type,
                        upvalue,
                        val,
                        upvalue,
                    );
                } else {
                    try self.buildExternApiCall(
                        .bz_setUpValue,
                        null,
                        &.{
                            m.MIR_new_reg_op(self.ctx, self.state.?.ctx_reg.?),
                            m.MIR_new_uint_op(self.ctx, components.slot),
                            val,
                        },
                    );
                }

                return null;
            }

            const upvalue = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("upvalue", m.MIR_T_I64),
            );

            try self.buildExternApiCall(
                .bz_getUpValue,
                upvalue,
                &.{
                    m.MIR_new_reg_op(self.ctx, self.state.?.ctx_reg.?),
                    m.MIR_new_uint_op(self.ctx, components.slot),
                },
            );

            return upvalue;
        },
    }
}

fn generateCall(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const node_types = self.state.?.ast.nodes.items(.tag);
    const node_components = self.state.?.ast.nodes.items(.components);
    const components = node_components[node].Call;
    const type_defs = self.state.?.ast.nodes.items(.type_def);
    const lexemes = self.state.?.ast.tokens.items(.lexeme);

    // This is not a call but an Enum(value)
    if (type_defs[components.callee].?.def_type == .Enum) {
        const result_reg = try self.REG("enum_case", m.MIR_T_I64);

        try self.buildExternApiCall(
            .bz_getEnumCaseFromValue,
            m.MIR_new_reg_op(self.ctx, result_reg),
            &.{
                (try self.generateNode(components.callee)).?,
                (try self.generateNode(components.arguments[0].value)).?,
                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            },
        );

        return m.MIR_new_reg_op(self.ctx, result_reg);
    }

    // Find out if call is invoke or regular call
    const dot = if (node_types[components.callee] == .Dot)
        components.callee
    else
        null;
    const invoked_on = if (dot != null)
        type_defs[node_components[dot.?].Dot.callee].?.def_type
    else
        null;

    const subject = if (invoked_on != null)
        try self.generateNode(node_components[dot.?].Dot.callee)
    else
        null;
    const callee_reg = try self.REG("callee", m.MIR_T_I64);
    const callee = m.MIR_new_reg_op(self.ctx, callee_reg);
    if (invoked_on != null) {
        const member_lexeme = lexemes[node_components[components.callee].Dot.identifier];

        switch (invoked_on.?) {
            .Object => object: {
                const object_type = type_defs[node_components[components.callee].Dot.callee].?;
                const field = object_type
                    .resolved_type.?.Object
                    .fields.get(member_lexeme).?;

                if (field.method) {
                    try self.queueObjectMethodCollateral(object_type, field.index);
                }

                break :object try self.buildExternApiCall(
                    .bz_getObjectField,
                    callee,
                    &.{
                        subject.?,
                        m.MIR_new_uint_op(
                            self.ctx,
                            field.index,
                        ),
                    },
                );
            },
            .ObjectInstance => instance: {
                const object_type = type_defs[node_components[components.callee].Dot.callee].?
                    .resolved_type.?.ObjectInstance.of;
                const field = object_type
                    .resolved_type.?.Object
                    .fields.get(member_lexeme).?;

                if (field.method) {
                    try self.queueObjectMethodCollateral(object_type, field.index);
                }

                break :instance try self.buildExternApiCall(
                    if (field.method)
                        .bz_getObjectInstanceMethod
                    else
                        .bz_getObjectInstanceProperty,
                    callee,
                    if (field.method)
                        &.{
                            // subject
                            subject.?,
                            // member
                            m.MIR_new_uint_op(self.ctx, field.index),
                            // bound
                            m.MIR_new_uint_op(self.ctx, 0),
                            // vm
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                        }
                    else
                        &.{
                            // subject
                            subject.?,
                            // member
                            m.MIR_new_uint_op(self.ctx, field.index),
                        },
                );
            },
            .ProtocolInstance,
            .String,
            .Pattern,
            .Fiber,
            .List,
            .Map,
            .Range,
            => try self.buildExternApiCall(
                switch (invoked_on.?) {
                    .ProtocolInstance => .bz_getProtocolMethod,
                    .String => .bz_getStringProperty,
                    .Pattern => .bz_getPatternProperty,
                    .Fiber => .bz_getFiberProperty,
                    .List => .bz_getListProperty,
                    .Map => .bz_getMapProperty,
                    .Range => .bz_getRangeProperty,
                    else => unreachable,
                },
                callee,
                if (invoked_on.? != .ProtocolInstance)
                    &.{
                        // vm
                        m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                        // subject
                        subject.?,
                        // member
                        m.MIR_new_uint_op(
                            self.ctx,
                            switch (invoked_on.?) {
                                .String => o.ObjString.memberIndexByName(member_lexeme).?,
                                .Pattern => o.ObjPattern.memberIndexByName(member_lexeme).?,
                                .Fiber => o.ObjFiber.memberIndexByName(member_lexeme).?,
                                .Range => o.ObjRange.memberIndexByName(member_lexeme).?,
                                .List => o.ObjList.memberIndexByName(member_lexeme).?,
                                .Map => o.ObjMap.memberIndexByName(member_lexeme).?,
                                else => unreachable,
                            },
                        ),
                        // bound
                        m.MIR_new_uint_op(self.ctx, 0),
                    }
                else
                    &.{
                        // subject
                        subject.?,
                        // member
                        m.MIR_new_uint_op(
                            self.ctx,
                            (try self.getString(
                                self.state.?.ast.tokens.items(.lexeme)[node_components[dot.?].Dot.identifier],
                            )).toValue().val,
                        ),
                        // vm
                        m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                    },
            ),
            else => unreachable,
        }
    } else {
        self.MOV(callee, (try self.generateNode(components.callee)).?);
    }

    const callee_type = if (dot != null)
        node_components[dot.?].Dot.member_type_def
    else
        type_defs[components.callee];

    const function_type_def = callee_type.?;
    const function_type = function_type_def.resolved_type.?.Function.function_type;

    const error_types = function_type_def.resolved_type.?.Function.error_types;
    const has_catch_clause = components.catch_default != null and error_types != null and error_types.?.len > 0 and function_type != .Extern;

    // We store the callee NativeCtx and eventual catch value in an alloca
    // Since the alloca is declared outside of the callee, it will outlive it until the enclosing function returns
    // So we use BSTART/BEND so the new_ctx is released once the callee is done
    const block = try self.REG("call_block", m.MIR_T_I64);
    self.BSTART(block);

    // If we have a catch value, create alloca for return value so we can replace it when error is raised
    const return_alloca = if (has_catch_clause)
        try self.REG("return_value", m.MIR_T_I64)
    else
        null;

    if (return_alloca) |alloca| {
        self.ALLOCA(alloca, @sizeOf(u64));
    }

    const post_call_label = if (has_catch_clause)
        m.MIR_new_label(self.ctx)
    else
        null;

    const catch_value = if (components.catch_default) |value|
        (try self.generateNode(value)).?
    else
        null;

    if (has_catch_clause) {
        const catch_label = m.MIR_new_label(self.ctx);
        const continue_label = m.MIR_new_label(self.ctx);

        // setjmp to catch any error bubbling up here
        const try_ctx = m.MIR_new_reg_op(
            self.ctx,
            try self.REG("try_ctx", m.MIR_T_I64),
        );

        try self.buildExternApiCall(
            .bz_setTryCtx,
            try_ctx,
            &.{
                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            },
        );

        const env = m.MIR_new_reg_op(
            self.ctx,
            try self.REG("env", m.MIR_T_I64),
        );
        self.ADD(
            env,
            try_ctx,
            m.MIR_new_uint_op(self.ctx, @offsetOf(TryCtx, "env")),
        );

        const status = try self.REG("status", m.MIR_T_I64);
        try self.buildExternApiCall(
            .setjmp,
            m.MIR_new_reg_op(self.ctx, status),
            &.{env},
        );

        self.BEQ(
            m.MIR_new_label_op(self.ctx, catch_label),
            m.MIR_new_reg_op(self.ctx, status),
            m.MIR_new_uint_op(self.ctx, 1),
        );

        self.JMP(continue_label);

        self.append(catch_label);

        // on error set return alloca with catch_value
        // FIXME: probably not how you use the alloca, maybe use it in a mem_op
        self.MOV(
            m.MIR_new_reg_op(self.ctx, return_alloca.?),
            catch_value.?,
        );

        self.JMP(post_call_label.?);

        // else continue
        self.append(continue_label);
    }

    // This is an async call, create a fiber
    if (components.is_async) {
        // TODO: fiber
        unreachable;
    }

    // Arguments

    // if invoked, first arg is `this`
    if (invoked_on != null) {
        _ = try self.buildPush(subject.?);
    } else {
        _ = try self.buildPush(m.MIR_new_uint_op(self.ctx, Value.Void.val));
    }

    const args = function_type_def.resolved_type.?.Function.parameters;
    const defaults = function_type_def.resolved_type.?.Function.defaults;
    const arg_keys = args.keys();

    // Reserve rooted slots before evaluating arguments, since argument expressions
    // can allocate and trigger GC while earlier values are still being computed.
    for (arg_keys) |_| {
        try self.buildPush(m.MIR_new_uint_op(self.ctx, Value.Void.val));
    }

    var arguments = std.AutoArrayHashMapUnmanaged(*o.ObjString, void).empty;
    defer arguments.deinit(self.gc.allocator);

    // Evaluate arguments
    for (components.arguments, 0..) |argument, index| {
        const actual_arg_key = if (index == 0 and argument.name == null)
            arg_keys[0]
        else
            try self.getString(lexemes[argument.name.?]);

        try arguments.put(
            self.gc.allocator,
            actual_arg_key,
            {},
        );
        const arg_index = args.getIndex(actual_arg_key) orelse return error.CantCompile;
        try self.buildStackSet(
            arg_keys.len - arg_index - 1,
            (try self.generateNode(argument.value)).?,
        );
    }

    // Fill missing arguments with their cloned defaults.
    for (arg_keys, 0..) |key, arg_index| {
        if (arguments.get(key) == null) {
            const default = defaults.get(key) orelse return error.CantCompile;
            // Push clone of default
            const clone = try self.REG("clone", m.MIR_T_I64);
            try self.buildExternApiCall(
                .bz_clone,
                m.MIR_new_reg_op(self.ctx, clone),
                &.{
                    m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                    m.MIR_new_uint_op(self.ctx, default.val),
                },
            );

            try self.buildStackSet(
                arg_keys.len - arg_index - 1,
                m.MIR_new_reg_op(self.ctx, clone),
            );
        }
    }

    const new_ctx = try self.REG("new_ctx", m.MIR_T_I64);
    self.ALLOCA(new_ctx, @sizeOf(o.NativeCtx));

    try self.buildExternApiCall(
        .bz_context,
        callee,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.ctx_reg.?),
            callee,
            m.MIR_new_reg_op(self.ctx, new_ctx),
            m.MIR_new_uint_op(self.ctx, arg_keys.len),
        },
    );

    // Regular function, just call it
    const result = try self.REG("result", m.MIR_T_I64);
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.CALL),
            4,
            &.{
                m.MIR_new_ref_op(
                    self.ctx,
                    if (function_type == .Extern)
                        try ExternApi.NativeFn.declare(self)
                    else
                        try ExternApi.RawFn.declare(self),
                ),
                callee,
                m.MIR_new_reg_op(self.ctx, result),
                m.MIR_new_reg_op(self.ctx, new_ctx),
            },
        ),
    );

    if (post_call_label) |label| {
        self.append(label);

        self.MOV(
            m.MIR_new_reg_op(self.ctx, result),
            m.MIR_new_reg_op(self.ctx, return_alloca.?),
        );
    }

    self.BEND(block);

    if (function_type == .Extern) {
        return try self.generateHandleExternReturn(
            function_type_def.resolved_type.?.Function.error_types != null,
            function_type_def.resolved_type.?.Function.return_type.def_type != .Void,
            m.MIR_new_reg_op(self.ctx, result),
            function_type_def.resolved_type.?.Function.parameters.count(),
            catch_value,
        );
    }

    return m.MIR_new_reg_op(self.ctx, result);
}

// Handle Extern call like VM.callNative does
fn generateHandleExternReturn(
    self: *Self,
    can_fail: bool,
    should_return: bool,
    return_code: m.MIR_op_t,
    arg_count: usize,
    catch_value: ?m.MIR_op_t,
) !m.MIR_op_t {
    if (can_fail) {
        const continue_label = m.MIR_new_label(self.ctx);

        self.BNE(
            continue_label,
            return_code,
            m.MIR_new_int_op(self.ctx, -1),
        );

        if (catch_value) |value| {
            // Pop error
            const discard = try self.REG("discard", m.MIR_T_I64);
            try self.buildPop(m.MIR_new_reg_op(self.ctx, discard));

            // Push catch value
            try self.buildPush(value);
        } else {
            try self.buildExternApiCall(
                .bz_rethrow,
                null,
                &.{
                    m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                },
            );

            try self.buildExternApiCall(
                .exit,
                null,
                &.{m.MIR_new_uint_op(self.ctx, 1)},
            );
        }

        self.append(continue_label);
    }

    // Uncatchable runtime error?
    const continue_label = m.MIR_new_label(self.ctx);

    self.BNE(
        continue_label,
        return_code,
        m.MIR_new_int_op(self.ctx, -2),
    );

    try self.buildExternApiCall(
        .exit,
        null,
        &.{m.MIR_new_uint_op(self.ctx, 1)},
    );

    self.append(continue_label);

    const result = try self.REG("result", m.MIR_T_I64);
    if (should_return) {
        try self.buildPop(m.MIR_new_reg_op(self.ctx, result));
    } else {
        self.MOV(
            m.MIR_new_reg_op(self.ctx, result),
            m.MIR_new_uint_op(self.ctx, Value.Void.val),
        );
    }

    const ctx_reg = self.state.?.ctx_reg.?;
    const stack_top_ptr_base = try self.REG("stack_top_ptr_base", m.MIR_T_I64);
    const stack_top_base = try self.REG("stack_top_base", m.MIR_T_I64);
    const index = try self.REG("index", m.MIR_T_I64);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    // *[*]Value
    const stack_top_ptr = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        @offsetOf(o.NativeCtx, "stack_top"),
        ctx_reg,
        index,
        1,
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_ptr_base),
        stack_top_ptr,
    );

    // [*]Value
    const stack_top = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        0,
        stack_top_ptr_base,
        index,
        1,
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_base),
        stack_top,
    );

    // Reset stack
    self.SUB(
        stack_top,
        m.MIR_new_reg_op(self.ctx, stack_top_base),
        m.MIR_new_uint_op(self.ctx, (arg_count + 1) * @sizeOf(u64)),
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_base),
        stack_top,
    );

    return m.MIR_new_reg_op(self.ctx, result);
}

fn generateReturn(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].Return;

    if (components.unconditional) {
        self.state.?.return_emitted = true;
    }

    try self.buildReturn(
        if (components.value) |value|
            (try self.generateNode(value)).?
        else
            m.MIR_new_uint_op(self.ctx, Value.Void.val),
    );

    return null;
}

fn generateIf(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const values = self.state.?.ast.nodes.items(.value);
    const type_defs = self.state.?.ast.nodes.items(.type_def);
    const components = self.state.?.ast.nodes.items(.components)[node].If;
    // We assume that if condition is const, the codegen will already have generated the Value
    const constant_condition = if (components.unwrapped_identifier == null and components.casted_type == null)
        values[components.condition]
    else
        null;

    // Generate condition
    const condition_value = if (constant_condition == null)
        (try self.generateNode(components.condition)).?
    else
        null;
    const condition = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("condition", m.MIR_T_I64),
    );

    const resolved = if (!components.is_statement)
        try self.REG("resolved", m.MIR_T_I64)
    else
        null;

    if (components.casted_type) |casted_type| {
        try self.buildExternApiCall(
            .bz_valueIs,
            condition,
            &.{
                condition_value.?,
                m.MIR_new_uint_op(
                    self.ctx,
                    @constCast(type_defs[casted_type].?).toValue().val,
                ),
            },
        );

        try self.unwrap(
            .Boolean,
            condition,
            condition,
        );
    } else if (components.unwrapped_identifier != null) {
        try self.buildExternApiCall(
            .bz_valueEqual,
            condition,
            &.{
                condition_value.?,
                m.MIR_new_uint_op(self.ctx, Value.Null.val),
            },
        );

        // TODO: replace with condition ^ (MIR_OR, MIR_XOR?) 1
        const true_label = m.MIR_new_label(self.ctx);
        const out_label = m.MIR_new_label(self.ctx);

        self.BEQ(
            m.MIR_new_label_op(self.ctx, true_label),
            condition,
            m.MIR_new_uint_op(self.ctx, Value.True.val),
        );

        self.MOV(
            condition,
            m.MIR_new_uint_op(self.ctx, 1),
        );

        self.JMP(out_label);

        self.append(true_label);

        self.MOV(
            condition,
            m.MIR_new_uint_op(self.ctx, 0),
        );

        self.append(out_label);
    } else if (constant_condition == null) {
        try self.unwrap(
            .Boolean,
            condition_value.?,
            condition,
        );
    }

    const out_label = m.MIR_new_label(self.ctx);
    const then_label = m.MIR_new_label(self.ctx);
    const else_label = if (components.else_branch != null)
        m.MIR_new_label(self.ctx)
    else
        null;

    if (constant_condition != null) {
        self.JMP(
            if (constant_condition.?.boolean())
                then_label
            else if (components.else_branch != null)
                else_label.?
            else
                out_label,
        );
    } else {
        self.BEQ(
            m.MIR_new_label_op(self.ctx, then_label),
            condition,
            m.MIR_new_uint_op(self.ctx, 1),
        );

        self.JMP(
            if (components.else_branch != null)
                else_label.?
            else
                out_label,
        );
    }

    if (constant_condition == null or constant_condition.?.boolean()) {
        self.append(then_label);

        // Push unwrapped value as local of the then block
        if (components.unwrapped_identifier != null or components.casted_type != null) {
            try self.buildPush(
                if (constant_condition) |constant|
                    m.MIR_new_uint_op(self.ctx, constant.val)
                else
                    condition_value.?,
            );
        }

        if (components.is_statement) {
            _ = try self.generateNode(components.body);
        } else {
            self.MOV(
                m.MIR_new_reg_op(self.ctx, resolved.?),
                (try self.generateNode(components.body)).?,
            );
        }

        self.JMP(out_label);
    }

    if (constant_condition == null or !constant_condition.?.boolean()) {
        if (components.else_branch) |else_branch| {
            self.append(else_label);

            if (components.is_statement) {
                _ = try self.generateNode(else_branch);
            } else {
                self.MOV(
                    m.MIR_new_reg_op(self.ctx, resolved.?),
                    (try self.generateNode(else_branch)).?,
                );
            }
        }
    }

    self.append(out_label);

    return if (components.is_statement)
        null
    else
        m.MIR_new_reg_op(self.ctx, resolved.?);
}

fn generateMatchCondition(
    self: *Self,
    value_type_def: *o.ObjTypeDef,
    condition: Ast.Node.Index,
) Error!m.MIR_op_t {
    const type_defs = self.state.?.ast.nodes.items(.type_def);
    const condition_type_def = type_defs[condition].?;
    const condition_value = (try self.generateNode(condition)).?;
    const match_value = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("match_value", m.MIR_T_I64),
    );
    const result_value = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("match_condition_value", m.MIR_T_I64),
    );

    try self.buildPeek(0, match_value);

    if (!condition_type_def.optional and condition_type_def.def_type == .Range and
        (value_type_def.def_type == .Integer or
            value_type_def.def_type == .UnsignedInteger or
            value_type_def.def_type == .Double) and
        !value_type_def.optional)
    {
        try self.buildExternApiCall(
            .bz_rangeContains,
            result_value,
            &.{
                condition_value,
                match_value,
            },
        );
    } else if (!condition_type_def.optional and condition_type_def.def_type == .Pattern and
        value_type_def.def_type == .String and !value_type_def.optional)
    {
        try self.buildPush(condition_value);
        try self.buildExternApiCall(
            .bz_patternMatches,
            result_value,
            &.{
                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                condition_value,
                match_value,
            },
        );
        try self.buildPop(null);
    } else if (!condition_type_def.optional and condition_type_def.def_type == .String and
        value_type_def.def_type == .Pattern and !value_type_def.optional)
    {
        try self.buildPush(condition_value);
        try self.buildExternApiCall(
            .bz_patternMatches,
            result_value,
            &.{
                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                match_value,
                condition_value,
            },
        );
        try self.buildPop(null);
    } else if (!condition_type_def.optional and condition_type_def.def_type == .Type and
        (value_type_def.optional or value_type_def.def_type != .Type))
    {
        try self.buildExternApiCall(
            .bz_valueIs,
            result_value,
            &.{
                match_value,
                condition_value,
            },
        );
    } else if (!value_type_def.optional and value_type_def.def_type == .Type and
        (condition_type_def.optional or condition_type_def.def_type != .Type))
    {
        try self.buildExternApiCall(
            .bz_valueIs,
            result_value,
            &.{
                condition_value,
                match_value,
            },
        );
    } else {
        try self.buildExternApiCall(
            .bz_valueEqual,
            result_value,
            &.{
                match_value,
                condition_value,
            },
        );
    }

    const result = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("match_condition", m.MIR_T_I64),
    );
    try self.unwrap(.Boolean, result_value, result);

    return result;
}

fn generateMatch(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const type_defs = self.state.?.ast.nodes.items(.type_def);
    const components = self.state.?.ast.nodes.items(.components)[node].Match;
    const value_type_def = type_defs[components.value].?;
    const out_label = m.MIR_new_label(self.ctx);
    const match_value = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("match_value", m.MIR_T_I64),
    );
    const resolved = if (!components.is_statement)
        m.MIR_new_reg_op(
            self.ctx,
            try self.REG("match_resolved", m.MIR_T_I64),
        )
    else
        null;

    self.MOV(
        match_value,
        (try self.generateNode(components.value)).?,
    );
    try self.buildPush(match_value);

    for (components.branches) |branch| {
        const branch_label = m.MIR_new_label(self.ctx);
        const next_branch_label = m.MIR_new_label(self.ctx);

        for (branch.conditions) |condition| {
            const matches = try self.generateMatchCondition(
                value_type_def,
                condition,
            );

            self.BEQ(
                m.MIR_new_label_op(self.ctx, branch_label),
                matches,
                m.MIR_new_uint_op(self.ctx, 1),
            );
        }

        self.JMP(next_branch_label);
        self.append(branch_label);

        try self.buildPop(null);
        if (components.is_statement) {
            _ = try self.generateNode(branch.expression);
        } else {
            self.MOV(
                resolved.?,
                (try self.generateNode(branch.expression)).?,
            );
        }
        self.JMP(out_label);

        self.append(next_branch_label);
    }

    try self.buildPop(null);
    if (components.else_branch) |else_branch| {
        if (components.is_statement) {
            _ = try self.generateNode(else_branch);
        } else {
            self.MOV(
                resolved.?,
                (try self.generateNode(else_branch)).?,
            );
        }
    } else if (!components.is_statement) {
        self.MOV(
            resolved.?,
            m.MIR_new_uint_op(self.ctx, Value.Void.val),
        );
    }

    self.append(out_label);

    return resolved;
}

fn generateTypeExpression(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const type_expression = self.state.?.ast.nodes.items(.components)[node].TypeExpression;
    return m.MIR_new_uint_op(
        self.ctx,
        @constCast(self.state.?.ast.nodes.items(.type_def)[type_expression].?).toValue().val,
    );
}

fn generateTypeOfExpression(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const value = (try self.generateNode(self.state.?.ast.nodes.items(.components)[node].TypeOfExpression)).?;
    const result = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("typeof", m.MIR_T_I64),
    );

    try self.buildExternApiCall(
        .bz_valueTypeOf,
        result,
        &.{
            value,
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
        },
    );

    return result;
}

fn buildBinary(
    self: *Self,
    operator: Token.Tag,
    def_type: o.ObjTypeDef.Type,
    left_value: m.MIR_op_t,
    right_value: m.MIR_op_t,
    dest: m.MIR_op_t,
) Error!void {
    const is_unsigned = def_type == .UnsignedInteger;
    const value_reg_type: m.MIR_type_t = @intCast(if (def_type == .Double)
        m.MIR_T_D
    else
        m.MIR_T_I64);
    const left = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("left", value_reg_type),
    );
    const right = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("right", value_reg_type),
    );
    const unsigned_result = if (is_unsigned)
        m.MIR_new_reg_op(self.ctx, try self.REG("uint_result", m.MIR_T_I64))
    else
        dest;

    if (def_type == .Integer or is_unsigned) {
        if (is_unsigned) {
            try self.unwrap(.UnsignedInteger, left_value, left);
            try self.unwrap(.UnsignedInteger, right_value, right);
        } else {
            try self.unwrap(.Integer, left_value, left);
            try self.unwrap(.Integer, right_value, right);
        }
    } else if (def_type == .Double) {
        try self.unwrap(.Double, left_value, left);
        try self.unwrap(.Double, right_value, right);
    } else {
        self.MOV(left, left_value);
        self.MOV(right, right_value);
    }

    // Avoid collection
    if (def_type != .Integer and !is_unsigned and def_type != .Double) {
        try self.buildPush(left_value);
        try self.buildPush(right_value);
    }

    switch (operator) {
        .Plus, .PlusEqual => {
            switch (def_type) {
                .Integer => {
                    self.ADD(dest, left, right);
                    try self.wrap(.Integer, dest, dest);
                },
                .UnsignedInteger => {
                    self.ADD(unsigned_result, left, right);
                    try self.wrap(.UnsignedInteger, unsigned_result, dest);
                },
                .Double => {
                    self.DADD(left, left, right);
                    try self.wrap(.Double, left, dest);
                },
                .String => {
                    try self.buildExternApiCall(
                        .bz_stringConcat,
                        dest,
                        &.{
                            left_value,
                            right_value,
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                        },
                    );
                },
                .List => {
                    try self.buildExternApiCall(
                        .bz_listConcat,
                        dest,
                        &.{
                            left_value,
                            right_value,
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                        },
                    );
                },
                .Map => {
                    try self.buildExternApiCall(
                        .bz_mapConcat,
                        dest,
                        &.{
                            left_value,
                            right_value,
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                        },
                    );
                },
                else => unreachable,
            }
        },
        .Minus, .MinusEqual => {
            switch (def_type) {
                .Integer => {
                    self.SUB(dest, left, right);
                    try self.wrap(.Integer, dest, dest);
                },
                .UnsignedInteger => {
                    self.SUB(unsigned_result, left, right);
                    try self.wrap(.UnsignedInteger, unsigned_result, dest);
                },
                .Double => {
                    self.DSUB(left, left, right);
                    try self.wrap(.Double, left, dest);
                },
                else => unreachable,
            }
        },
        .Star, .StarEqual => {
            switch (def_type) {
                .Integer => {
                    self.MUL(dest, left, right);
                    try self.wrap(.Integer, dest, dest);
                },
                .UnsignedInteger => {
                    self.MUL(unsigned_result, left, right);
                    try self.wrap(.UnsignedInteger, unsigned_result, dest);
                },
                .Double => {
                    self.DMUL(left, left, right);
                    try self.wrap(.Double, left, dest);
                },
                else => unreachable,
            }
        },
        .Slash, .SlashEqual => {
            const zero_label = m.MIR_new_label(self.ctx);

            switch (def_type) {
                .Integer => {
                    self.BNE(
                        zero_label,
                        right_value,
                        m.MIR_new_uint_op(self.ctx, Value.fromInteger(0).val),
                    );

                    try self.buildExternApiCall(
                        .throwDivisionByZero,
                        null,
                        &.{m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?)},
                    );

                    self.append(zero_label);
                    self.DIV(dest, left, right);
                    try self.wrap(.Integer, dest, dest);
                },
                .UnsignedInteger => {
                    self.BNE(
                        zero_label,
                        right,
                        m.MIR_new_uint_op(self.ctx, 0),
                    );

                    try self.buildExternApiCall(
                        .throwDivisionByZero,
                        null,
                        &.{m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?)},
                    );

                    self.append(zero_label);
                    self.append(m.MIR_new_insn_arr(
                        self.ctx,
                        @backingInt(m.MIR_Instruction.UDIV),
                        3,
                        &.{ unsigned_result, left, right },
                    ));
                    try self.wrap(.UnsignedInteger, unsigned_result, dest);
                },
                .Double => {
                    self.BNE(
                        zero_label,
                        right_value,
                        m.MIR_new_uint_op(self.ctx, Value.fromDouble(0).val),
                    );

                    try self.buildExternApiCall(
                        .throwDivisionByZero,
                        null,
                        &.{m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?)},
                    );

                    self.append(zero_label);
                    self.DDIV(left, left, right);
                    try self.wrap(.Double, left, dest);
                },
                else => unreachable,
            }
        },
        .Percent, .PercentEqual => switch (def_type) {
            .UnsignedInteger => {
                const nonzero_label = m.MIR_new_label(self.ctx);
                self.BNE(nonzero_label, right, m.MIR_new_uint_op(self.ctx, 0));

                try self.buildExternApiCall(
                    .throwDivisionByZero,
                    null,
                    &.{m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?)},
                );

                self.append(nonzero_label);
                self.append(m.MIR_new_insn_arr(
                    self.ctx,
                    @backingInt(m.MIR_Instruction.UMOD),
                    3,
                    &.{ unsigned_result, left, right },
                ));
                try self.wrap(.UnsignedInteger, unsigned_result, dest);
            },
            .Integer => {
                const zero_check_label = m.MIR_new_label(self.ctx);
                const done_label = m.MIR_new_label(self.ctx);
                const rhs_negative_label = m.MIR_new_label(self.ctx);
                const adjust_label = m.MIR_new_label(self.ctx);

                self.BNE(zero_check_label, right, m.MIR_new_int_op(self.ctx, 0));

                try self.buildExternApiCall(
                    .throwDivisionByZero,
                    null,
                    &.{m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?)},
                );

                self.append(zero_check_label);

                const quotient = m.MIR_new_reg_op(
                    self.ctx,
                    try self.REG("quotient", m.MIR_T_I64),
                );

                self.DIV(quotient, left, right);

                const product = m.MIR_new_reg_op(
                    self.ctx,
                    try self.REG("product", m.MIR_T_I64),
                );

                self.MUL(product, quotient, right);

                self.SUB(dest, left, product);

                self.BEQ(
                    m.MIR_new_label_op(self.ctx, done_label),
                    dest,
                    m.MIR_new_int_op(self.ctx, 0),
                );

                self.BLT(
                    m.MIR_new_label_op(self.ctx, rhs_negative_label),
                    right,
                    m.MIR_new_int_op(self.ctx, 0),
                );

                self.BLT(
                    m.MIR_new_label_op(self.ctx, adjust_label),
                    dest,
                    m.MIR_new_int_op(self.ctx, 0),
                );

                self.JMP(done_label);

                self.append(rhs_negative_label);

                self.BGT(
                    m.MIR_new_label_op(self.ctx, adjust_label),
                    dest,
                    m.MIR_new_int_op(self.ctx, 0),
                );

                self.JMP(done_label);

                self.append(adjust_label);

                self.ADD(dest, dest, right);

                self.append(done_label);

                try self.wrap(.Integer, dest, dest);
            },
            .Double => try self.buildExternApiCall(
                .fmod,
                dest,
                &.{
                    left,
                    right,
                },
            ),
            else => unreachable,
        },
        .Ampersand, .AmpersandEqual => {
            self.AND(unsigned_result, left, right);
            try self.wrap(if (is_unsigned) .UnsignedInteger else .Integer, unsigned_result, dest);
        },
        .Bor, .BorEqual => {
            self.OR(unsigned_result, left, right);
            try self.wrap(if (is_unsigned) .UnsignedInteger else .Integer, unsigned_result, dest);
        },
        .Xor, .XorEqual => {
            self.XOR(unsigned_result, left, right);
            try self.wrap(if (is_unsigned) .UnsignedInteger else .Integer, unsigned_result, dest);
        },
        .ShiftLeft, .ShiftLeftEqual => {
            self.SHL(unsigned_result, left, right);
            try self.wrap(if (is_unsigned) .UnsignedInteger else .Integer, unsigned_result, dest);
        },
        .ShiftRight, .ShiftRightEqual => {
            if (is_unsigned) {
                self.append(m.MIR_new_insn_arr(
                    self.ctx,
                    @backingInt(m.MIR_Instruction.URSH),
                    3,
                    &.{ unsigned_result, left, right },
                ));
            } else {
                self.SHR(unsigned_result, left, right);
            }
            try self.wrap(if (is_unsigned) .UnsignedInteger else .Integer, unsigned_result, dest);
        },
        else => unreachable,
    }

    if (def_type != .Integer and !is_unsigned and def_type != .Double) {
        try self.buildPop(null);
        try self.buildPop(null);
    }
}

fn generateBinary(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const node_components = self.state.?.ast.nodes.items(.components);
    const components = node_components[node].Binary;

    return switch (components.operator) {
        .QuestionQuestion,
        .And,
        .Or,
        => try self.generateConditional(components),
        .Less,
        .Greater,
        .GreaterEqual,
        .LessEqual,
        .EqualEqual,
        .BangEqual,
        => try self.generateComparison(components),
        else => bin: {
            const type_defs = self.state.?.ast.nodes.items(.type_def);
            const type_def = type_defs[components.left].?.def_type;

            const left_value = (try self.generateNode(components.left)).?;
            const right_value = (try self.generateNode(components.right)).?;

            const res = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("res", m.MIR_T_I64),
            );

            try self.buildBinary(
                components.operator,
                type_def,
                left_value,
                right_value,
                res,
            );

            break :bin res;
        },
    };
}

fn generateComparison(self: *Self, components: Ast.Binary) Error!?m.MIR_op_t {
    const type_defs = self.state.?.ast.nodes.items(.type_def);

    const left_type_def = type_defs[components.left].?.def_type;
    const right_type_def = type_defs[components.right].?.def_type;

    const left_value = (try self.generateNode(components.left)).?;
    const right_value = (try self.generateNode(components.right)).?;

    const res = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("res", m.MIR_T_I64),
    );

    var left = m.MIR_new_reg_op(
        self.ctx,
        try self.REG(
            "left",
            if (left_type_def == .Double)
                m.MIR_T_D
            else
                m.MIR_T_I64,
        ),
    );
    var right = m.MIR_new_reg_op(
        self.ctx,
        try self.REG(
            "right",
            if (right_type_def == .Double)
                m.MIR_T_D
            else
                m.MIR_T_I64,
        ),
    );

    if (left_type_def == .Integer) {
        try self.unwrap(.Integer, left_value, left);
    } else if (left_type_def == .UnsignedInteger) {
        try self.buildValueToUnsignedInteger(left_value, left);
    } else if (left_type_def == .Double) {
        try self.unwrap(.Double, left_value, left);
    } else {
        self.MOV(left, left_value);
    }

    if (right_type_def == .Integer) {
        try self.unwrap(.Integer, right_value, right);
    } else if (right_type_def == .UnsignedInteger) {
        try self.buildValueToUnsignedInteger(right_value, right);
    } else if (right_type_def == .Double) {
        try self.unwrap(.Double, right_value, right);
    } else {
        self.MOV(right, right_value);
    }

    // Avoid collection
    if (left_type_def != .Integer and
        left_type_def != .UnsignedInteger and
        left_type_def != .Double)
    {
        try self.buildPush(left_value);
    }

    if (right_type_def != .Integer and
        right_type_def != .UnsignedInteger and
        right_type_def != .Double)
    {
        try self.buildPush(right_value);
    }

    switch (components.operator) {
        .EqualEqual => try self.buildExternApiCall(
            .bz_valueEqual,
            res,
            &.{
                left_value,
                right_value,
            },
        ),
        .BangEqual => {
            try self.buildExternApiCall(
                .bz_valueEqual,
                res,
                &.{
                    left_value,
                    right_value,
                },
            );

            try self.unwrap(.Boolean, res, res);

            const true_label = m.MIR_new_label(self.ctx);
            const out_label = m.MIR_new_label(self.ctx);

            self.BEQ(
                m.MIR_new_label_op(self.ctx, true_label),
                res,
                m.MIR_new_uint_op(self.ctx, 1),
            );

            self.MOV(
                res,
                m.MIR_new_uint_op(self.ctx, Value.True.val),
            );

            self.JMP(out_label);

            self.append(true_label);

            self.MOV(
                res,
                m.MIR_new_uint_op(self.ctx, Value.False.val),
            );

            self.append(out_label);
        },
        .Greater, .Less, .GreaterEqual, .LessEqual => {
            if (left_type_def == .Double or right_type_def == .Double) {
                if (left_type_def == .Integer) {
                    const left_f = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("left_float", m.MIR_T_D),
                    );
                    self.I2D(left_f, left);
                    left = left_f;
                } else if (left_type_def == .UnsignedInteger) {
                    const left_f = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("left_float", m.MIR_T_D),
                    );
                    self.UI2D(left_f, left);
                    left = left_f;
                }

                if (right_type_def == .Integer) {
                    const right_f = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("right_float", m.MIR_T_D),
                    );
                    self.I2D(right_f, right);
                    right = right_f;
                } else if (right_type_def == .UnsignedInteger) {
                    const right_f = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("right_float", m.MIR_T_D),
                    );
                    self.UI2D(right_f, right);
                    right = right_f;
                }

                switch (components.operator) {
                    .Greater => self.DGT(res, left, right),
                    .Less => self.DLT(res, left, right),
                    .GreaterEqual => self.DGE(res, left, right),
                    .LessEqual => self.DLE(res, left, right),
                    else => unreachable,
                }

                try self.wrap(.Boolean, res, res);
            } else if (left_type_def == .UnsignedInteger and right_type_def == .UnsignedInteger) {
                switch (components.operator) {
                    .Greater => self.UGT(res, left, right),
                    .Less => self.ULT(res, left, right),
                    .GreaterEqual => self.UGE(res, left, right),
                    .LessEqual => self.ULE(res, left, right),
                    else => unreachable,
                }

                try self.wrap(.Boolean, res, res);
            } else if ((left_type_def == .Integer and right_type_def == .UnsignedInteger) or
                (left_type_def == .UnsignedInteger and right_type_def == .Integer))
            {
                const signed_is_left = left_type_def == .Integer;
                const signed = if (signed_is_left) left else right;
                const signed_negative_label = m.MIR_new_label(self.ctx);
                const out_label = m.MIR_new_label(self.ctx);

                // A negative signed operand is ordered before every uint; compare the rest unsigned.
                self.BLT(
                    m.MIR_new_label_op(self.ctx, signed_negative_label),
                    signed,
                    m.MIR_new_uint_op(self.ctx, 0),
                );

                const signed_unsigned = m.MIR_new_reg_op(
                    self.ctx,
                    try self.REG(
                        if (signed_is_left) "left_unsigned" else "right_unsigned",
                        m.MIR_T_I64,
                    ),
                );
                self.MOV(signed_unsigned, signed);

                if (signed_is_left) {
                    switch (components.operator) {
                        .Greater => self.UGT(res, signed_unsigned, right),
                        .Less => self.ULT(res, signed_unsigned, right),
                        .GreaterEqual => self.UGE(res, signed_unsigned, right),
                        .LessEqual => self.ULE(res, signed_unsigned, right),
                        else => unreachable,
                    }
                } else {
                    switch (components.operator) {
                        .Greater => self.UGT(res, left, signed_unsigned),
                        .Less => self.ULT(res, left, signed_unsigned),
                        .GreaterEqual => self.UGE(res, left, signed_unsigned),
                        .LessEqual => self.ULE(res, left, signed_unsigned),
                        else => unreachable,
                    }
                }

                self.JMP(out_label);
                self.append(signed_negative_label);
                const negative_result = switch (components.operator) {
                    .Greater, .GreaterEqual => !signed_is_left,
                    .Less, .LessEqual => signed_is_left,
                    else => unreachable,
                };
                self.MOV(res, m.MIR_new_uint_op(self.ctx, @intFromBool(negative_result)));
                self.append(out_label);

                try self.wrap(.Boolean, res, res);
            } else {
                switch (components.operator) {
                    .Greater => self.GT(res, left, right),
                    .Less => self.LT(res, left, right),
                    .GreaterEqual => self.GE(res, left, right),
                    .LessEqual => self.LE(res, left, right),
                    else => unreachable,
                }

                try self.wrap(.Boolean, res, res);
            }
        },
        else => {},
    }

    if (left_type_def != .Integer and
        left_type_def != .UnsignedInteger and
        left_type_def != .Double)
    {
        try self.buildPop(null);
    }

    if (right_type_def != .Integer and
        right_type_def != .UnsignedInteger and
        right_type_def != .Double)
    {
        try self.buildPop(null);
    }

    return res;
}

fn generateConditional(self: *Self, binary: Ast.Binary) Error!?m.MIR_op_t {
    const value = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("value", m.MIR_T_I64),
    );

    self.MOV(
        value,
        (try self.generateNode(binary.left)).?,
    );

    const out_label = m.MIR_new_label(self.ctx);

    self.BNE(
        out_label,
        value,
        m.MIR_new_uint_op(
            self.ctx,
            switch (binary.operator) {
                .QuestionQuestion => Value.Null.val,
                .And => Value.True.val,
                .Or => Value.False.val,
                else => unreachable,
            },
        ),
    );

    self.MOV(
        value,
        (try self.generateNode(binary.right)).?,
    );

    self.append(out_label);

    return value;
}

fn generateBitwise(self: *Self, binary: Ast.Binary) Error!?m.MIR_op_t {
    const left_type = self.state.?.ast.nodes.items(.type_def)[binary.left].?.def_type;
    const is_unsigned = left_type == .UnsignedInteger;
    const register_type: m.MIR_type_t = @intCast(m.MIR_T_I64);
    const res = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("res", register_type),
    );
    const left = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("left", register_type),
    );
    const right = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("right", register_type),
    );

    try self.unwrap(if (is_unsigned) .UnsignedInteger else .Integer, (try self.generateNode(binary.left)).?, left);
    try self.unwrap(if (is_unsigned) .UnsignedInteger else .Integer, (try self.generateNode(binary.right)).?, right);

    switch (binary.operator) {
        .Ampersand => self.AND(res, left, right),
        .Bor => self.OR(res, left, right),
        .Xor => self.XOR(res, left, right),
        .ShiftLeft => self.SHL(res, left, right),
        .ShiftRight => if (is_unsigned)
            self.append(m.MIR_new_insn_arr(
                self.ctx,
                @backingInt(m.MIR_Instruction.URSH),
                3,
                &.{ res, left, right },
            ))
        else
            self.SHR(res, left, right),
        else => unreachable,
    }

    try self.wrap(if (is_unsigned) .UnsignedInteger else .Integer, res, res);

    return res;
}

fn generateWhile(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].While;
    const condition_value = self.state.?.ast.nodes.items(.value)[components.condition];

    if (condition_value != null and !condition_value.?.boolean()) {
        return null;
    }

    const cond_label = m.MIR_new_label(self.ctx);
    const out_label = m.MIR_new_label(self.ctx);

    const previous_out_label = self.state.?.break_label;
    self.state.?.break_label = out_label;
    const previous_continue_label = self.state.?.continue_label;
    self.state.?.continue_label = cond_label;

    if (components.label != null) {
        try self.state.?.breaks_label.append(
            self.gc.allocator,
            .{
                .node = node,
                .break_label = out_label,
                .continue_label = cond_label,
            },
        );
    }

    self.append(cond_label);

    self.BEQ(
        m.MIR_new_label_op(self.ctx, out_label),
        (try self.generateNode(components.condition)).?,
        m.MIR_new_uint_op(self.ctx, Value.False.val),
    );

    _ = try self.generateNode(components.body);

    self.JMP(cond_label);

    self.append(out_label);

    self.state.?.break_label = previous_out_label;
    self.state.?.continue_label = previous_continue_label;

    if (components.label != null) {
        _ = self.state.?.breaks_label.pop();
    }

    return null;
}

fn generateDoUntil(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].DoUntil;

    const out_label = m.MIR_new_label(self.ctx);
    const loop_label = m.MIR_new_label(self.ctx);

    const previous_out_label = self.state.?.break_label;
    self.state.?.break_label = out_label;
    const previous_continue_label = self.state.?.continue_label;
    self.state.?.continue_label = loop_label;

    if (components.label != null) {
        try self.state.?.breaks_label.append(
            self.gc.allocator,
            .{
                .node = node,
                .break_label = out_label,
                .continue_label = loop_label,
            },
        );
    }

    self.append(loop_label);

    _ = try self.generateNode(components.body);

    self.BEQ(
        m.MIR_new_label_op(self.ctx, loop_label),
        (try self.generateNode(components.condition)).?,
        m.MIR_new_uint_op(self.ctx, Value.False.val),
    );

    self.append(out_label);

    self.state.?.break_label = previous_out_label;
    self.state.?.continue_label = previous_continue_label;

    if (components.label != null) {
        _ = self.state.?.breaks_label.pop();
    }

    return null;
}

fn generateFor(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].For;
    const condition_value = self.state.?.ast.nodes.items(.value)[components.condition];

    if (condition_value != null and !condition_value.?.boolean()) {
        return null;
    }

    const cond_label = m.MIR_new_label(self.ctx);
    const out_label = m.MIR_new_label(self.ctx);
    const previous_out_label = self.state.?.break_label;
    self.state.?.break_label = out_label;
    const previous_continue_label = self.state.?.continue_label;
    self.state.?.continue_label = cond_label;

    if (components.label != null) {
        try self.state.?.breaks_label.append(
            self.gc.allocator,
            .{
                .node = node,
                .break_label = out_label,
                .continue_label = cond_label,
            },
        );
    }

    if (self.state.?.ast_node != node) {
        // Init expressions (if not hotspot)
        for (components.init_declarations) |expr| {
            _ = try self.generateNode(expr);
        }
    }

    // Condition
    self.append(cond_label);

    self.BEQ(
        m.MIR_new_label_op(self.ctx, out_label),
        (try self.generateNode(components.condition)).?,
        m.MIR_new_uint_op(self.ctx, Value.False.val),
    );

    _ = try self.generateNode(components.body);

    // Post loop
    for (components.post_loop) |expr| {
        _ = try self.generateNode(expr);
    }

    self.JMP(cond_label);

    self.append(out_label);

    self.state.?.break_label = previous_out_label;
    self.state.?.continue_label = previous_continue_label;

    if (components.label != null) {
        _ = self.state.?.breaks_label.pop();
    }

    return null;
}

fn findBreakLabel(self: *Self, node: Ast.Node.Index) Error!Break {
    if (self.state.?.breaks_label.items.len == 0) {
        // The label might be outside the hotspot being compiled
        // FIXME: It would be better to find this out before compiling
        return error.CantCompile;
    }

    for (self.state.?.breaks_label.items.len - 1..0) |i| {
        const brk = self.state.?.breaks_label.items[i];

        if (brk.node == node) {
            return brk;
        }
    }

    // The label might be outside the hotspot being compiled
    // FIXME: It would be better to find this out before compiling
    return error.CantCompile;
}

fn generateBreak(self: *Self, break_node: Ast.Node.Index) Error!?m.MIR_op_t {
    try self.closeScope(break_node);

    if (self.state.?.ast.nodes.items(.components)[break_node].Break.destination) |label_node| {
        self.JMP((try self.findBreakLabel(label_node)).break_label);
    } else {
        self.JMP(self.state.?.break_label.?);
    }

    return null;
}

fn generateContinue(self: *Self, continue_node: Ast.Node.Index) Error!?m.MIR_op_t {
    try self.closeScope(continue_node);

    if (self.state.?.ast.nodes.items(.components)[continue_node].Continue.destination) |label_node| {
        self.JMP((try self.findBreakLabel(label_node)).continue_label);
    } else {
        self.JMP(self.state.?.continue_label.?);
    }

    return null;
}

fn generateList(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].List;
    const type_def = self.state.?.ast.nodes.items(.type_def)[node];

    const new_list = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("new_list", m.MIR_T_I64),
    );

    try self.buildExternApiCall(
        .bz_newList,
        new_list,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            m.MIR_new_uint_op(self.ctx, type_def.?.toValue().val),
        },
    );

    // Prevent collection
    try self.buildPush(new_list);

    for (components.items) |item| {
        try self.buildExternApiCall(
            .bz_listAppend,
            null,
            &.{
                new_list,
                (try self.generateNode(item)).?,
                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            },
        );
    }

    try self.buildPop(null);

    return new_list;
}

fn generateRange(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].Range;

    const new_range = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("new_range", m.MIR_T_I64),
    );

    try self.buildExternApiCall(
        .bz_newRange,
        new_range,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            (try self.generateNode(components.low)).?,
            (try self.generateNode(components.high)).?,
        },
    );

    return new_range;
}

fn generateMap(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].Map;
    const type_def = self.state.?.ast.nodes.items(.type_def)[node];

    const new_map = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("new_map", m.MIR_T_I64),
    );

    try self.buildExternApiCall(
        .bz_newMap,
        new_map,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            m.MIR_new_uint_op(self.ctx, @constCast(type_def.?).toValue().val),
        },
    );

    // Prevent collection
    try self.buildPush(new_map);

    for (components.entries) |entry| {
        try self.buildExternApiCall(
            .bz_mapSet,
            null,
            &.{
                new_map,
                (try self.generateNode(entry.key)).?,
                (try self.generateNode(entry.value)).?,
                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            },
        );
    }

    try self.buildPop(null);

    return new_map;
}

fn generateDot(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].Dot;
    const type_defs = self.state.?.ast.nodes.items(.type_def);
    const tags = self.state.?.ast.tokens.items(.tag);

    const callee_type = type_defs[components.callee].?;
    const member_lexeme = self.state.?.ast.tokens.items(.lexeme)[components.identifier];

    switch (callee_type.def_type) {
        .Fiber => {
            switch (components.member_kind) {
                .Call => return try self.generateCall(components.value_or_call_or_enum.Call),
                else => {
                    const res = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("res", m.MIR_T_I64),
                    );
                    try self.buildExternApiCall(
                        .bz_getFiberProperty,
                        res,
                        &.{
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(
                                self.ctx,
                                o.ObjFiber.memberIndexByName(member_lexeme).?,
                            ),
                            m.MIR_new_uint_op(self.ctx, 1),
                        },
                    );

                    return res;
                },
            }
        },

        .Pattern => {
            switch (components.member_kind) {
                .Call => return try self.generateCall(components.value_or_call_or_enum.Call),
                else => {
                    const res = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("res", m.MIR_T_I64),
                    );
                    try self.buildExternApiCall(
                        .bz_getPatternProperty,
                        res,
                        &.{
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(
                                self.ctx,
                                o.ObjPattern.memberIndexByName(member_lexeme).?,
                            ),
                            m.MIR_new_uint_op(self.ctx, 1),
                        },
                    );

                    return res;
                },
            }
        },

        .String => {
            switch (components.member_kind) {
                .Call => return try self.generateCall(components.value_or_call_or_enum.Call),
                else => {
                    const res = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("res", m.MIR_T_I64),
                    );
                    try self.buildExternApiCall(
                        .bz_getStringProperty,
                        res,
                        &.{
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(
                                self.ctx,
                                o.ObjString.memberIndexByName(member_lexeme).?,
                            ),
                            m.MIR_new_uint_op(self.ctx, 1),
                        },
                    );

                    return res;
                },
            }
        },

        .Range => {
            switch (components.member_kind) {
                .Call => return try self.generateCall(components.value_or_call_or_enum.Call),
                else => {
                    const res = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("res", m.MIR_T_I64),
                    );
                    try self.buildExternApiCall(
                        .bz_getRangeProperty,
                        res,
                        &.{
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(
                                self.ctx,
                                o.ObjRange.memberIndexByName(member_lexeme).?,
                            ),
                            m.MIR_new_uint_op(self.ctx, 1),
                        },
                    );

                    return res;
                },
            }
        },

        .Object => {
            switch (components.member_kind) {
                .Call => return try self.generateCall(components.value_or_call_or_enum.Call),
                .Value => {
                    const field = callee_type.resolved_type.?.Object.fields
                        .get(member_lexeme).?;

                    const assign_token = tags[components.value_or_call_or_enum.Value.assign_token];
                    const gen_value = (try self.generateNode(components.value_or_call_or_enum.Value.value)).?;

                    if (assign_token == .Equal) {
                        try self.buildExternApiCall(
                            .bz_setObjectField,
                            null,
                            &.{
                                (try self.generateNode(components.callee)).?,
                                m.MIR_new_uint_op(self.ctx, field.index),
                                gen_value,
                                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                            },
                        );

                        return gen_value;
                    }

                    const res = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("res", m.MIR_T_I64),
                    );

                    try self.buildExternApiCall(
                        .bz_getObjectField,
                        res,
                        &.{
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(self.ctx, field.index),
                        },
                    );

                    try self.buildBinary(
                        assign_token,
                        field.type_def.def_type,
                        res,
                        gen_value,
                        res,
                    );

                    try self.buildExternApiCall(
                        .bz_setObjectField,
                        null,
                        &.{
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(self.ctx, field.index),
                            res,
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                        },
                    );

                    return res;
                },
                else => {
                    const field = callee_type.resolved_type.?.Object.fields
                        .get(member_lexeme).?;

                    const res = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("res", m.MIR_T_I64),
                    );
                    try self.buildExternApiCall(
                        .bz_getObjectField,
                        res,
                        &.{
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(self.ctx, field.index),
                        },
                    );

                    return res;
                },
            }
        },

        .ObjectInstance, .ProtocolInstance => {
            switch (components.member_kind) {
                .Call => return try self.generateCall(components.value_or_call_or_enum.Call),
                .Value => {
                    std.debug.assert(callee_type.def_type == .ObjectInstance);
                    const field = callee_type.resolved_type.?.ObjectInstance.of
                        .resolved_type.?.Object.fields
                        .get(member_lexeme).?;

                    const assign_token = tags[components.value_or_call_or_enum.Value.assign_token];
                    const gen_value = (try self.generateNode(components.value_or_call_or_enum.Value.value)).?;

                    if (assign_token == .Equal) {
                        try self.buildExternApiCall(
                            .bz_setObjectInstanceProperty,
                            null,
                            &.{
                                (try self.generateNode(components.callee)).?,
                                m.MIR_new_uint_op(
                                    self.ctx,
                                    field.index,
                                ),
                                gen_value,
                                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                            },
                        );

                        return gen_value;
                    }

                    const res = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("res", m.MIR_T_I64),
                    );

                    try self.buildExternApiCall(
                        .bz_getObjectInstanceProperty,
                        res,
                        &.{
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(self.ctx, field.index),
                        },
                    );

                    try self.buildBinary(
                        assign_token,
                        field.type_def.def_type,
                        res,
                        gen_value,
                        res,
                    );

                    try self.buildExternApiCall(
                        .bz_setObjectInstanceProperty,
                        null,
                        &.{
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(
                                self.ctx,
                                field.index,
                            ),
                            res,
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                        },
                    );

                    return res;
                },
                else => {
                    const field = if (callee_type.def_type == .ObjectInstance)
                        callee_type.resolved_type.?.ObjectInstance.of
                            .resolved_type.?.Object.fields
                            .get(member_lexeme)
                    else
                        null;

                    const res = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("res", m.MIR_T_I64),
                    );

                    if (field) |f| {
                        if (f.method) {
                            try self.buildExternApiCall(
                                .bz_getObjectInstanceMethod,
                                res,
                                &.{
                                    (try self.generateNode(components.callee)).?,
                                    m.MIR_new_uint_op(self.ctx, f.index),
                                    m.MIR_new_uint_op(self.ctx, 1),
                                    m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                                },
                            );
                        } else {
                            try self.buildExternApiCall(
                                .bz_getObjectInstanceProperty,
                                res,
                                &.{
                                    (try self.generateNode(components.callee)).?,
                                    m.MIR_new_uint_op(self.ctx, f.index),
                                },
                            );
                        }
                    } else {
                        try self.buildExternApiCall(
                            .bz_getProtocolMethod,
                            res,
                            &.{
                                (try self.generateNode(components.callee)).?,
                                m.MIR_new_uint_op(self.ctx, (try self.getString(member_lexeme)).toValue().val),
                                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                            },
                        );
                    }

                    return res;
                },
            }
        },

        .ForeignContainer => {
            switch (components.member_kind) {
                .Call => return try self.generateCall(components.value_or_call_or_enum.Call),
                .Value => {
                    const field_type_def = callee_type.resolved_type.?.ForeignContainer
                        .buzz_type
                        .get(member_lexeme).?;
                    const field_index = callee_type.resolved_type.?.ForeignContainer
                        .fields
                        .getIndex(member_lexeme).?;

                    const assign_token = tags[components.value_or_call_or_enum.Value.assign_token];
                    const gen_value = (try self.generateNode(components.value_or_call_or_enum.Value.value)).?;

                    if (assign_token == .Equal) {
                        try self.buildExternApiCall(
                            .bz_foreignContainerSet,
                            null,
                            &.{
                                (try self.generateNode(components.callee)).?,
                                m.MIR_new_uint_op(
                                    self.ctx,
                                    field_index,
                                ),
                                gen_value,
                                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                            },
                        );

                        return gen_value;
                    }

                    const res = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("res", m.MIR_T_I64),
                    );

                    try self.buildExternApiCall(
                        .bz_foreignContainerGet,
                        res,
                        &.{
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(
                                self.ctx,
                                field_index,
                            ),
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                        },
                    );

                    try self.buildBinary(
                        assign_token,
                        field_type_def.def_type,
                        res,
                        gen_value,
                        res,
                    );

                    try self.buildExternApiCall(
                        .bz_foreignContainerSet,
                        null,
                        &.{
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(
                                self.ctx,
                                field_index,
                            ),
                            res,
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                        },
                    );

                    return res;
                },
                else => {
                    const res = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("res", m.MIR_T_I64),
                    );

                    try self.buildExternApiCall(
                        .bz_foreignContainerGet,
                        res,
                        &.{
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(
                                self.ctx,
                                callee_type.resolved_type.?.ForeignContainer
                                    .fields
                                    .getIndex(member_lexeme).?,
                            ),
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                        },
                    );

                    return res;
                },
            }
        },

        .Enum => {
            // Capture the receiver before buildPush reuses the shared index register.
            const enum_case = components.value_or_call_or_enum.EnumCase;
            const enum_value = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("enum_value", m.MIR_T_I64),
            );
            self.MOV(enum_value, (try self.generateNode(components.callee)).?);
            const res = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("res", m.MIR_T_I64),
            );

            // Enum case construction allocates an instance; keep the receiver alive across the call.
            try self.buildPush(enum_value);

            try self.buildExternApiCall(
                .bz_getEnumCaseByIndex,
                res,
                &.{
                    enum_value,
                    m.MIR_new_uint_op(self.ctx, @intCast(enum_case)),
                    m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                },
            );

            try self.buildPop(null);

            return res;
        },

        .EnumInstance => {
            const res = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("res", m.MIR_T_I64),
            );
            try self.buildExternApiCall(
                .bz_getEnumInstanceValue,
                res,
                &.{
                    (try self.generateNode(components.callee)).?,
                },
            );

            return res;
        },

        .List => {
            switch (components.member_kind) {
                .Call => return try self.generateCall(components.value_or_call_or_enum.Call),
                else => {
                    const res = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("res", m.MIR_T_I64),
                    );
                    try self.buildExternApiCall(
                        .bz_getListProperty,
                        res,
                        &.{
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(self.ctx, o.ObjList.memberIndexByName(member_lexeme).?),
                            m.MIR_new_uint_op(self.ctx, 1),
                        },
                    );

                    return res;
                },
            }
        },

        .Map => {
            switch (components.member_kind) {
                .Call => return try self.generateCall(components.value_or_call_or_enum.Call),
                else => {
                    const res = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("res", m.MIR_T_I64),
                    );
                    try self.buildExternApiCall(
                        .bz_getMapProperty,
                        res,
                        &.{
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                            (try self.generateNode(components.callee)).?,
                            m.MIR_new_uint_op(self.ctx, o.ObjMap.memberIndexByName(member_lexeme).?),
                            m.MIR_new_uint_op(self.ctx, 1),
                        },
                    );

                    return res;
                },
            }
        },

        else => unreachable,
    }
}

fn generateAnonymousEnumCase(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].AnonymousEnumCase;
    const enum_case = components.resolved_case orelse return error.CantCompile;
    const type_defs = self.state.?.ast.nodes.items(.type_def);
    if (type_defs[node] == null or type_defs[node].?.def_type != .EnumInstance) {
        return error.CantCompile;
    }

    const enum_value = type_defs[node].?.resolved_type.?.EnumInstance
        .of
        .resolved_type.?.Enum
        .value.?;

    const res = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("res", m.MIR_T_I64),
    );
    const enum_value_operand = m.MIR_new_uint_op(self.ctx, enum_value.toValue().val);
    try self.buildPush(enum_value_operand);

    try self.buildExternApiCall(
        .bz_getEnumCaseByIndex,
        res,
        &.{
            enum_value_operand,
            m.MIR_new_uint_op(self.ctx, @intCast(enum_case)),
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
        },
    );
    try self.buildPop(null);

    return res;
}

fn generateSubscript(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].Subscript;
    const type_defs = self.state.?.ast.nodes.items(.type_def);
    const tags = self.state.?.ast.tokens.items(.tag);

    const subscripted = (try self.generateNode(components.subscripted)).?;
    const index_val = (try self.generateNode(components.index)).?;
    const value = if (components.value) |val| (try self.generateNode(val)).? else null;

    switch (type_defs[components.subscripted].?.def_type) {
        .List => {
            const index = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("index", m.MIR_T_I64),
            );

            try self.unwrap(.Integer, index_val, index);

            if (value) |val| {
                if (tags[components.assign_token.?] != .Equal) {
                    const res = m.MIR_new_reg_op(
                        self.ctx,
                        try self.REG("res", m.MIR_T_I64),
                    );
                    try self.buildExternApiCall(
                        .bz_listGet,
                        res,
                        &.{
                            subscripted,
                            index,
                            m.MIR_new_uint_op(self.ctx, 0),
                        },
                    );

                    try self.buildBinary(
                        tags[components.assign_token.?],
                        type_defs[components.value.?].?.def_type,
                        res,
                        val,
                        res,
                    );

                    try self.buildExternApiCall(
                        .bz_listSet,
                        null,
                        &.{
                            subscripted,
                            index,
                            res,
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                        },
                    );
                } else {
                    try self.buildExternApiCall(
                        .bz_listSet,
                        null,
                        &.{
                            subscripted,
                            index,
                            val,
                            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                        },
                    );
                }

                return subscripted;
            }

            const res = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("res", m.MIR_T_I64),
            );

            try self.buildExternApiCall(
                .bz_listGet,
                res,
                &.{
                    subscripted,
                    index,
                    m.MIR_new_uint_op(
                        self.ctx,
                        if (components.checked) 1 else 0,
                    ),
                },
            );

            return res;
        },
        .String => {
            const res = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("res", m.MIR_T_I64),
            );

            try self.buildExternApiCall(
                .bz_stringSubscript,
                res,
                &.{
                    subscripted,
                    index_val,
                    m.MIR_new_uint_op(
                        self.ctx,
                        if (components.checked) 1 else 0,
                    ),
                    m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                },
            );

            return res;
        },
        .Map => {
            if (value) |val| {
                try self.buildExternApiCall(
                    .bz_mapSet,
                    null,
                    &.{
                        subscripted,
                        index_val,
                        val,
                        m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                    },
                );

                return subscripted;
            }

            const res = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("res", m.MIR_T_I64),
            );

            try self.buildExternApiCall(
                .bz_mapGet,
                res,
                &.{
                    subscripted,
                    index_val,
                },
            );

            return res;
        },
        else => unreachable,
    }
}

fn generateIs(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].Is;

    const res = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("res", m.MIR_T_I64),
    );

    try self.buildExternApiCall(
        .bz_valueIs,
        res,
        &.{
            (try self.generateNode(components.left)).?,
            m.MIR_new_uint_op(
                self.ctx,
                self.state.?.ast.nodes.items(.value)[components.constant].?.val,
            ),
        },
    );

    return res;
}

fn generateAs(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].As;

    const left = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("left", m.MIR_T_I64),
    );
    self.MOV(
        left,
        (try self.generateNode(components.left)).?,
    );

    const res = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("res", m.MIR_T_I64),
    );

    try self.buildExternApiCall(
        .bz_valueIs,
        res,
        &.{
            left,
            m.MIR_new_uint_op(
                self.ctx,
                self.state.?.ast.nodes.items(.value)[components.constant].?.val,
            ),
        },
    );

    const casted_label = m.MIR_new_label(self.ctx);

    self.BEQ(
        m.MIR_new_label_op(self.ctx, casted_label),
        res,
        m.MIR_new_uint_op(self.ctx, Value.True.val),
    );

    if (components.force) {
        try self.buildExternApiCall(
            .throwCastError,
            null,
            &.{
                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                m.MIR_new_uint_op(
                    self.ctx,
                    self.state.?.ast.nodes.items(.value)[components.constant].?.val,
                ),
            },
        );
    } else {
        self.MOV(
            left,
            m.MIR_new_uint_op(self.ctx, Value.Null.val),
        );
    }

    self.append(casted_label);

    return left;
}

fn generateTry(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].Try;
    const type_defs = self.state.?.ast.nodes.items(.type_def);

    const raise_label = m.MIR_new_label(self.ctx);
    const out_label = m.MIR_new_label(self.ctx);
    const catch_label = m.MIR_new_label(self.ctx);
    var clause_labels = std.ArrayList(m.MIR_insn_t).empty;
    defer clause_labels.deinit(self.gc.allocator);

    for (components.clauses) |_| {
        try clause_labels.append(
            self.gc.allocator,
            m.MIR_new_label(self.ctx),
        );
    }

    const unconditional_label = if (components.unconditional_clause != null)
        m.MIR_new_label(self.ctx)
    else
        null;

    const index = try self.REG("index", m.MIR_T_I64);
    const stack_top_ptr_base = try self.REG("stack_top_ptr_base", m.MIR_T_I64);

    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    // *[*]Value
    const stack_top_ptr = m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_P,
        @offsetOf(o.NativeCtx, "stack_top"),
        self.state.?.ctx_reg.?,
        index,
        1,
    );

    self.MOV(
        m.MIR_new_reg_op(self.ctx, stack_top_ptr_base),
        stack_top_ptr,
    );

    // [*]Value
    const stack_top = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("stack_top", m.MIR_T_I64),
    );

    self.MOV(
        stack_top,
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_P,
            0,
            stack_top_ptr_base,
            index,
            1,
        ),
    );

    // Set it as current jump env
    const try_ctx = m.MIR_new_reg_op(self.ctx, try self.REG("try_ctx", m.MIR_T_I64));
    try self.buildExternApiCall(
        .bz_setTryCtx,
        try_ctx,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
        },
    );

    const env = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("env", m.MIR_T_I64),
    );
    self.ADD(
        env,
        try_ctx,
        m.MIR_new_uint_op(self.ctx, @offsetOf(TryCtx, "env")),
    );

    const status = try self.REG("status", m.MIR_T_I64);
    try self.buildExternApiCall(
        .setjmp,
        m.MIR_new_reg_op(self.ctx, status),
        &.{env},
    );

    self.BEQ(
        m.MIR_new_label_op(self.ctx, catch_label),
        m.MIR_new_reg_op(self.ctx, status),
        m.MIR_new_int_op(self.ctx, 1),
    );

    _ = try self.generateNode(components.body);

    self.JMP(out_label);

    self.append(catch_label);

    const payload = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("payload", m.MIR_T_I64),
    );
    try self.buildPop(payload);

    // Get stack top as it was before try block
    // Close upvalues up to it
    try self.buildExternApiCall(
        .bz_closeUpValues,
        null,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            stack_top,
        },
    );

    // Restore stack top as it was before the try block
    self.MOV(
        try self.LOAD(stack_top_ptr),
        stack_top,
    );

    // Put error back on stack
    try self.buildPush(payload);

    self.JMP(if (clause_labels.items.len > 0)
        clause_labels.items[0]
    else
        unconditional_label.?);

    for (components.clauses, 0..) |clause, idx| {
        const label = clause_labels.items[idx];

        self.append(label);

        // Get error payload from stack
        const err_payload = try self.REG("err_paylaod", m.MIR_T_I64);
        try self.buildPeek(
            0,
            m.MIR_new_reg_op(self.ctx, err_payload),
        );

        const matches = try self.REG("matches", m.MIR_T_I64);
        try self.buildExternApiCall(
            .bz_valueIs,
            m.MIR_new_reg_op(self.ctx, matches),
            &.{
                m.MIR_new_reg_op(self.ctx, err_payload),
                m.MIR_new_uint_op(self.ctx, @constCast(type_defs[clause.type_def].?).toValue().val),
            },
        );

        try self.unwrap(
            .Boolean,
            m.MIR_new_reg_op(self.ctx, matches),
            m.MIR_new_reg_op(self.ctx, matches),
        );

        self.BEQ(
            m.MIR_new_label_op(
                self.ctx,
                if (idx < components.clauses.len - 1)
                    clause_labels.items[idx + 1]
                else if (unconditional_label) |unconditional|
                    unconditional
                else
                    raise_label,
            ),
            m.MIR_new_reg_op(self.ctx, matches),
            m.MIR_new_uint_op(self.ctx, 0),
        );

        // Unwind TryCtx
        try self.buildExternApiCall(
            .bz_popTryCtx,
            null,
            &.{
                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            },
        );

        _ = try self.generateNode(clause.body);

        self.JMP(out_label);
    }

    if (unconditional_label) |label| {
        self.append(label);

        // Unwind TryCtx
        try self.buildExternApiCall(
            .bz_popTryCtx,
            null,
            &.{
                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            },
        );

        _ = try self.generateNode(components.unconditional_clause.?);

        self.JMP(out_label);
    }

    self.append(raise_label);

    // Unwind TryCtx
    try self.buildExternApiCall(
        .bz_popTryCtx,
        null,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
        },
    );

    // Raise error again
    try self.buildExternApiCall(
        .bz_rethrow,
        null,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
        },
    );

    self.append(out_label);

    // Unwind TryCtx
    try self.buildExternApiCall(
        .bz_popTryCtx,
        null,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
        },
    );

    return null;
}

fn generateThrow(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].Throw;

    if (components.unconditional) {
        self.state.?.return_emitted = true;
    }

    try self.buildExternApiCall(
        .bz_throw,
        null,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            (try self.generateNode(components.expression)).?,
        },
    );

    return null;
}

fn generateUnwrap(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].Unwrap;

    const value = (try self.generateNode(components.unwrapped)).?;

    // Remember that we need to had a terminator to this block that will jump at the end of the optionals chain
    if (self.state.?.opt_jumps.items.len == 0 or components.start_opt_jumps) {
        try self.state.?.opt_jumps.append(
            self.gc.allocator,
            .{
                // Store the value on the stack, that spot will be overwritten with the final value of the optional chain
                .alloca = try self.REG("opt", m.MIR_T_I64),
                .current_insn = .empty,
            },
        );
    } else if (self.state.?.opt_jumps.items.len == 0) {
        @panic("Unwrap node not marked as starting opt_jumps but not ongoing opt_jumps");
    }

    const current_insn = m.MIR_new_insn_arr(
        self.ctx,
        @backingInt(m.MIR_Instruction.MOV),
        2,
        &.{
            m.MIR_new_reg_op(
                self.ctx,
                self.state.?.opt_jumps.items[@intCast(self.state.?.opt_jumps.items.len - 1)].alloca,
            ),
            value,
        },
    );

    self.append(
        current_insn,
    );

    try self.state.?.opt_jumps.items[@intCast(self.state.?.opt_jumps.items.len - 1)]
        .current_insn
        .append(self.gc.allocator, current_insn);

    return value;
}

/// Finds the declared object global backing an inferred anonymous object init.
fn objectGlobalSlotForInstanceType(self: *Self, type_def: *o.ObjTypeDef) ?usize {
    if (type_def.def_type != .ObjectInstance) {
        return null;
    }

    const object_def = type_def.resolved_type.?.ObjectInstance.of
        .resolved_type.?.Object;
    if (object_def.anonymous) {
        return null;
    }

    for (self.state.?.closure.globals.items, 0..) |global, slot| {
        if (!global.isObj()) {
            continue;
        }

        const object = o.ObjObject.cast(global.obj()) orelse continue;
        const global_object_def = object.type_def.resolved_type.?.Object;
        if (std.mem.eql(
            u8,
            object_def.qualified_name.string,
            global_object_def.qualified_name.string,
        )) {
            return slot;
        }
    }

    return null;
}

fn generateObjectInit(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const lexemes = self.state.?.ast.tokens.items(.lexeme);
    const components = self.state.?.ast.nodes.items(.components)[node].ObjectInit;
    const type_defs = self.state.?.ast.nodes.items(.type_def);
    const type_def = type_defs[node];

    if (type_def.?.def_type == .ForeignContainer) {
        return self.generateForeignContainerInit(node);
    }

    const object = if (components.object != null and type_defs[components.object.?].?.def_type == .Object)
        (try self.generateNode(components.object.?)).?
    else if (self.objectGlobalSlotForInstanceType(type_def.?)) |slot|
        try self.buildGetGlobal(slot)
    else
        m.MIR_new_uint_op(self.ctx, Value.Null.val);

    const typedef = m.MIR_new_uint_op(
        self.ctx,
        @constCast(type_def.?).toValue().val,
    );

    const instance = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("instance", m.MIR_T_I64),
    );
    try self.buildExternApiCall(
        .bz_newObjectInstance,
        instance,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            object,
            typedef,
        },
    );

    // Push to prevent collection
    try self.buildPush(instance);

    for (components.properties) |property| {
        try self.buildExternApiCall(
            .bz_setObjectInstanceProperty,
            null,
            &.{
                instance,
                m.MIR_new_uint_op(
                    self.ctx,
                    type_def.?.resolved_type.?.ObjectInstance.of
                        .resolved_type.?.Object.fields
                        .get(lexemes[property.name]).?.index,
                ),
                (try self.generateNode(property.value)).?,
                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            },
        );
    }

    try self.buildPop(instance);

    return instance;
}

fn generateForeignContainerInit(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].ObjectInit;
    const type_defs = self.state.?.ast.nodes.items(.type_def);
    const type_def = type_defs[node];
    const lexemes = self.state.?.ast.tokens.items(.lexeme);

    const instance = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("instance", m.MIR_T_I64),
    );
    try self.buildExternApiCall(
        .bz_newForeignContainerInstance,
        instance,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            m.MIR_new_uint_op(
                self.ctx,
                @constCast(type_def.?).toValue().val,
            ),
        },
    );

    for (components.properties) |property| {
        try self.buildExternApiCall(
            .bz_foreignContainerSet,
            null,
            &.{
                instance,
                m.MIR_new_uint_op(
                    self.ctx,
                    type_def.?.resolved_type.?.ForeignContainer
                        .fields
                        .getIndex(lexemes[property.name]).?,
                ),
                (try self.generateNode(property.value)).?,
                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            },
        );
    }

    return instance;
}

fn generateForceUnwrap(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].ForceUnwrap;

    const expr = (try self.generateNode(components.unwrapped)).?;

    const out_label = m.MIR_new_label(self.ctx);

    self.BNE(
        out_label,
        expr,
        m.MIR_new_uint_op(self.ctx, Value.Null.val),
    );

    try self.buildExternApiCall(
        .throwUnwrapError,
        null,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
        },
    );

    self.append(out_label);

    return expr;
}

fn generateUnary(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].Unary;
    const left_type_def = self.state.?.ast.nodes.items(.type_def)[components.expression];

    const left = (try self.generateNode(components.expression)).?;
    const result = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("result", m.MIR_T_I64),
    );

    switch (components.operator) {
        .Bnot => {
            if (left_type_def.?.def_type == .UnsignedInteger) {
                const unsigned_result = m.MIR_new_reg_op(
                    self.ctx,
                    try self.REG("unsigned_result", m.MIR_T_I64),
                );
                try self.unwrap(.UnsignedInteger, left, unsigned_result);
                self.NOT(unsigned_result, unsigned_result);
                try self.wrap(.UnsignedInteger, unsigned_result, result);
            } else {
                try self.unwrap(.Integer, left, result);
                self.NOT(result, result);
                try self.wrap(.Integer, result, result);
            }
        },
        .Bang => {
            try self.unwrap(.Boolean, left, result);

            const true_label = m.MIR_new_label(self.ctx);
            const out_label = m.MIR_new_label(self.ctx);

            self.BEQ(
                m.MIR_new_label_op(self.ctx, true_label),
                result,
                m.MIR_new_uint_op(self.ctx, 1),
            );

            self.MOV(
                result,
                m.MIR_new_uint_op(self.ctx, Value.True.val),
            );

            self.JMP(out_label);

            self.append(true_label);

            self.MOV(
                result,
                m.MIR_new_uint_op(self.ctx, Value.False.val),
            );

            self.append(out_label);
        },
        .Minus => {
            if (left_type_def.?.def_type == .Integer) {
                try self.unwrap(.Integer, left, result);
                self.NEG(result, result);

                try self.wrap(.Integer, result, result);
            } else if (left_type_def.?.def_type == .UnsignedInteger) {
                const unsigned_value = m.MIR_new_reg_op(
                    self.ctx,
                    try self.REG("unsigned_value", m.MIR_T_I64),
                );
                try self.unwrap(.UnsignedInteger, left, unsigned_value);
                self.NEG(unsigned_value, unsigned_value);
                try self.wrap(.Integer, unsigned_value, result);
            } else {
                const unwrapped = m.MIR_new_reg_op(
                    self.ctx,
                    try self.REG("unwrapped", m.MIR_T_D),
                );
                try self.unwrap(.Double, left, unwrapped);
                self.DNEG(unwrapped, unwrapped);

                try self.wrap(.Double, unwrapped, result);
            }
        },
        else => unreachable,
    }

    return result;
}

fn generatePattern(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const value = self.state.?.ast.nodes.items(.components)[node].Pattern.toValue();

    for (self.state.?.closure.function.chunk.constants.items) |constant| {
        if (constant.eql(value)) {
            return m.MIR_new_uint_op(
                self.ctx,
                constant.val,
            );
        }
    }

    // Pattern literals must be rooted by the owning function chunk before JIT can embed them.
    // Async JIT cannot mutate chunk constants from the worker thread.
    if (BuildOptions.jit_asynchronous) {
        return error.CantCompile;
    }

    try self.state.?.closure.function.chunk.constants.append(
        self.gc.allocator,
        value,
    );

    return m.MIR_new_uint_op(
        self.ctx,
        value.val,
    );
}

fn generateForEach(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].ForEach;
    const iterable_type_def = self.state.?.ast.nodes.items(.type_def)[components.iterable];

    // If iterable is empty constant, skip the node
    if (self.state.?.ast.nodes.items(.value)[components.iterable]) |iterable| {
        if (switch (iterable.obj().obj_type) {
            .List => o.ObjList.cast(iterable.obj()).?.items.items.len == 0,
            .Map => o.ObjMap.cast(iterable.obj()).?.map.count() == 0,
            .String => o.ObjString.cast(iterable.obj()).?.string.len == 0,
            .Enum => o.ObjEnum.cast(iterable.obj()).?.cases.len == 0,
            .Range => o.ObjRange.cast(iterable.obj()).?.high == o.ObjRange.cast(iterable.obj()).?.low,
            else => unreachable,
        }) {
            return null;
        }
    }

    const iterable = if (self.state.?.ast_node != node) regular: {
        // key, value, hidden state, and iterable are locals of the foreach scope
        // var declaration so will push value on stack
        _ = try self.generateNode(components.key);
        // var declaration so will push value on stack
        _ = try self.generateNode(components.value);
        _ = try self.generateNode(components.map_index);
        const iterable = (try self.generateNode(components.iterable)).?;
        try self.buildPush(iterable);

        break :regular iterable;
    } else hotspot: {
        // When the loop is a hotspot, the foreach setup has already been done and the iterable is at the top of the stack
        const iterable = m.MIR_new_reg_op(
            self.ctx,
            try self.REG("iterable", m.MIR_T_I64),
        );

        try self.buildPeek(
            0,
            iterable,
        );

        break :hotspot iterable;
    };

    const is_map_foreach = iterable_type_def.?.def_type == .Map;
    const key_ptr = try self.buildStackPtr(3);
    const value_ptr = try self.buildStackPtr(2);
    const map_index_ptr = try self.buildStackPtr(1);

    if (self.state.?.ast_node != node and is_map_foreach) {
        // Mirror bytecode foreach setup: start the hidden index at -1 so the
        // first iteration advances to key slot 0.
        self.MOV(
            try self.LOAD(map_index_ptr),
            m.MIR_new_uint_op(self.ctx, Value.fromDouble(-1).val),
        );
    }

    const cond_label = m.MIR_new_label(self.ctx);
    const out_label = m.MIR_new_label(self.ctx);

    const previous_out_label = self.state.?.break_label;
    self.state.?.break_label = out_label;
    const previous_continue_label = self.state.?.continue_label;
    self.state.?.continue_label = cond_label;

    if (components.label != null) {
        try self.state.?.breaks_label.append(
            self.gc.allocator,
            .{
                .node = node,
                .break_label = out_label,
                .continue_label = cond_label,
            },
        );
    }

    self.append(cond_label);

    // Call appropriate `next` method
    if (iterable_type_def.?.def_type == .Fiber) {
        // TODO: fiber foreach (tricky, need to complete foreach op after it has yielded)
        return Error.CantCompile;
    } else if (iterable_type_def.?.def_type == .Enum) {
        try self.buildExternApiCall(
            .bz_enumNext,
            try self.LOAD(value_ptr),
            &.{
                iterable,
                try self.LOAD(value_ptr),
                m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
            },
        );

        // If next value is the sentinel stop, otherwise do loop
        self.BEQ(
            m.MIR_new_label_op(self.ctx, out_label),
            try self.LOAD(value_ptr),
            m.MIR_new_uint_op(self.ctx, Value.Sentinel.val),
        );
    } else if (iterable_type_def.?.def_type == .Range) {
        try self.buildExternApiCall(
            .bz_rangeNext,
            try self.LOAD(value_ptr),
            &.{
                iterable,
                try self.LOAD(value_ptr),
            },
        );

        // If next key is null stop, otherwise do loop
        self.BEQ(
            m.MIR_new_label_op(self.ctx, out_label),
            try self.LOAD(value_ptr),
            m.MIR_new_uint_op(self.ctx, Value.Sentinel.val),
        );
    } else {
        // The `next` method will store the new key in the key local
        try self.buildExternApiCall(
            switch (iterable_type_def.?.def_type) {
                .String => .bz_stringNext,
                .List => .bz_listNext,
                .Map => .bz_mapForeachNext,
                else => unreachable,
            },
            if (is_map_foreach) null else try self.LOAD(value_ptr),
            if (iterable_type_def.?.def_type == .Map)
                &.{
                    iterable,
                    // Pass ptrs so the helper can update key, value, and the hidden index.
                    key_ptr,
                    value_ptr,
                    map_index_ptr,
                    m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                }
            else
                &.{
                    iterable,
                    // Pass ptr so the method can put the new key in it.
                    key_ptr,
                    m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                },
        );

        // If the iteration state slot is the sentinel stop, otherwise loop
        self.BEQ(
            m.MIR_new_label_op(self.ctx, out_label),
            try self.LOAD(key_ptr),
            m.MIR_new_uint_op(self.ctx, Value.Sentinel.val),
        );
    }

    _ = try self.generateNode(components.body);

    self.JMP(cond_label);

    self.append(out_label);

    self.state.?.break_label = previous_out_label;
    self.state.?.continue_label = previous_continue_label;

    if (components.label != null) {
        _ = self.state.?.breaks_label.pop();
    }

    return null;
}

fn generateBlock(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    for (self.state.?.ast.nodes.items(.components)[node].Block) |statement| {
        _ = try self.generateNode(statement);
    }

    return null;
}

fn generateBlockExpression(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const statements = self.state.?.ast.nodes.items(.components)[node].BlockExpression;
    const out_label = m.MIR_new_label(self.ctx);
    const out_value = try self.REG("block_expression_out", m.MIR_T_I64);

    const previous_out_label = self.state.?.block_expression_out_label;
    const previous_out_value = self.state.?.block_expression_out_value;
    self.state.?.block_expression_out_label = out_label;
    self.state.?.block_expression_out_value = out_value;
    defer {
        self.state.?.block_expression_out_label = previous_out_label;
        self.state.?.block_expression_out_value = previous_out_value;
    }

    // The typechecker guarantees that value-typed block expressions reach an `out`.
    // Keeping a void fallback lets terminal return/throw-only paths compile without producing a null MIR operand.
    self.MOV(
        m.MIR_new_reg_op(self.ctx, out_value),
        m.MIR_new_uint_op(self.ctx, Value.Void.val),
    );

    for (statements) |statement| {
        _ = try self.generateNode(statement);
    }

    self.append(out_label);

    return m.MIR_new_reg_op(self.ctx, out_value);
}

/// Generates `out` as an early exit from the innermost block expression.
fn generateOut(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    var value = (try self.generateNode(self.state.?.ast.nodes.items(.components)[node].Out)).?;

    if (self.state.?.ast.nodes.items(.patch_opt_jumps)[node]) {
        value = try self.patchOptJumps(node, value);
    }

    if (self.state.?.block_expression_out_label) |out_label| {
        const out_value = self.state.?.block_expression_out_value.?;
        const result = m.MIR_new_reg_op(self.ctx, out_value);

        // Store before closing the scope so `out` can safely use locals from the block expression.
        self.MOV(result, value);
        try self.closeScope(node);
        self.JMP(out_label);

        return result;
    }

    try self.closeScope(node);

    return value;
}

fn generateFunDeclaration(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    return try self.generateFunction(
        self.state.?.ast.nodes.items(.components)[node].FunDeclaration.function,
    );
}

fn generateVarDeclaration(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].VarDeclaration;

    // We should only declare locals
    std.debug.assert(components.slot_type == .Local);

    try self.buildPush(
        if (components.value) |value|
            (try self.generateNode(value)).?
        else
            m.MIR_new_uint_op(
                self.ctx,
                Value.Null.val,
            ),
    );

    return null;
}

fn generateFunction(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const components = self.state.?.ast.nodes.items(.components)[node].Function;
    const function_signature = self.state.?.ast.nodes.items(.components)[components.function_signature.?].FunctionType;
    const type_defs = self.state.?.ast.nodes.items(.type_def);

    const function_def = type_defs[node].?.resolved_type.?.Function;
    const function_type = function_def.function_type;

    // Those are not allowed to be compiled
    std.debug.assert(function_type != .Extern and function_type != .Script and function_type != .ScriptEntryPoint);

    // Get fully qualified name of function
    const qualified_name = try self.getQualifiedName(node, true);
    defer self.gc.allocator.free(qualified_name);

    // If this is not the root function, we need to compile this later
    if (self.state.?.ast_node != node) {
        const nativefn_qualified_name = try self.getQualifiedName(node, false);
        defer self.gc.allocator.free(nativefn_qualified_name);

        try self.queueCollateralFunction(node, null);

        // For now declare it
        const native_raw = m.MIR_new_import(self.ctx, @ptrCast(qualified_name));
        const native = m.MIR_new_import(self.ctx, @ptrCast(nativefn_qualified_name));

        // Call bz_closure
        const dest = m.MIR_new_reg_op(
            self.ctx,
            try self.REG("result", m.MIR_T_I64),
        );

        try self.buildExternApiCall(
            .bz_closure,
            dest,
            &.{
                // ctx
                m.MIR_new_reg_op(self.ctx, self.state.?.ctx_reg.?),
                // function_node
                m.MIR_new_uint_op(self.ctx, node),
                m.MIR_new_ref_op(self.ctx, native),
                m.MIR_new_ref_op(self.ctx, native_raw),
            },
        );

        return dest;
    }

    // FIXME: I don't get why we need this: a simple constant becomes rubbish as soon as we enter MIR_new_func_arr if we don't
    const ctx_name = try self.gc.allocator.dupeSentinel(u8, "ctx", 0);
    defer self.gc.allocator.free(ctx_name);
    const function = m.MIR_new_func_arr(
        self.ctx,
        @ptrCast(qualified_name),
        1,
        &.{m.MIR_T_U64},
        1,
        &.{
            .{
                .type = m.MIR_T_P,
                .name = @ptrCast(ctx_name.ptr),
                .size = undefined,
            },
        },
    );

    self.state.?.function = function;

    // Build ref to ctx arg and vm
    self.state.?.ctx_reg = m.MIR_reg(self.ctx, "ctx", function.u.func);
    self.state.?.vm_reg = m.MIR_new_func_reg(self.ctx, function.u.func, m.MIR_T_I64, "vm");

    const index = try self.REG("index", m.MIR_T_I64);
    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );
    self.MOV(
        m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_P,
            @offsetOf(o.NativeCtx, "vm"),
            self.state.?.ctx_reg.?,
            index,
            0,
        ),
    );

    if (function_signature.lambda) {
        try self.buildReturn(
            (try self.generateNode(components.body.?)) orelse m.MIR_new_uint_op(
                self.ctx,
                Value.Void.val,
            ),
        );

        self.state.?.return_emitted = true;
    } else {
        _ = try self.generateNode(components.body.?);
    }

    if (type_defs[self.state.?.ast_node].?.resolved_type.?.Function.return_type.def_type == .Void and !self.state.?.return_emitted) {
        try self.buildReturn(m.MIR_new_uint_op(self.ctx, Value.Void.val));
    }

    m.MIR_finish_func(self.ctx);

    // Add the NativeFn version of the function
    const native_fn = try self.generateNativeFn(node, function);

    try self.functions_queue.put(
        self.gc.allocator,
        node,
        .{
            .native = native_fn,
            .native_raw = self.state.?.function.?,
        },
    );

    return m.MIR_new_ref_op(self.ctx, function);
}

fn generateHotspotFunction(self: *Self, node: Ast.Node.Index) Error!?m.MIR_op_t {
    const tag = self.state.?.ast.nodes.items(.tag)[node];

    std.debug.assert(tag.isHotspot());

    const qualified_name = try self.getQualifiedName(node, false);
    defer self.gc.allocator.free(qualified_name);

    const ctx_name = try self.gc.allocator.dupeSentinel(u8, "ctx", 0);
    defer self.gc.allocator.free(ctx_name);
    const function = m.MIR_new_func_arr(
        self.ctx,
        @ptrCast(qualified_name),
        1,
        &.{m.MIR_T_U64},
        1,
        &.{
            .{
                .type = m.MIR_T_P,
                .name = @ptrCast(ctx_name.ptr),
                .size = undefined,
            },
        },
    );

    self.state.?.function = function;

    // Build ref to ctx arg and vm
    self.state.?.ctx_reg = m.MIR_reg(self.ctx, "ctx", function.u.func);
    self.state.?.vm_reg = m.MIR_new_func_reg(self.ctx, function.u.func, m.MIR_T_I64, "vm");

    const index = try self.REG("index", m.MIR_T_I64);
    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );
    self.MOV(
        m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_P,
            @offsetOf(o.NativeCtx, "vm"),
            self.state.?.ctx_reg.?,
            index,
            0,
        ),
    );

    // Catch any error to forward them as a buzz error (push payload + return -1)
    // Set it as current jump env
    const try_ctx = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("try_ctx", m.MIR_T_I64),
    );

    try self.buildExternApiCall(
        .bz_setTryCtx,
        try_ctx,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
        },
    );

    const env = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("env", m.MIR_T_I64),
    );

    self.ADD(
        env,
        try_ctx,
        m.MIR_new_uint_op(
            self.ctx,
            @offsetOf(TryCtx, "env"),
        ),
    );

    // setjmp
    const status = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("status", m.MIR_T_I64),
    );
    try self.buildExternApiCall(
        .setjmp,
        status,
        &.{env},
    );

    const fun_label = m.MIR_new_label(self.ctx);

    // If status is 0, go to body, else go to catch clauses
    self.BEQ(
        m.MIR_new_label_op(self.ctx, fun_label),
        status,
        m.MIR_new_uint_op(self.ctx, 0),
    );

    // Unwind TryCtx
    try self.buildExternApiCall(
        .bz_popTryCtx,
        null,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
        },
    );

    // Payload already on stack so juste return -1;
    self.RET(m.MIR_new_int_op(self.ctx, -1));

    self.append(fun_label);

    _ = try self.generateNode(node);

    // Unwind TryCtx
    try self.buildExternApiCall(
        .bz_popTryCtx,
        null,
        &.{
            m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
        },
    );

    // If we reach here, return 0 meaning there was no early return in the hotspot
    self.RET(m.MIR_new_int_op(self.ctx, 0));

    m.MIR_finish_func(self.ctx);

    try self.functions_queue.put(
        self.gc.allocator,
        node,
        .{
            .native = null,
            .native_raw = self.state.?.function.?,
        },
    );

    return m.MIR_new_ref_op(self.ctx, function);
}

fn generateNativeFn(self: *Self, node: Ast.Node.Index, raw_fn: m.MIR_item_t) !m.MIR_item_t {
    const type_defs = self.state.?.ast.nodes.items(.type_def);

    const function_def = type_defs[node].?.resolved_type.?.Function;
    const function_type = function_def.function_type;

    std.debug.assert(function_type != .Extern);

    const nativefn_qualified_name = try self.getQualifiedName(node, false);
    defer self.gc.allocator.free(nativefn_qualified_name);

    // FIXME: I don't get why we need this: a simple constant becomes rubbish as soon as we enter MIR_new_func_arr if we don't
    const ctx_name = try self.gc.allocator.dupeSentinel(u8, "ctx", 0);
    defer self.gc.allocator.free(ctx_name);
    const function = m.MIR_new_func_arr(
        self.ctx,
        @ptrCast(nativefn_qualified_name),
        1,
        &.{m.MIR_T_I64},
        1,
        &.{
            .{
                .type = m.MIR_T_P,
                .name = @ptrCast(ctx_name.ptr),
                .size = undefined,
            },
        },
    );

    const previous = self.state.?.function;
    self.state.?.function = function;
    defer self.state.?.function = previous;

    const ctx_reg = m.MIR_reg(self.ctx, "ctx", function.u.func);
    const index = try self.REG("index", m.MIR_T_I64);
    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    const vm_reg = try self.REG("vm", m.MIR_T_I64);
    self.MOV(
        m.MIR_new_reg_op(self.ctx, vm_reg),
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_P,
            @offsetOf(o.NativeCtx, "vm"),
            ctx_reg,
            index,
            0,
        ),
    );

    const should_try = function_type == .Test or (function_def.error_types != null and function_def.error_types.?.len > 0);
    if (should_try) {
        // Catch any error to forward them as a buzz error (push payload + return -1)
        // Set it as current jump env
        const try_ctx = m.MIR_new_reg_op(
            self.ctx,
            try self.REG("try_ctx", m.MIR_T_I64),
        );

        try self.buildExternApiCall(
            .bz_setTryCtx,
            try_ctx,
            &.{
                m.MIR_new_reg_op(self.ctx, vm_reg),
            },
        );

        const env = m.MIR_new_reg_op(
            self.ctx,
            try self.REG("env", m.MIR_T_I64),
        );

        self.ADD(
            env,
            try_ctx,
            m.MIR_new_uint_op(
                self.ctx,
                @offsetOf(TryCtx, "env"),
            ),
        );

        // setjmp
        const status = m.MIR_new_reg_op(
            self.ctx,
            try self.REG("status", m.MIR_T_I64),
        );
        try self.buildExternApiCall(
            .setjmp,
            status,
            &.{env},
        );

        const fun_label = m.MIR_new_label(self.ctx);

        // If status is 0, go to body, else go to catch clauses
        self.BEQ(
            m.MIR_new_label_op(self.ctx, fun_label),
            status,
            m.MIR_new_uint_op(self.ctx, 0),
        );

        // Unwind TryCtx
        try self.buildExternApiCall(
            .bz_popTryCtx,
            null,
            &.{
                m.MIR_new_reg_op(self.ctx, vm_reg),
            },
        );

        // Payload already on stack so juste return -1;
        self.RET(m.MIR_new_int_op(self.ctx, -1));

        self.append(fun_label);
    }

    // Call the raw function
    const result = m.MIR_new_reg_op(
        self.ctx,
        try self.REG("result", m.MIR_T_I64),
    );
    m.MIR_append_insn(
        self.ctx,
        function,
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.CALL),
            4,
            &.{
                m.MIR_new_ref_op(self.ctx, try ExternApi.RawFn.declare(self)),
                m.MIR_new_ref_op(self.ctx, raw_fn),
                result,
                m.MIR_new_reg_op(self.ctx, ctx_reg),
            },
        ),
    );

    const should_return = function_def.return_type.def_type != .Void;

    // Push its result back into the VM
    if (should_return) {
        try self.buildPush(result);
    } else {
        try self.buildPush(m.MIR_new_uint_op(self.ctx, Value.Void.val));
    }

    if (should_try) {
        // Unwind TryCtx
        try self.buildExternApiCall(
            .bz_popTryCtx,
            null,
            &.{
                m.MIR_new_reg_op(self.ctx, vm_reg),
            },
        );
    }

    self.RET(
        m.MIR_new_int_op(
            self.ctx,
            if (should_return) 1 else 0,
        ),
    );

    m.MIR_finish_func(self.ctx);

    return function;
}

pub fn compileZdefContainer(self: *Self, ast: Ast.Slice, zdef_element: Ast.Zdef.ZdefElement) Error!void {
    var wrapper_name = std.Io.Writer.Allocating.init(self.gc.allocator);
    defer wrapper_name.deinit();

    try wrapper_name.writer.print(
        "zdef_{s}\x00",
        .{
            zdef_element.zdef.name,
        },
    );

    const module = m.MIR_new_module(
        self.ctx,
        @ptrCast(wrapper_name.written().ptr),
    );
    defer m.MIR_finish_module(self.ctx);

    if (BuildOptions.jit_debug) {
        log.debug(
            "Compiling zdef struct getters/setters for `{s}` of type `{s}`\n",
            .{
                zdef_element.zdef.name,
                zdef_element.zdef.type_def.toStringAlloc(self.gc.allocator, true) catch unreachable,
            },
        );
    }

    // FIXME: Not everything applies to a zdef, maybe split the two states?
    self.state = .{
        .ast = ast,
        .module = module,
        .ast_node = undefined,
        .closure = undefined,
    };
    defer self.reset();

    const foreign_def = zdef_element.zdef.type_def.resolved_type.?.ForeignContainer;

    var getters = std.ArrayList(m.MIR_item_t).empty;
    defer getters.deinit(self.gc.allocator);
    var setters = std.ArrayList(m.MIR_item_t).empty;
    defer setters.deinit(self.gc.allocator);

    switch (foreign_def.zig_type) {
        .Struct => {
            for (foreign_def.zig_type.Struct.fields) |field| {
                const container_field = foreign_def.fields.getEntry(field.name).?;

                try getters.append(
                    self.gc.allocator,
                    try self.buildZdefContainerGetter(
                        container_field.value_ptr.*.offset,
                        foreign_def.name.string,
                        field.name,
                        foreign_def.buzz_type.get(field.name).?,
                        field.type,
                    ),
                );

                try setters.append(
                    self.gc.allocator,
                    try self.buildZdefContainerSetter(
                        container_field.value_ptr.*.offset,
                        foreign_def.name.string,
                        field.name,
                        foreign_def.buzz_type.get(field.name).?,
                        field.type,
                    ),
                );
            }
        },

        .Union => {
            for (foreign_def.zig_type.Union.fields) |field| {
                const container_field = foreign_def.fields.getEntry(field.name).?;
                _ = container_field;

                try getters.append(
                    self.gc.allocator,
                    try self.buildZdefUnionGetter(
                        foreign_def.name.string,
                        field.name,
                        foreign_def.buzz_type.get(field.name).?,
                        field.type,
                    ),
                );

                try setters.append(
                    self.gc.allocator,
                    try self.buildZdefUnionSetter(
                        foreign_def.name.string,
                        field.name,
                        foreign_def.buzz_type.get(field.name).?,
                        field.type,
                    ),
                );
            }
        },

        else => unreachable,
    }

    if (BuildOptions.jit_debug) {
        self.outputModule(wrapper_name.written(), module);
    }

    m.MIR_load_module(self.ctx, module);

    try self.loadRequiredExternalApi();

    // Link everything together
    m.MIR_link(self.ctx, m.MIR_set_lazy_gen_interface, null);

    m.MIR_gen_init(self.ctx);
    defer m.MIR_gen_finish(self.ctx);

    // Gen getters/setters
    switch (foreign_def.zig_type) {
        .Struct => {
            for (foreign_def.zig_type.Struct.fields, 0..) |field, idx| {
                const struct_field = foreign_def.fields.getEntry(field.name).?;
                struct_field.value_ptr.*.getter = @ptrCast(@alignCast(m.MIR_gen(
                    self.ctx,
                    getters.items[idx],
                ) orelse unreachable));

                struct_field.value_ptr.*.setter = @ptrCast(@alignCast(m.MIR_gen(
                    self.ctx,
                    setters.items[idx],
                ) orelse unreachable));
            }
        },
        .Union => {
            for (foreign_def.zig_type.Union.fields, 0..) |field, idx| {
                const struct_field = foreign_def.fields.getEntry(field.name).?;
                struct_field.value_ptr.*.getter = @ptrCast(@alignCast(m.MIR_gen(
                    self.ctx,
                    getters.items[idx],
                ) orelse unreachable));

                struct_field.value_ptr.*.setter = @ptrCast(@alignCast(m.MIR_gen(
                    self.ctx,
                    setters.items[idx],
                ) orelse unreachable));
            }
        },
        else => unreachable,
    }
}

fn buildBuzzValueToZigValue(self: *Self, buzz_type: *o.ObjTypeDef, zig_type: ZigType, buzz_value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    switch (zig_type) {
        .Int => {
            if (buzz_type.def_type == .Double) {
                const tmp_float = m.MIR_new_reg_op(
                    self.ctx,
                    try self.REG("tmp_float", m.MIR_T_D),
                );

                // This is a int represented by a buzz double value
                try self.buildValueToDouble(buzz_value, tmp_float);

                // Convert it back to an int
                self.D2I(dest, tmp_float);
            } else {
                try self.buildValueToInteger(buzz_value, dest);
            }
        },
        // TODO: double can't be truncated like ints, we need a D2F instruction
        .Double => {
            if (zig_type.Double.bits == 64) {
                try self.buildValueToDouble(buzz_value, dest);
            } else {
                std.debug.assert(zig_type.Double.bits == 32);
                try self.buildValueToFloat(buzz_value, dest);
            }
        },
        .Bool => self.buildValueToBoolean(buzz_value, dest),
        .Pointer => {
            // Is it a [*:0]const u8
            if (zig_type.Pointer.child.* == .Int and
                zig_type.Pointer.child.Int.bits == 8 and
                zig_type.Pointer.child.Int.signedness == .unsigned)
            {
                try self.buildValueToCString(buzz_value, dest);
            } else if (zig_type.Pointer.child.* == .Struct or zig_type.Pointer.child.* == .Union) {
                try self.buildValueToForeignContainerPtr(buzz_value, dest);
            } else {
                try self.buildValueToUserData(buzz_value, dest);
            }
        },
        .Optional => {
            // Is it a [*:0]const u8
            if (zig_type.Optional.child.Pointer.child.* == .Int and
                zig_type.Optional.child.Pointer.child.Int.bits == 8 and
                zig_type.Optional.child.Pointer.child.Int.signedness == .unsigned)
            {
                try self.buildValueToOptionalCString(buzz_value, dest);
            } else if (zig_type.Optional.child.Pointer.child.* == .Struct) {
                try self.buildValueToOptionalForeignContainerPtr(buzz_value, dest);
            } else {
                try self.buildValueToOptionalUserData(buzz_value, dest);
            }
        },
        else => unreachable,
    }
}

fn buildZigValueToBuzzValue(self: *Self, buzz_type: *o.ObjTypeDef, zig_type: ZigType, zig_value: m.MIR_op_t, dest: m.MIR_op_t) !void {
    switch (zig_type) {
        .Int => {
            if (buzz_type.def_type == .Double) {
                // This is a int represented by a buzz double value
                const tmp_float = m.MIR_new_reg_op(
                    self.ctx,
                    try self.REG("tmp_float", m.MIR_T_D),
                );

                // Convert it back to an int
                if (zig_type.Int.signedness == .signed) {
                    self.I2D(tmp_float, zig_value);
                } else {
                    self.UI2D(tmp_float, zig_value);
                }

                // And to a buzz value
                try self.buildValueFromDouble(tmp_float, dest);
            } else {
                self.buildValueFromInteger(zig_value, dest);
            }
        },
        .Double => {
            if (zig_type.Double.bits == 64) {
                try self.buildValueFromDouble(zig_value, dest);
            } else {
                std.debug.assert(zig_type.Double.bits == 32);
                try self.buildValueFromFloat(zig_value, dest);
            }
        },
        .Bool => self.buildValueFromBoolean(zig_value, dest),
        .Void => self.MOV(dest, m.MIR_new_uint_op(self.ctx, Value.Void.val)),
        .Union, .Struct => unreachable, // FIXME: should call an api function build a ObjForeignContainer
        .Pointer => {
            // Is it a [*:0]const u8
            if (zig_type.Pointer.child.* == .Int and
                zig_type.Pointer.child.Int.bits == 8 and
                zig_type.Pointer.child.Int.signedness == .unsigned)
            {
                try self.buildValueFromCString(zig_value, dest);
            } else if (zig_type.Pointer.child.* == .Struct) {
                try self.buildValueFromForeignContainerPtr(buzz_type, zig_value, dest);
            } else {
                try self.buildValueFromUserData(zig_value, dest);
            }
        },
        .Optional => {
            // Is it a [*:0]const u8
            if (zig_type.Optional.child.Pointer.child.* == .Int and
                zig_type.Optional.child.Pointer.child.Int.bits == 8 and
                zig_type.Optional.child.Pointer.child.Int.signedness == .unsigned)
            {
                try self.buildValueFromOptionalCString(zig_value, dest);
            } else if (zig_type.Optional.child.Pointer.child.* == .Struct) {
                try self.buildValueFromOptionalForeignContainerPtr(buzz_type, zig_value, dest);
            } else {
                try self.buildValueFromOptionalUserData(zig_value, dest);
            }
        },
        else => unreachable,
    }
}

pub fn compileZdef(self: *Self, gc: *GC, buzz_ast: Ast.Slice, zdef: Ast.Zdef.ZdefElement) Error!*o.ObjNative {
    var wrapper_name = std.Io.Writer.Allocating.init(self.gc.allocator);
    defer wrapper_name.deinit();

    try wrapper_name.writer.print("zdef_{s}\x00", .{zdef.zdef.name});

    const dupped_symbol = try self.gc.allocator.dupeSentinel(u8, zdef.zdef.name, 0);
    defer self.gc.allocator.free(dupped_symbol);

    const module = m.MIR_new_module(self.ctx, @ptrCast(wrapper_name.written().ptr));
    defer m.MIR_finish_module(self.ctx);

    if (BuildOptions.jit_debug) {
        log.debug(
            "Compiling zdef wrapper for `{s}` of type `{s}`\n",
            .{
                zdef.zdef.name,
                zdef.zdef.type_def.toStringAlloc(self.gc.allocator, true) catch unreachable,
            },
        );
    }

    // FIXME: Not everything applies to a zdef, maybe split the two states?
    self.state = .{
        .ast = buzz_ast,
        .module = module,
        .ast_node = undefined,
        .closure = undefined,
    };
    defer self.reset();

    // Build wrapper
    const wrapper_item = try self.buildZdefWrapper(zdef);

    _ = m.MIR_new_export(self.ctx, @ptrCast(wrapper_name.written().ptr));

    if (BuildOptions.jit_debug) {
        self.outputModule(zdef.zdef.name, module);
    }

    m.MIR_load_module(self.ctx, module);

    // Load function we're wrapping
    m.MIR_load_external(self.ctx, dupped_symbol, zdef.fn_ptr.?);

    try self.loadRequiredExternalApi();

    // Link everything together
    m.MIR_link(self.ctx, m.MIR_set_lazy_gen_interface, null);

    m.MIR_gen_init(self.ctx);
    defer m.MIR_gen_finish(self.ctx);

    return try gc.allocateObject(
        o.ObjNative{
            .native = m.MIR_gen(self.ctx, wrapper_item) orelse unreachable,
        },
    );
}

fn zigToMIRType(zig_type: ZigType) Error!m.MIR_type_t {
    return switch (zig_type) {
        .Int => if (zig_type.Int.signedness == .signed)
            switch (zig_type.Int.bits) {
                8 => m.MIR_T_I8,
                16 => m.MIR_T_I16,
                32 => m.MIR_T_I32,
                64 => m.MIR_T_I64,
                else => unreachable,
            }
        else switch (zig_type.Int.bits) {
            8 => m.MIR_T_U8,
            16 => m.MIR_T_U16,
            32 => m.MIR_T_U32,
            64 => m.MIR_T_U64,
            else => unreachable,
        },
        .Double => switch (zig_type.Double.bits) {
            32 => m.MIR_T_F,
            64 => m.MIR_T_D,
            else => unreachable,
        },
        .Bool => m.MIR_T_U8,
        // Optional only allowed on pointers so its either 0 or an actual ptr
        .Pointer,
        .Optional,
        => m.MIR_T_I64,
        // See https://github.com/vnmakarov/mir/issues/332 passing struct by values will need some work
        .Struct => error.CantCompile, //m.MIR_T_BLK,
        else => error.CantCompile,
    };
}

fn zigToMIRRegType(zig_type: ZigType) m.MIR_type_t {
    return switch (zig_type) {
        .Int, .Bool, .Pointer => m.MIR_T_I64,
        .Double => switch (zig_type.Double.bits) {
            32 => m.MIR_T_F,
            64 => m.MIR_T_D,
            else => unreachable,
        },
        // See https://github.com/vnmakarov/mir/issues/332 passing struct by values will need some work
        .Struct => unreachable, //m.MIR_T_BLK,
        // Optional are only allowed on pointers
        .Optional => m.MIR_T_I64,
        else => unreachable,
    };
}

fn buildZdefWrapper(self: *Self, zdef_element: Ast.Zdef.ZdefElement) Error!m.MIR_item_t {
    var wrapper_name = std.Io.Writer.Allocating.init(self.gc.allocator);
    defer wrapper_name.deinit();

    try wrapper_name.writer.print("zdef_{s}\x00", .{zdef_element.zdef.name});

    var wrapper_protocol_name = std.Io.Writer.Allocating.init(self.gc.allocator);
    defer wrapper_protocol_name.deinit();

    try wrapper_protocol_name.writer.print("p_zdef_{s}\x00", .{zdef_element.zdef.name});

    const dupped_symbol = try self.gc.allocator.dupeSentinel(u8, zdef_element.zdef.name, 0);
    defer self.gc.allocator.free(dupped_symbol);

    // FIXME: I don't get why we need this: a simple constant becomes rubbish as soon as we enter MIR_new_func_arr if we don't
    const ctx_name = try self.gc.allocator.dupeSentinel(u8, "ctx", 0);
    defer self.gc.allocator.free(ctx_name);
    const function = m.MIR_new_func_arr(
        self.ctx,
        @ptrCast(wrapper_name.written().ptr),
        1,
        &.{m.MIR_T_U64},
        1,
        &.{
            .{
                .type = m.MIR_T_P,
                .name = @ptrCast(ctx_name.ptr),
                .size = undefined,
            },
        },
    );

    self.state.?.function = function;

    // Build ref to ctx arg and vm
    self.state.?.ctx_reg = m.MIR_reg(self.ctx, "ctx", function.u.func);
    self.state.?.vm_reg = m.MIR_new_func_reg(self.ctx, function.u.func, m.MIR_T_I64, "vm");

    const index = try self.REG("index", m.MIR_T_I64);
    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );
    self.MOV(
        m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
        m.MIR_new_mem_op(
            self.ctx,
            m.MIR_T_P,
            @offsetOf(o.NativeCtx, "vm"),
            self.state.?.ctx_reg.?,
            index,
            0,
        ),
    );

    const function_def = zdef_element.zdef.type_def.resolved_type.?.Function;
    const zig_function_def = zdef_element.zdef.zig_type;

    // Get arguments from stack
    var full_args = std.ArrayList(m.MIR_op_t).empty;
    defer full_args.deinit(self.gc.allocator);

    var arg_types = std.ArrayList(m.MIR_var_t).empty;
    defer arg_types.deinit(self.gc.allocator);

    for (zig_function_def.Fn.params) |param| {
        try arg_types.append(
            self.gc.allocator,
            .{
                .type = try zigToMIRType(
                    if (param.type) |param_type|
                        param_type.*
                    else
                        .{ .Void = {} },
                ),
                .name = "param",
                .size = undefined,
            },
        );
    }

    const zig_return_type = if (zig_function_def.Fn.return_type) |return_type|
        return_type.*
    else
        ZigType{ .Void = {} };

    const buzz_return_type = function_def.return_type;

    const return_mir_type = if (zig_return_type != .Void)
        zigToMIRRegType(zig_return_type)
    else
        null;

    const result = if (return_mir_type) |rmt|
        m.MIR_new_reg_op(
            self.ctx,
            try self.REG(
                "result",
                rmt,
            ),
        )
    else
        null;

    const result_value = m.MIR_new_reg_op(
        self.ctx,
        try self.REG(
            "result_value",
            m.MIR_T_I64,
        ),
    );

    // proto
    try full_args.append(
        self.gc.allocator,
        m.MIR_new_ref_op(
            self.ctx,
            m.MIR_new_proto_arr(
                self.ctx,
                @ptrCast(wrapper_protocol_name.written().ptr),
                if (return_mir_type != null) 1 else 0,
                if (return_mir_type) |rmt| &.{rmt} else null,
                arg_types.items.len,
                arg_types.items.ptr,
            ),
        ),
    );
    // import
    try full_args.append(
        self.gc.allocator,
        m.MIR_new_ref_op(
            self.ctx,
            m.MIR_new_import(self.ctx, @ptrCast(dupped_symbol)),
        ),
    );
    if (result) |res| {
        try full_args.append(self.gc.allocator, res);
    }
    // actual args
    var it = function_def.parameters.iterator();
    var idx = function_def.parameters.count();
    var zidx: usize = 0;
    while (it.next() != null) : ({
        idx -= 1;
        zidx += 1;
    }) {
        const param_value = m.MIR_new_reg_op(
            self.ctx,
            try self.REG("param_value", m.MIR_T_I64),
        );
        const param = m.MIR_new_reg_op(
            self.ctx,
            try self.REG("param", zigToMIRRegType(zig_function_def.Fn.params[zidx].type.?.*)),
        );

        try self.buildPeek(@intCast(idx - 1), param_value);

        try self.buildBuzzValueToZigValue(
            function_def.parameters.get(function_def.parameters.keys()[zidx]).?,
            zig_function_def.Fn.params[zidx].type.?.*,
            param_value,
            param,
        );

        try full_args.append(self.gc.allocator, param);
    }

    // Make the call
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.CALL),
            full_args.items.len,
            full_args.items.ptr,
        ),
    );

    // Push result on stack
    if (result) |res| {
        try self.buildZigValueToBuzzValue(
            buzz_return_type,
            zig_return_type,
            res,
            result_value,
        );
        try self.buildPush(result_value);
    }

    // Return -1/0/1
    self.RET(
        m.MIR_new_int_op(
            self.ctx,
            if (function_def.return_type.def_type != .Void)
                1
            else
                0,
        ),
    );

    m.MIR_finish_func(self.ctx);

    return function;
}

fn buildZdefUnionGetter(
    self: *Self,
    union_name: []const u8,
    field_name: []const u8,
    buzz_type: *o.ObjTypeDef,
    zig_type: *const ZigType,
) Error!m.MIR_item_t {
    var getter_name = std.Io.Writer.Allocating.init(self.gc.allocator);
    defer getter_name.deinit();

    try getter_name.writer.print(
        "zdef_union_{s}_{s}_getter\x00",
        .{
            union_name,
            field_name,
        },
    );

    // FIXME: I don't get why we need this: a simple constant becomes rubbish as soon as we enter MIR_new_func_arr if we don't
    const vm_name = try self.gc.allocator.dupeSentinel(u8, "vm", 0);
    defer self.gc.allocator.free(vm_name);
    const data_name = try self.gc.allocator.dupeSentinel(u8, "data", 0);
    defer self.gc.allocator.free(data_name);
    const function = m.MIR_new_func_arr(
        self.ctx,
        @ptrCast(getter_name.written().ptr),
        1,
        &.{m.MIR_T_U64},
        2,
        &.{
            .{
                .type = m.MIR_T_P,
                .name = @ptrCast(vm_name.ptr),
                .size = undefined,
            },
            .{
                .type = m.MIR_T_P,
                .name = @ptrCast(data_name.ptr),
                .size = undefined,
            },
        },
    );

    self.state.?.function = function;
    self.state.?.vm_reg = m.MIR_reg(self.ctx, "vm", function.u.func);

    const result_value = m.MIR_new_reg_op(
        self.ctx,
        try self.REG(
            "result_value",
            m.MIR_T_I64,
        ),
    );

    const data_reg = m.MIR_reg(self.ctx, "data", function.u.func);

    // Getting an union field is essentialy casting it the concrete buzz type
    switch (zig_type.*) {
        .Struct, .Union => {
            try self.buildExternApiCall(
                .bz_newForeignContainerFromSlice,
                result_value,
                &.{
                    m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                    m.MIR_new_uint_op(self.ctx, @intFromPtr(buzz_type)),
                    m.MIR_new_reg_op(self.ctx, data_reg),
                    m.MIR_new_uint_op(self.ctx, zig_type.size()),
                },
            );
        },
        else => {
            const index = try self.REG("index", m.MIR_T_I64);
            self.MOV(
                m.MIR_new_reg_op(self.ctx, index),
                m.MIR_new_uint_op(self.ctx, 0),
            );

            const field_ptr = m.MIR_new_mem_op(
                self.ctx,
                try zigToMIRType(zig_type.*),
                0,
                data_reg,
                index,
                0,
            );

            try self.buildZigValueToBuzzValue(
                buzz_type,
                zig_type.*,
                field_ptr,
                result_value,
            );
        },
    }

    self.RET(result_value);

    m.MIR_finish_func(self.ctx);

    _ = m.MIR_new_export(self.ctx, @ptrCast(getter_name.written().ptr));

    return function;
}

fn buildZdefUnionSetter(
    self: *Self,
    union_name: []const u8,
    field_name: []const u8,
    buzz_type: *o.ObjTypeDef,
    zig_type: *const ZigType,
) Error!m.MIR_item_t {
    var setter_name = std.Io.Writer.Allocating.init(self.gc.allocator);
    defer setter_name.deinit();

    try setter_name.writer.print(
        "zdef_union_{s}_{s}_setter\x00",
        .{
            union_name,
            field_name,
        },
    );

    // FIXME: I don't get why we need this: a simple constant becomes rubbish as soon as we enter MIR_new_func_arr if we don't
    const vm_name = try self.gc.allocator.dupeSentinel(u8, "vm", 0);
    defer self.gc.allocator.free(vm_name);
    const data_name = try self.gc.allocator.dupeSentinel(u8, "data", 0);
    defer self.gc.allocator.free(data_name);
    const new_value_name = try self.gc.allocator.dupeSentinel(u8, "new_value", 0);
    defer self.gc.allocator.free(new_value_name);
    const function = m.MIR_new_func_arr(
        self.ctx,
        @ptrCast(setter_name.written().ptr),
        0,
        null,
        3,
        &.{
            .{
                .type = m.MIR_T_P,
                .name = @ptrCast(vm_name.ptr),
                .size = undefined,
            },
            .{
                .type = m.MIR_T_P,
                .name = @ptrCast(data_name.ptr),
                .size = undefined,
            },
            .{
                .type = m.MIR_T_U64,
                .name = @ptrCast(new_value_name.ptr),
                .size = undefined,
            },
        },
    );

    self.state.?.function = function;
    self.state.?.vm_reg = m.MIR_reg(self.ctx, "vm", function.u.func);

    const data_reg = m.MIR_reg(self.ctx, "data", function.u.func);
    const new_value_reg = m.MIR_new_reg_op(self.ctx, m.MIR_reg(self.ctx, "new_value", function.u.func));
    switch (zig_type.*) {
        .Struct, .Union => {
            const ptr_reg = m.MIR_new_reg_op(self.ctx, try self.REG("ptr_reg", m.MIR_T_I64));
            try self.buildValueToForeignContainerPtr(
                new_value_reg,
                ptr_reg,
            );

            try self.buildExternApiCall(
                .memcpy,
                null,
                &.{
                    m.MIR_new_reg_op(self.ctx, data_reg),
                    m.MIR_new_uint_op(self.ctx, zig_type.size()),
                    ptr_reg,
                    m.MIR_new_uint_op(self.ctx, zig_type.size()),
                },
            );
        },
        else => {
            const index = try self.REG("index", m.MIR_T_I64);
            self.MOV(
                m.MIR_new_reg_op(self.ctx, index),
                m.MIR_new_uint_op(self.ctx, 0),
            );

            const field_ptr = m.MIR_new_mem_op(
                self.ctx,
                try zigToMIRType(zig_type.*),
                0,
                data_reg,
                index,
                0,
            );

            try self.buildBuzzValueToZigValue(
                buzz_type,
                zig_type.*,
                new_value_reg,
                field_ptr,
            );
        },
    }

    m.MIR_finish_func(self.ctx);

    _ = m.MIR_new_export(self.ctx, @ptrCast(setter_name.written().ptr));

    return function;
}

fn buildZdefContainerGetter(
    self: *Self,
    offset: usize,
    struct_name: []const u8,
    field_name: []const u8,
    buzz_type: *o.ObjTypeDef,
    zig_type: *const ZigType,
) Error!m.MIR_item_t {
    var getter_name = std.Io.Writer.Allocating.init(self.gc.allocator);
    defer getter_name.deinit();

    try getter_name.writer.print(
        "zdef_struct_{s}_{s}_getter\x00",
        .{
            struct_name,
            field_name,
        },
    );

    // FIXME: I don't get why we need this: a simple constant becomes rubbish as soon as we enter MIR_new_func_arr if we don't
    const vm_name = try self.gc.allocator.dupeSentinel(u8, "vm", 0);
    defer self.gc.allocator.free(vm_name);
    const data_name = try self.gc.allocator.dupeSentinel(u8, "data", 0);
    defer self.gc.allocator.free(data_name);
    const function = m.MIR_new_func_arr(
        self.ctx,
        @ptrCast(getter_name.written().ptr),
        1,
        &.{m.MIR_T_U64},
        2,
        &.{
            .{
                .type = m.MIR_T_P,
                .name = @ptrCast(vm_name.ptr),
                .size = undefined,
            },
            .{
                .type = m.MIR_T_P,
                .name = @ptrCast(data_name.ptr),
                .size = undefined,
            },
        },
    );

    self.state.?.function = function;
    self.state.?.vm_reg = m.MIR_reg(self.ctx, "vm", function.u.func);

    const data_reg = m.MIR_reg(self.ctx, "data", function.u.func);

    const index = try self.REG("index", m.MIR_T_I64);
    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    const result_value = m.MIR_new_reg_op(
        self.ctx,
        try self.REG(
            "result_value",
            m.MIR_T_I64,
        ),
    );

    switch (zig_type.*) {
        .Struct, .Union => {
            const field_ptr = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("field_ptr", m.MIR_T_I64),
            );
            self.ADD(
                field_ptr,
                m.MIR_new_reg_op(self.ctx, data_reg),
                m.MIR_new_uint_op(self.ctx, offset),
            );

            try self.buildExternApiCall(
                .bz_newForeignContainerFromSlice,
                result_value,
                &.{
                    m.MIR_new_reg_op(self.ctx, self.state.?.vm_reg.?),
                    m.MIR_new_uint_op(self.ctx, @intFromPtr(buzz_type)),
                    field_ptr,
                    m.MIR_new_uint_op(self.ctx, zig_type.size()),
                },
            );
        },
        else => {
            const field_ptr = m.MIR_new_mem_op(
                self.ctx,
                try zigToMIRType(zig_type.*),
                @intCast(offset),
                data_reg,
                index,
                0,
            );

            try self.buildZigValueToBuzzValue(
                buzz_type,
                zig_type.*,
                field_ptr,
                result_value,
            );
        },
    }

    self.RET(result_value);

    m.MIR_finish_func(self.ctx);

    _ = m.MIR_new_export(self.ctx, @ptrCast(getter_name.written().ptr));

    return function;
}

fn buildZdefContainerSetter(
    self: *Self,
    offset: usize,
    struct_name: []const u8,
    field_name: []const u8,
    buzz_type: *o.ObjTypeDef,
    zig_type: *const ZigType,
) Error!m.MIR_item_t {
    var setter_name = std.Io.Writer.Allocating.init(self.gc.allocator);
    defer setter_name.deinit();

    try setter_name.writer.print(
        "zdef_struct_{s}_{s}_setter\x00",
        .{
            struct_name,
            field_name,
        },
    );

    // FIXME: I don't get why we need this: a simple constant becomes rubbish as soon as we enter MIR_new_func_arr if we don't
    const vm_name = try self.gc.allocator.dupeSentinel(u8, "vm", 0);
    defer self.gc.allocator.free(vm_name);
    const data_name = try self.gc.allocator.dupeSentinel(u8, "data", 0);
    defer self.gc.allocator.free(data_name);
    const new_value_name = try self.gc.allocator.dupeSentinel(u8, "new_value", 0);
    defer self.gc.allocator.free(new_value_name);
    const function = m.MIR_new_func_arr(
        self.ctx,
        @ptrCast(setter_name.written().ptr),
        0,
        null,
        3,
        &.{
            .{
                .type = m.MIR_T_P,
                .name = @ptrCast(vm_name.ptr),
                .size = undefined,
            },
            .{
                .type = m.MIR_T_P,
                .name = @ptrCast(data_name.ptr),
                .size = undefined,
            },
            .{
                .type = m.MIR_T_U64,
                .name = @ptrCast(new_value_name.ptr),
                .size = undefined,
            },
        },
    );

    self.state.?.function = function;
    self.state.?.vm_reg = m.MIR_reg(self.ctx, "vm", function.u.func);

    const data_reg = m.MIR_reg(self.ctx, "data", function.u.func);
    const new_value_reg = m.MIR_reg(self.ctx, "new_value", function.u.func);

    const index = try self.REG("index", m.MIR_T_I64);
    self.MOV(
        m.MIR_new_reg_op(self.ctx, index),
        m.MIR_new_uint_op(self.ctx, 0),
    );

    switch (zig_type.*) {
        .Struct, .Union => {
            const ptr_reg = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("ptr_reg", m.MIR_T_I64),
            );
            try self.buildValueToForeignContainerPtr(
                m.MIR_new_reg_op(self.ctx, new_value_reg),
                ptr_reg,
            );

            const field_ptr = m.MIR_new_reg_op(
                self.ctx,
                try self.REG("field_ptr", m.MIR_T_I64),
            );
            self.ADD(
                field_ptr,
                m.MIR_new_reg_op(self.ctx, data_reg),
                m.MIR_new_uint_op(self.ctx, offset),
            );

            try self.buildExternApiCall(
                .memcpy,
                null,
                &.{
                    field_ptr,
                    m.MIR_new_uint_op(self.ctx, zig_type.size()),
                    ptr_reg,
                    m.MIR_new_uint_op(self.ctx, zig_type.size()),
                },
            );
        },
        else => {
            const field_ptr = m.MIR_new_mem_op(
                self.ctx,
                try zigToMIRType(zig_type.*),
                @intCast(offset),
                data_reg,
                index,
                0,
            );

            try self.buildBuzzValueToZigValue(
                buzz_type,
                zig_type.*,
                m.MIR_new_reg_op(self.ctx, new_value_reg),
                field_ptr,
            );
        },
    }

    m.MIR_finish_func(self.ctx);

    _ = m.MIR_new_export(self.ctx, @ptrCast(setter_name.written().ptr));

    return function;
}

// MIR helper functions
inline fn LOAD(self: *Self, ptr: m.MIR_op_t) !m.MIR_op_t {
    const reg = if (ptr.mode == m.MIR_OP_REG)
        ptr.u.reg
    else
        try self.REG("ptr", m.MIR_T_I64);

    if (ptr.mode != m.MIR_OP_REG) {
        self.MOV(
            m.MIR_new_reg_op(self.ctx, reg),
            ptr,
        );
    }

    return m.MIR_new_mem_op(
        self.ctx,
        m.MIR_T_U64,
        0,
        reg,
        0,
        0,
    );
}

inline fn append(self: *Self, inst: m.MIR_insn_t) void {
    m.MIR_append_insn(
        self.ctx,
        self.state.?.function.?,
        inst,
    );
}

inline fn MOV(self: *Self, dest: m.MIR_op_t, value: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.MOV),
            2,
            &.{
                dest,
                value,
            },
        ),
    );
}

inline fn DMOV(self: *Self, dest: m.MIR_op_t, value: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DMOV),
            2,
            &.{
                dest,
                value,
            },
        ),
    );
}

inline fn FMOV(self: *Self, dest: m.MIR_op_t, value: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.FMOV),
            2,
            &.{
                dest,
                value,
            },
        ),
    );
}

inline fn EQ(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.EQ),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn EQS(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.EQS),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn DEQ(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DEQ),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn GT(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.GT),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

/// Emits an unsigned greater-than comparison.
inline fn UGT(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.UGT),
            3,
            &.{ dest, left, right },
        ),
    );
}

inline fn GTS(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.GTS),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn DGT(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DGT),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn LT(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.LT),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

/// Emits an unsigned less-than comparison.
inline fn ULT(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.ULT),
            3,
            &.{ dest, left, right },
        ),
    );
}

inline fn LTS(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.LTS),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn DLT(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DLT),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn GE(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.GE),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

/// Emits an unsigned greater-than-or-equal comparison.
inline fn UGE(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.UGE),
            3,
            &.{ dest, left, right },
        ),
    );
}

inline fn GES(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.GES),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn DGE(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DGE),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn LE(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.LE),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

/// Emits an unsigned less-than-or-equal comparison.
inline fn ULE(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.ULE),
            3,
            &.{ dest, left, right },
        ),
    );
}

inline fn LES(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.LES),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn DLE(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DLE),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn NE(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.NE),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn NES(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.NES),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn DNE(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DNE),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn BEQ(self: *Self, label: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.BEQ),
            3,
            &.{
                label,
                left,
                right,
            },
        ),
    );
}

inline fn BLT(self: *Self, label: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.BLT),
            3,
            &.{
                label,
                left,
                right,
            },
        ),
    );
}

inline fn BGT(self: *Self, label: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.BGT),
            3,
            &.{
                label,
                left,
                right,
            },
        ),
    );
}

inline fn BNE(self: *Self, label: m.MIR_insn_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.BNE),
            3,
            &.{
                m.MIR_new_label_op(self.ctx, label),
                left,
                right,
            },
        ),
    );
}

inline fn JMP(self: *Self, label: m.MIR_insn_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.JMP),
            1,
            &.{
                m.MIR_new_label_op(self.ctx, label),
            },
        ),
    );
}

inline fn ADD(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.ADD),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn DADD(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DADD),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn ADDS(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.ADDS),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn SUB(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.SUB),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn SUBS(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.SUBS),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn DSUB(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DSUB),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn MUL(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.MUL),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn MULS(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.MULS),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn DMUL(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DMUL),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn DIV(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DIV),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn DIVS(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DIVS),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn DDIV(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DDIV),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn MOD(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.MOD),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn MODS(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.MODS),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn AND(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.AND),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn ANDS(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.ANDS),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn OR(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.OR),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn ORS(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.ORS),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn XOR(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.XOR),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn SHL(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.LSH),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn SHR(self: *Self, dest: m.MIR_op_t, left: m.MIR_op_t, right: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.RSH),
            3,
            &.{
                dest,
                left,
                right,
            },
        ),
    );
}

inline fn NOT(self: *Self, dest: m.MIR_op_t, value: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.XOR),
            3,
            &.{
                dest,
                value,
                m.MIR_new_uint_op(self.ctx, std.math.maxInt(u64)),
            },
        ),
    );
}

inline fn NOTS(self: *Self, dest: m.MIR_op_t, value: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.XORS),
            3,
            &.{
                dest,
                value,
                m.MIR_new_uint_op(self.ctx, std.math.maxInt(u64)),
            },
        ),
    );
}

inline fn I2D(self: *Self, dest: m.MIR_op_t, value: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.I2D),
            2,
            &.{
                dest,
                value,
            },
        ),
    );
}

inline fn UI2D(self: *Self, dest: m.MIR_op_t, value: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.UI2D),
            2,
            &.{
                dest,
                value,
            },
        ),
    );
}

inline fn D2I(self: *Self, dest: m.MIR_op_t, value: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.D2I),
            2,
            &.{
                dest,
                value,
            },
        ),
    );
}

inline fn NEG(self: *Self, dest: m.MIR_op_t, value: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.NEG),
            2,
            &.{
                dest,
                value,
            },
        ),
    );
}

inline fn DNEG(self: *Self, dest: m.MIR_op_t, value: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.DNEG),
            2,
            &.{
                dest,
                value,
            },
        ),
    );
}

inline fn RET(self: *Self, return_value: m.MIR_op_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.RET),
            1,
            &.{
                return_value,
            },
        ),
    );
}

inline fn ALLOCA(self: *Self, reg: m.MIR_reg_t, size: usize) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.ALLOCA),
            2,
            &.{
                m.MIR_new_reg_op(self.ctx, reg),
                m.MIR_new_uint_op(self.ctx, size),
            },
        ),
    );
}

inline fn BSTART(self: *Self, into: m.MIR_reg_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.BSTART),
            1,
            &.{
                m.MIR_new_reg_op(self.ctx, into),
            },
        ),
    );
}

inline fn BEND(self: *Self, from: m.MIR_reg_t) void {
    self.append(
        m.MIR_new_insn_arr(
            self.ctx,
            @backingInt(m.MIR_Instruction.BEND),
            1,
            &.{
                m.MIR_new_reg_op(self.ctx, from),
            },
        ),
    );
}

fn REG(self: *Self, name: [*:0]const u8, reg_type: m.MIR_type_t) !m.MIR_reg_t {
    var actual_name = std.Io.Writer.Allocating.init(self.gc.allocator);
    defer actual_name.deinit();

    const count = self.state.?.registers.get(name) orelse 0;
    if (count > 0) {
        try actual_name.writer.print("{s}{d}\u{0}", .{ name, count + 1 });
    } else {
        try actual_name.writer.print("{s}\u{0}", .{name});
    }

    const reg = m.MIR_new_func_reg(
        self.ctx,
        self.state.?.function.?.u.func,
        reg_type,
        @ptrCast(actual_name.written().ptr),
    );

    try self.state.?.registers.put(
        self.gc.allocator,
        name,
        count + 1,
    );

    return reg;
}

fn outputModule(self: *Self, name: []const u8, module: m.MIR_module_t) void {
    std.Io.Dir.cwd().access(self.process.io, "./dist/gen", .{ .read = true }) catch {
        std.Io.Dir.cwd().createDirPath(self.process.io, "./dist/gen") catch
            @panic("Could not create debug path to output MIR modules");
    };

    // Output MIR code to .mir file
    var debug_path = std.Io.Writer.Allocating.init(self.gc.allocator);
    defer debug_path.deinit();

    debug_path.writer.print(
        "./dist/gen/{s}.mod.mir\x00",
        .{
            name,
        },
    ) catch @panic("Out of memory");

    const debug_file = std.c.fopen(
        @ptrCast(debug_path.written().ptr),
        "w",
    ).?;
    defer _ = std.c.fclose(debug_file);

    m.MIR_output_module(
        self.ctx,
        debug_file,
        module,
    );
}

pub fn fmod(lhs: Double, rhs: Double) callconv(.c) Value {
    return .fromDouble(@mod(lhs, rhs));
}

/// Reports a JIT division-by-zero error before terminating the process.
pub fn throwDivisionByZero(vm: *VM) callconv(.c) noreturn {
    vm.reportRuntimeErrorWithCurrentStack("Division by zero.");
    std.process.exit(1);
}

pub fn throwUnwrapError(vm: *VM) callconv(.c) void {
    api.bz_throw(
        vm,
        (vm.gc.copyString("Force unwrapped optional is null") catch {
            vm.panic("Out of memory");
            unreachable;
        }).toValue(),
    );
}

pub fn throwCastError(vm: *VM, type_def_value: Value) callconv(.c) void {
    const type_def = o.ObjTypeDef.cast(type_def_value.obj()) orelse {
        vm.panic("Invalid cast target");
        unreachable;
    };
    const type_def_str = type_def.toStringAlloc(vm.gc.allocator, false) catch {
        vm.panic("Out of memory");
        unreachable;
    };
    defer vm.gc.allocator.free(type_def_str);

    const message = std.fmt.allocPrint(
        vm.gc.allocator,
        "Cast to `{s}` failed",
        .{type_def_str},
    ) catch {
        vm.panic("Out of memory");
        unreachable;
    };
    defer vm.gc.allocator.free(message);

    api.bz_throw(
        vm,
        (vm.gc.copyString(message) catch {
            vm.panic("Out of memory");
            unreachable;
        }).toValue(),
    );
}
