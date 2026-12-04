//! Native static binary entry point for cljsh embedded directly in fastbb.
//!
//! Pre-loads all core cljsh namespaces into the appended core image at build
//! time (--dump-image) and exposes direct Zig natives in `cljsh.native` for
//! /proc process inspection, terminal size ioctl, and embedded keymap.edn.
const std = @import("std");
const posix = std.posix;
const fbb = @import("fastbb");
const embedded = @import("embedded");
const api = fbb.api;
const Value = api.value.Value;
const E = api.err.Error;

// ---------------------------------------------------------------- native functions

fn keymapEdnF(args: []Value) E!Value {
    if (args.len != 0) return api.err.throwf(.ArityException, "Wrong number of args ({d}) passed to: cljsh.native/keymap-edn", .{args.len});
    return api.str.fromBytes(embedded.keymap_edn);
}

fn termSizeF(args: []Value) E!Value {
    if (args.len != 0) return api.err.throwf(.ArityException, "Wrong number of args ({d}) passed to: cljsh.native/term-size", .{args.len});
    const fds = [_]posix.fd_t{ 0, 1, 2 };
    for (fds) |fd| {
        var ws: posix.winsize = .{ .row = 0, .col = 0, .xpixel = 0, .ypixel = 0 };
        const rc = std.os.linux.ioctl(fd, std.os.linux.T.IOCGWINSZ, @intFromPtr(&ws));
        if (rc == 0 and ws.col > 0) {
            return api.coll.vectorFrom(&.{ Value.makeFix(ws.col), Value.makeFix(ws.row) });
        }
    }
    return api.coll.vectorFrom(&.{ Value.makeFix(0), Value.makeFix(0) });
}

fn readProcFile(path: []const u8, buf: []u8) ?[]const u8 {
    const fd = posix.open(path, .{ .ACCMODE = .RDONLY, .CLOEXEC = true }, 0) catch return null;
    defer posix.close(fd);
    var total: usize = 0;
    while (total < buf.len) {
        const n = posix.read(fd, buf[total..]) catch return null;
        if (n == 0) break;
        total += n;
    }
    return buf[0..total];
}

/// (cljsh.native/proc-info pid-str) -> ShapeMap {:pid :ppid :name :state :uid :cpu-s :mem :threads :command} or nil
fn procInfoF(args: []Value) E!Value {
    if (args.len != 1) return api.err.throwf(.ArityException, "Wrong number of args ({d}) passed to: cljsh.native/proc-info", .{args.len});
    if (!args[0].is(.string)) return .nil;
    const pid_s = api.str.bytesOf(args[0]);
    const pid = std.fmt.parseInt(i64, pid_s, 10) catch return .nil;

    var path_buf: [64]u8 = undefined;
    var stat_buf: [2048]u8 = undefined;
    const stat_path = std.fmt.bufPrint(&path_buf, "/proc/{s}/stat", .{pid_s}) catch return .nil;
    const stat_txt = readProcFile(stat_path, &stat_buf) orelse return .nil;

    const l = std.mem.indexOfScalar(u8, stat_txt, '(') orelse return .nil;
    const r = std.mem.lastIndexOfScalar(u8, stat_txt, ')') orelse return .nil;
    if (r <= l or r + 2 >= stat_txt.len) return .nil;
    const comm = stat_txt[l + 1 .. r];
    const rest = stat_txt[r + 2 ..];

    var fields: [24][]const u8 = undefined;
    var nf: usize = 0;
    var it = std.mem.splitScalar(u8, rest, ' ');
    while (it.next()) |tok| {
        if (nf < fields.len) {
            fields[nf] = tok;
            nf += 1;
        }
    }
    if (nf < 18) return .nil;

    const st_ch = if (fields[0].len > 0) fields[0][0] else '?';
    const state_kw = try api.ns.kw(switch (st_ch) {
        'R' => "running",
        'S' => "sleeping",
        'D' => "disk",
        'Z' => "zombie",
        'T' => "stopped",
        't' => "traced",
        'I' => "idle",
        else => fields[0],
    });
    const ppid = std.fmt.parseInt(i64, fields[1], 10) catch 0;
    const utime = std.fmt.parseInt(i64, fields[11], 10) catch 0;
    const stime = std.fmt.parseInt(i64, fields[12], 10) catch 0;
    const threads = std.fmt.parseInt(i64, fields[17], 10) catch 1;

    // Parse Uid and VmRSS from /proc/<pid>/status
    var status_buf: [4096]u8 = undefined;
    const status_path = std.fmt.bufPrint(&path_buf, "/proc/{s}/status", .{pid_s}) catch return .nil;
    const status_txt = readProcFile(status_path, &status_buf) orelse "";
    var uid_str: []const u8 = "0";
    var rss_kb: i64 = 0;
    var sit = std.mem.splitScalar(u8, status_txt, '\n');
    while (sit.next()) |line| {
        if (std.mem.startsWith(u8, line, "Uid:")) {
            var lit = std.mem.tokenizeAny(u8, line[4..], " \t");
            if (lit.next()) |u| uid_str = u;
        } else if (std.mem.startsWith(u8, line, "VmRSS:")) {
            var lit = std.mem.tokenizeAny(u8, line[6..], " \t");
            if (lit.next()) |kb| rss_kb = std.fmt.parseInt(i64, kb, 10) catch 0;
        }
    }

    // Read /proc/<pid>/cmdline
    var cmd_buf: [4096]u8 = undefined;
    const cmd_path = std.fmt.bufPrint(&path_buf, "/proc/{s}/cmdline", .{pid_s}) catch return .nil;
    const cmd_raw = readProcFile(cmd_path, &cmd_buf) orelse "";
    var cmd_clean: [4096]u8 = undefined;
    var cmd_len: usize = 0;
    for (cmd_raw) |b| {
        if (cmd_len >= cmd_clean.len) break;
        cmd_clean[cmd_len] = if (b == 0) ' ' else b;
        cmd_len += 1;
    }
    const trimmed_cmd = std.mem.trim(u8, cmd_clean[0..cmd_len], " \t\r\n");
    var bracket_buf: [256]u8 = undefined;
    const final_cmd = if (trimmed_cmd.len > 0)
        trimmed_cmd
    else
        std.fmt.bufPrint(&bracket_buf, "[{s}]", .{comm}) catch comm;

    const cpu_d = try api.heap.alloc(api.value.Double, 0);
    cpu_d.v = @as(f64, @floatFromInt(utime + stime)) / 100.0;

    return api.coll.mapFromKvs(&.{
        try api.ns.kw("pid"),     Value.makeFix(pid),
        try api.ns.kw("ppid"),    Value.makeFix(ppid),
        try api.ns.kw("name"),    try api.str.fromBytes(comm),
        try api.ns.kw("state"),   state_kw,
        try api.ns.kw("uid"),     try api.str.fromBytes(uid_str),
        try api.ns.kw("cpu-s"),   Value.fromObj(cpu_d),
        try api.ns.kw("mem"),     Value.makeFix(rss_kb * 1024),
        try api.ns.kw("threads"), Value.makeFix(threads),
        try api.ns.kw("command"), try api.str.fromBytes(final_cmd),
    }, false);
}

// ---------------------------------------------------------------- Embed hooks

const cljsh_libs = blk: {
    var out: [embedded.libs.len]fbb.Lib = undefined;
    for (embedded.libs, 0..) |l, i| {
        out[i] = .{ .name = l.name, .src = l.src };
    }
    break :blk out;
};

/// Hot startup namespaces pre-loaded into the static core image for ~1 ms
/// prompt and `-c` startup; all other cljsh namespaces stay embedded in
/// cljsh_libs (zero disk I/O) and load from memory on first use.
const preload_nss = [_][]const u8{
    "cljsh.state",
    "cljsh.width",
    "cljsh.term",
    "cljsh.screen",
    "cljsh.parse",
    "cljsh.prompt",
    "cljsh.editor",
    "cljsh.api",
    "cljsh.repl",
    "cljsh.main",
};

fn cljshInit() anyerror!void {
    const native_ns = try api.ns.findOrCreateNs(try api.ns.intern(null, "cljsh.native"));
    _ = try api.ns.defNative(native_ns, "keymap-edn", try api.builtins.makeNative("cljsh.native/keymap-edn", keymapEdnF));
    _ = try api.ns.defNative(native_ns, "term-size", try api.builtins.makeNative("cljsh.native/term-size", termSizeF));
    _ = try api.ns.defNative(native_ns, "proc-info", try api.builtins.makeNative("cljsh.native/proc-info", procInfoF));
    for (preload_nss) |name| {
        const n = api.ns.findNs(try api.ns.intern(null, name)) orelse continue;
        try api.rt.ensureLoaded(n);
    }
}

fn cljshMain(args: []const [:0]const u8) anyerror!void {
    const main_ns = api.ns.findNs(try api.ns.intern(null, "cljsh.main")) orelse return error.MissingMain;
    try api.rt.ensureLoaded(main_ns);
    const v = api.ns.data(main_ns).mappings.get(try api.ns.intern(null, "-main")) orelse return error.MissingMain;
    const f = try api.eval.deref(v.as(api.value.Var));
    var stack_vals: [128]Value = undefined;
    const vals: []Value = if (args.len <= stack_vals.len)
        stack_vals[0..args.len]
    else
        try std.heap.page_allocator.alloc(Value, args.len);
    defer if (args.len > stack_vals.len) std.heap.page_allocator.free(vals);
    for (args, 0..) |a, i| vals[i] = try api.str.fromBytes(a);
    _ = try api.eval.call(f, vals);
}

pub fn main() !void {
    fbb.embed = .{
        .init = cljshInit,
        .main = cljshMain,
        .libs = &cljsh_libs,
    };
    return fbb.main();
}
