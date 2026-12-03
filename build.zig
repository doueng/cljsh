const std = @import("std");

/// Builds cljsh as a single static native aarch64 binary (`build/cljsh`) by
/// embedding fastbb's runtime (`../fastbb/runtime/main.zig`), adding direct
/// Zig natives (`cljsh.native`), embedding every `src/cljsh/*.clj` namespace,
/// and appending a pre-booted core image so startup takes ~1 ms.
pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{ .default_target = .{ .abi = .musl, .cpu_model = .native } });
    const optimize = b.standardOptimizeOption(.{ .preferred_optimize_mode = .ReleaseSafe });
    const home = b.graph.env_map.get("HOME") orelse "/";
    const fastbb_dir = b.option([]const u8, "fastbb", "path to fastbb repo") orelse "../fastbb";
    const pcre2_dir = b.option([]const u8, "pcre2", "unpacked pcre2 source directory") orelse
        b.pathJoin(&.{ home, ".cache/fastbb/src/pcre2-10.47" });
    const sqlite_dir = b.option([]const u8, "sqlite", "unpacked sqlite-autoconf source directory") orelse
        b.pathJoin(&.{ home, ".cache/fastbb/src/sqlite-autoconf-3530400" });
    const zlib_dir = b.option([]const u8, "zlib", "unpacked zlib source directory") orelse
        b.pathJoin(&.{ home, ".cache/fastbb/src/zlib-1.3.1" });
    const strip = b.option(bool, "strip", "strip debug info (default false)");

    const fastbb_mod = b.createModule(.{
        .root_source_file = .{ .cwd_relative = b.pathJoin(&.{ fastbb_dir, "runtime/main.zig" }) },
        .target = target,
        .optimize = optimize,
        .link_libc = true,
        .stack_protector = false,
        .strip = strip,
    });
    addPcre2(b, fastbb_mod, pcre2_dir);
    addSqlite(b, fastbb_mod, sqlite_dir);
    addZlib(b, fastbb_mod, zlib_dir);

    // Expose src/cljsh as an import root for @embedFile in native/main.zig.
    const cljsh_src_mod = b.createModule(.{
        .root_source_file = b.path("src/embedded.zig"),
        .target = target,
        .optimize = optimize,
    });

    const root_mod = b.createModule(.{
        .root_source_file = b.path("native/main.zig"),
        .target = target,
        .optimize = optimize,
        .link_libc = true,
        .stack_protector = false,
        .strip = strip,
        .imports = &.{
            .{ .name = "fastbb", .module = fastbb_mod },
            .{ .name = "embedded", .module = cljsh_src_mod },
        },
    });

    const exe = b.addExecutable(.{
        .name = "cljsh",
        .root_module = root_mod,
        .linkage = .static,
    });

    if (b.option(bool, "image", "append pre-booted cljsh core image (default true)") orelse true) {
        const dump = b.addRunArtifact(exe);
        dump.addArg("--dump-image");
        const img = dump.addOutputFileArg("cljsh.img");
        const join = b.addSystemCommand(&.{ "sh", "-c", "cp \"$1\" \"$3\" && chmod u+w \"$3\" && truncate -s %65536 \"$3\" && cat \"$2\" >> \"$3\"", "_" });
        join.addArtifactArg(exe);
        join.addFileArg(img);
        const out = join.addOutputFileArg("cljsh");
        const install = b.addInstallFileWithDir(out, .prefix, "cljsh");
        b.getInstallStep().dependOn(&install.step);
    } else {
        const install = b.addInstallArtifact(exe, .{ .dest_dir = .{ .override = .prefix } });
        b.getInstallStep().dependOn(&install.step);
    }
}

const pcre2_sources = [_][]const u8{
    "pcre2_auto_possess.c", "pcre2_chkdint.c",      "pcre2_compile.c",     "pcre2_compile_cgroup.c",
    "pcre2_compile_class.c", "pcre2_config.c",       "pcre2_context.c",     "pcre2_extuni.c",
    "pcre2_find_bracket.c",  "pcre2_jit_compile.c",  "pcre2_maketables.c",  "pcre2_match.c",
    "pcre2_match_data.c",    "pcre2_match_next.c",   "pcre2_newline.c",     "pcre2_ord2utf.c",
    "pcre2_pattern_info.c",  "pcre2_script_run.c",   "pcre2_string_utils.c", "pcre2_study.c",
    "pcre2_substring.c",     "pcre2_tables.c",       "pcre2_ucd.c",         "pcre2_valid_utf.c",
    "pcre2_xclass.c",        "pcre2_error.c",
};

fn addSqlite(b: *std.Build, mod: *std.Build.Module, dir: []const u8) void {
    mod.addIncludePath(.{ .cwd_relative = dir });
    const flags = [_][]const u8{
        "-DSQLITE_THREADSAFE=0",              "-DSQLITE_OMIT_LOAD_EXTENSION",
        "-DSQLITE_DEFAULT_MEMSTATUS=0",       "-DSQLITE_DQS=0",
        "-DSQLITE_SECURE_DELETE",             "-DSQLITE_ENABLE_FTS3",
        "-DSQLITE_ENABLE_FTS3_PARENTHESIS",   "-DSQLITE_ENABLE_FTS4",
        "-DSQLITE_ENABLE_FTS5",               "-DSQLITE_ENABLE_RTREE",
        "-DSQLITE_ENABLE_MATH_FUNCTIONS",     "-DSQLITE_ENABLE_COLUMN_METADATA",
        "-DSQLITE_ENABLE_DBSTAT_VTAB",        "-DSQLITE_ENABLE_PERCENTILE",
        "-DSQLITE_ENABLE_UNLOCK_NOTIFY",      "-DSQLITE_TEMP_STORE=1",
        "-fno-sanitize=undefined",
    };
    mod.addCSourceFile(.{ .file = .{ .cwd_relative = b.pathJoin(&.{ dir, "sqlite3.c" }) }, .flags = &flags });
}

const zlib_sources = [_][]const u8{ "adler32.c", "crc32.c", "deflate.c", "trees.c", "zutil.c" };

fn addZlib(b: *std.Build, mod: *std.Build.Module, dir: []const u8) void {
    _ = b;
    mod.addIncludePath(.{ .cwd_relative = dir });
    const flags = [_][]const u8{ "-DHAVE_UNISTD_H", "-fno-sanitize=undefined" };
    mod.addCSourceFiles(.{ .root = .{ .cwd_relative = dir }, .files = &zlib_sources, .flags = &flags });
}

fn addPcre2(b: *std.Build, mod: *std.Build.Module, dir: []const u8) void {
    const src = b.pathJoin(&.{ dir, "src" });
    const gen = b.addWriteFiles();
    _ = gen.addCopyFile(.{ .cwd_relative = b.pathJoin(&.{ src, "config.h.generic" }) }, "config.h");
    _ = gen.addCopyFile(.{ .cwd_relative = b.pathJoin(&.{ src, "pcre2.h.generic" }) }, "pcre2.h");
    const tables = gen.addCopyFile(.{ .cwd_relative = b.pathJoin(&.{ src, "pcre2_chartables.c.dist" }) }, "pcre2_chartables.c");
    mod.addIncludePath(gen.getDirectory());
    mod.addIncludePath(.{ .cwd_relative = src });
    const flags = [_][]const u8{
        "-DHAVE_CONFIG_H",        "-DPCRE2_CODE_UNIT_WIDTH=8", "-DSUPPORT_UNICODE",
        "-DSUPPORT_JIT",          "-DPCRE2_STATIC",            "-DHAVE_MEMMOVE",
        "-fno-sanitize=undefined",
    };
    mod.addCSourceFiles(.{ .root = .{ .cwd_relative = src }, .files = &pcre2_sources, .flags = &flags });
    mod.addCSourceFile(.{ .file = tables, .flags = &flags });
}
