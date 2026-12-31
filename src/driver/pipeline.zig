//! The compilation pipeline: lex, parse, analyze, lower, build, and (for
//! `doxa run`) execute.

const std = @import("std");
const constants = @import("../common/constants.zig");
const MemoryManager = @import("../utils/memory.zig").MemoryManager;
const reporting = @import("../utils/reporting.zig");
const Reporter = reporting.Reporter;
const Profiler = @import("../utils/profiler.zig").Profiler;
const LexicalAnalyzer = @import("../analysis/lexical.zig").LexicalAnalyzer;
const SemanticAnalyzer = @import("../analysis/semantic/semantic.zig").SemanticAnalyzer;
const Parser = @import("../parser/parser.zig").Parser;
const ast = @import("../ast/ast.zig");
const Token = @import("../types/token.zig").Token;
const ModuleLoader = @import("../module/loader.zig").ModuleLoader;
const module_graph = @import("../module/graph.zig");
const install = @import("../install.zig");
const options_mod = @import("../cli/options.zig");
const Options = options_mod.Options;
const TargetTriple = @import("../build/target.zig").TargetTriple;
const build_paths = @import("../build/paths.zig");
const build_context = @import("../build/context.zig");
const build_native = @import("../build/native.zig");
const lower = @import("lower.zig");
const diagnostics = @import("diagnostics.zig");
const execute = @import("execute.zig");

pub const Pipeline = struct {
    io: std.Io,
    environ_map: *const std.process.Environ.Map,
    allocator: std.mem.Allocator,
    options: *const Options,
    script_path: []const u8,
    memory_manager: *MemoryManager,
    reporter: *Reporter,
    profiler: *Profiler,
    source: []const u8,

    pub fn run(self: *Pipeline) !void {
        const io = self.io;
        const allocator = self.allocator;
        const options = self.options;
        const memory_manager = self.memory_manager;
        const reporter = self.reporter;
        const profiler = self.profiler;
        const script_path = self.script_path;
        const source = self.source;

        try checkDirectories(io, allocator, options.build.include_dirs.items);

        profiler.begin("compile");

        profiler.begin("lex");
        const lexed_tokens = lexicalAnalysis(io, memory_manager, source, script_path, reporter) catch |err| {
            if (!reporter.hasCompileErrors()) {
                diagnostics.reportPhaseFailure(reporter, "lexer", err);
            }
            diagnostics.exitIfCompileErrors(reporter);
            return err;
        };
        defer lexed_tokens.deinit();
        if (options.reporter_options.debug_lexer) {
            for (lexed_tokens.items) |token| {
                std.debug.print("{t} {s}\n", .{ token.type, token.lexeme });
            }
        }
        profiler.end();

        profiler.begin("parse");
        var graph_store = buildModuleGraph(io, allocator, options, script_path) catch |err| {
            if (!reporter.hasCompileErrors()) {
                diagnostics.reportPhaseFailure(reporter, "resolve", err);
            }
            diagnostics.exitIfCompileErrors(reporter);
            return err;
        };
        defer graph_store.deinit();
        graph_store.profiler = profiler;

        var parser = Parser.init(io, memory_manager.getAnalysisAllocator(), lexed_tokens.items, script_path, try reporter.ensureFileUri(io, script_path), reporter);
        const parsed_statements = parser.execute() catch |err| {
            if (!reporter.hasCompileErrors()) {
                parser.reportParseError(err);
            }
            diagnostics.exitIfCompileErrors(reporter);
            return err;
        };

        // The entry file is record 0, registered before any import resolves, so
        // a module that imports it reaches this parse instead of a second one.
        var loader = ModuleLoader.init(io, memory_manager.getAnalysisAllocator(), reporter, &graph_store);
        const entry_record = loader.registerEntry(script_path, source, parsed_statements) catch |err| {
            if (!reporter.hasCompileErrors()) {
                diagnostics.reportPhaseFailure(reporter, "resolve", err);
            }
            diagnostics.exitIfCompileErrors(reporter);
            return err;
        };
        profiler.end();
        diagnostics.exitIfCompileErrors(reporter);

        if (options.reporter_options.debug_parser) {
            var ast_dump = std.Io.Writer.Allocating.init(memory_manager.getAnalysisAllocator());
            defer ast_dump.deinit();
            ast.dumpStatements(&ast_dump.writer, parsed_statements) catch {};
            reporter.report(.Debug, .Hint, null, "AST", "{s}", .{ast_dump.written()});
        }

        profiler.begin("semantic");
        var semantic_analyzer = SemanticAnalyzer.init(memory_manager.getAnalysisAllocator(), reporter, memory_manager, &loader, entry_record.id, parser.entry_point_name);
        defer semantic_analyzer.deinit();
        semantic_analyzer.analyzeProgram() catch |err| {
            if (!reporter.hasCompileErrors()) {
                diagnostics.reportPhaseFailure(reporter, "semantic", err);
            }
            diagnostics.exitIfCompileErrors(reporter);
            return err;
        };
        profiler.end();
        diagnostics.exitIfCompileErrors(reporter);

        if (options.reporter_options.debug_memory) {
            memory_manager.dumpState(reporter);
        }

        profiler.begin("hir");

        const module = lower.lowerProgram(memory_manager, &semantic_analyzer, reporter, profiler) catch |err| {
            if (!reporter.hasCompileErrors()) {
                diagnostics.reportPhaseFailure(reporter, "hir", err);
            }
            diagnostics.exitIfCompileErrors(reporter);
            return err;
        };
        diagnostics.exitIfCompileErrors(reporter);
        profiler.end();

        profiler.begin("native");
        // The command line's target was checked when it was parsed.
        var target = try TargetTriple.resolve(allocator, options.build.target_arch, options.build.target_os, options.build.target_abi);
        defer target.deinit(allocator);
        const exe_path = try build_paths.nativeOutputPath(allocator, options.build.mode, options.build.output_path, options.build.cache_dir.?, script_path, target.isWindows());
        defer allocator.free(exe_path);

        var backend = try build_context.Build.init(io, allocator, memory_manager, &options.build, reporter, profiler, self.environ_map, exe_path, target);
        defer backend.deinit();
        try build_native.compile(&backend, &semantic_analyzer, &module);
        profiler.end();

        profiler.end();

        if (options.build.mode == .run) {
            profiler.begin("execute");
            const code = try execute.runExecutable(io, allocator, self.environ_map, exe_path, script_path, options.program_args, &backend.outputs, backend.has_project_zig and !options.build.instrument.memcheck);
            profiler.end();

            if (options.reporter_options.debug_memory) {
                memory_manager.dumpState(reporter);
            }
            try execute.finishProfile(profiler, options.profile_out);
            if (code != 0) std.process.exit(code);
            return;
        }

        try execute.finishProfile(profiler, options.profile_out);
    }
};

fn lexicalAnalysis(io: std.Io, memory_manager: *MemoryManager, source: []const u8, path: []const u8, reporter: *Reporter) !std.array_list.Managed(Token) {
    var lexer = try LexicalAnalyzer.init(io, memory_manager.getAnalysisAllocator(), source, path, reporter);
    try lexer.initKeywords();
    const tokens = try lexer.lexTokens();
    return tokens;
}

/// The directories a compile reads its modules from, checked before any work:
/// a missing one is the user's to fix, not a failure of a phase.
fn checkDirectories(io: std.Io, allocator: std.mem.Allocator, include_dirs: []const []const u8) !void {
    if (try install.missingPart(io, allocator)) |path| {
        defer allocator.free(path);
        std.debug.print("Error: this doxa install is incomplete: '{s}' is missing. Keep `bin` and `lib` together when moving it.\n", .{path});
        std.process.exit(constants.EXIT_CODE_USAGE);
    }
    for (include_dirs) |path| {
        var dir = std.Io.Dir.cwd().openDir(io, path, .{}) catch {
            std.debug.print("Error: --include={s} is not a directory that can be read\n", .{path});
            std.process.exit(constants.EXIT_CODE_USAGE);
        };
        dir.close(io);
    }
}

/// The installed standard library and `--include=` directories become the
/// graph's roots alongside the entry file's own directory.
fn buildModuleGraph(io: std.Io, allocator: std.mem.Allocator, options: *const Options, script_path: []const u8) !module_graph.ModuleGraph {
    const std_dir = try install.stdDir(io, allocator);
    defer allocator.free(std_dir);
    return module_graph.ModuleGraph.initForEntry(io, allocator, script_path, std_dir, options.build.include_dirs.items);
}
