require "file_utils"
require "json"
require "option_parser"
require "random/secure"
require "uri"

require "./ast"

record ExternalRepository, name : String, url : String, revision : String do
  include JSON::Serializable
end

record ExternalDiagnostic, repo : String, path : String, kind : String,
  start : Tuple(Int32, Int32), stop : Tuple(Int32, Int32) do
  include JSON::Serializable

  def location
    "#{repo}/#{path}:#{start[0] + 1}:#{start[1] + 1}"
  end
end

record ExternalResult, repo : String, revision : String, files : Int32,
  excluded : Array(String), rejected_by_both : Array(String), elapsed_seconds : Float64, diagnostics : Array(ExternalDiagnostic),
  ast_compared : Int32, ast_mismatches : Array(ExternalAstMismatch) do
  include JSON::Serializable
end

class ExternalAuditError < Exception
end

class ExternalAudit
  ROOT         = File.expand_path("../..", __DIR__)
  MANIFEST     = File.join(__DIR__, "repos.json")
  BASELINE     = File.join(__DIR__, "expected_failures.json")
  AST_BASELINE = File.join(__DIR__, "expected_ast_failures.json")
  DEFAULT_DIR  = File.join(__DIR__, ".cache")

  # The CST includes missing anonymous tokens that the default S-expression
  # output omits. The JSON batch output identifies which files need this pass.
  CST_DIAGNOSTIC = /^\s*(\d+):(\d+)\s*-\s*(\d+):(\d+)\s+(?:\w+: )?(•ERROR|MISSING: .+?)(?:[ \t]+`.*`)?\s*$/

  FIRST_DIAGNOSTIC = /\((ERROR|MISSING .+?) \[(\d+), (\d+)\] - \[(\d+), (\d+)\]\)\s*$/

  def initialize(@tree_sitter : String, @cache : String, @offline : Bool)
    id = "#{Time.utc.to_s("%Y%m%dT%H%M%SZ")}-#{Random::Secure.hex(4)}"
    @report_dir = File.join(@cache, "runs", id)
    FileUtils.mkdir_p(@report_dir)
    @config = File.join(@report_dir, "tree-sitter-config.json")
    File.write(@config, %({"parser-directories":[]}))
    @parser_cache = File.join(@cache, "parser", id)
  end

  def run(repositories : Array(ExternalRepository), update : Bool)
    version = checked_output(@tree_sitter, ["--version"]).strip
    revision = checked_output("git", ["rev-parse", "HEAD"]).strip
    dirty = !checked_output("git", ["status", "--porcelain", "--", "grammar.js", "src"]).empty?
    results = File.open(File.join(@report_dir, "ast-differences.jsonl"), "w") do |output|
      comparison = ExternalAstComparison.new(output)
      repositories.map { |repo| check_repository(repo, comparison) }
    end
    diagnostics = results.flat_map(&.diagnostics)
    names = repositories.map(&.name).to_set
    expected = Array(ExternalDiagnostic).from_json(File.read(BASELINE)).select { |item| names.includes?(item.repo) }
    added = difference(diagnostics, expected)
    resolved = difference(expected, diagnostics)
    ast_mismatches = results.flat_map(&.ast_mismatches)
    accepted_invalid = ast_mismatches.select { |item| item.kind == "compiler_syntax_error" }
    expected_ast = Array(ExternalAstMismatch).from_json(File.read(AST_BASELINE)).select { |item| names.includes?(item.repo) }
    added_ast = difference(ast_mismatches, expected_ast)
    resolved_ast = difference(expected_ast, ast_mismatches)
    report = File.join(@report_dir, "results.json")
    write_atomically(report) do |file|
      {
        parser_revision: revision, parser_dirty: dirty, tree_sitter: version, crystal: Crystal::VERSION,
        repositories: results, new_diagnostics: added, resolved_diagnostics: resolved,
        new_ast_mismatches: added_ast, resolved_ast_mismatches: resolved_ast,
      }.to_pretty_json(file)
      file.puts
    end
    write_summary(results, repositories, {added.size, resolved.size}, {added_ast.size, resolved_ast.size})

    files = results.sum(&.files)
    compared = results.sum(&.ast_compared)
    rejected_by_both = results.sum(&.rejected_by_both.size)
    failed = files - compared - rejected_by_both
    puts "#{compared}/#{files} files parsed cleanly by Tree-sitter"
    puts "#{failed} files rejected only by Tree-sitter, #{rejected_by_both} rejected by both parsers"
    puts "#{compared - ast_mismatches.size}/#{compared} normalized ASTs match (#{files - compared} files skipped after Tree-sitter errors)"
    puts "Report: #{File.join(@report_dir, "report.md")}"

    unless accepted_invalid.empty?
      accepted_invalid.each { |item| puts "Tree-sitter accepted Crystal syntax rejected by the compiler: #{item.repo}/#{item.path}" }
      return false
    end

    if update
      update_baseline(BASELINE, diagnostics)
      update_baseline(AST_BASELINE, ast_mismatches)
      return true
    end

    added.each { |item| puts "New: #{item.location} #{item.kind}" }
    resolved.each { |item| puts "Resolved: #{item.location} #{item.kind}" }
    puts "#{added.size} new diagnostics, #{resolved.size} resolved"
    added_ast.each { |item| puts "New or changed AST mismatch: #{item.repo}/#{item.path} (#{item.kind})" }
    resolved_ast.each { |item| puts "Previous AST mismatch cleared: #{item.repo}/#{item.path} (#{item.kind})" }
    puts "#{added_ast.size} new or changed AST mismatches, #{resolved_ast.size} previous mismatches cleared"
    added.empty? && added_ast.empty?
  ensure
    FileUtils.rm_rf(@parser_cache)
  end

  private def difference(current, previous)
    counts = previous.tally
    current.reject do |item|
      remaining = counts[item]? || 0
      counts[item] = remaining - 1
      remaining > 0
    end
  end

  private def write_summary(results, repositories, syntax_changes, ast_changes)
    File.open(File.join(@report_dir, "report.md"), "w") do |report|
      report.puts "# External Crystal parse results\n\n#{syntax_changes[0]} new diagnostics, #{syntax_changes[1]} resolved."
      report.puts "\n#{ast_changes[0]} new or changed AST mismatches, #{ast_changes[1]} previous mismatches cleared."
      report.puts "\n[Normalized trees and compiler errors](ast-differences.jsonl)"
      results.zip(repositories).each do |result, repo|
        web_url = repo.url.rchop(".git")
        report.puts "\n## #{repo.name}\n"
        report.puts "#{result.ast_compared}/#{result.files} clean at [#{repo.revision[0, 12]}](#{web_url}/tree/#{repo.revision}).\n"
        report.puts "#{result.ast_compared - result.ast_mismatches.size}/#{result.ast_compared} normalized ASTs match.\n"
        result.rejected_by_both.each do |path|
          report.puts "- Rejected by both parsers: [#{path}](#{web_url}/blob/#{repo.revision}/#{URI.encode_path(path)})"
        end
        result.diagnostics.each do |item|
          line, column = item.start
          url = "#{web_url}/blob/#{repo.revision}/#{URI.encode_path(item.path)}#L#{line + 1}"
          report.puts "- #{item.kind} at byte column #{column + 1}. [#{item.path}:#{line + 1}](#{url})"
        end
        result.ast_mismatches.each do |item|
          url = "#{web_url}/blob/#{repo.revision}/#{URI.encode_path(item.path)}"
          report.puts "- AST comparison #{item.kind}: [#{item.path}](#{url})"
        end
      end
    end
  end

  private def update_baseline(path, items)
    write_atomically(path) do |file|
      if items.empty?
        file.puts "[]"
      else
        file.puts '['
        items.each_with_index do |item, index|
          file << "  "
          item.to_json(file)
          file << ',' unless index == items.size - 1
          file.puts
        end
        file.puts ']'
      end
    end
    puts "Updated #{path}"
  end

  private def write_atomically(path, &)
    temporary = File.tempfile("external-audit", ".json", dir: File.dirname(path))
    begin
      yield temporary
      temporary.close
      File.rename(temporary.path, path)
    ensure
      temporary.close
      File.delete?(temporary.path)
    end
  end

  private def checked_output(executable, args, chdir = ROOT)
    output = IO::Memory.new
    status = Process.run(executable, args, chdir: chdir, output: output, error: STDERR)
    raise ExternalAuditError.new("#{executable} #{args.join(" ")} failed (#{status})") unless status.success?
    output.to_s
  end

  private def checkout(repo)
    unless repo.name.matches?(/\A[\w.-]+\/[\w.-]+\z/) &&
           repo.url == "https://github.com/#{repo.name}.git" &&
           repo.revision.matches?(/\A[0-9a-f]{40}\z/) &&
           repo.name.split('/').none?(&.in?(".", ".."))
      raise ExternalAuditError.new("Invalid external repository pin: #{repo.name}")
    end

    path = File.join(@cache, "checkouts", repo.name, repo.revision)
    fetch(repo, path) unless Dir.exists?(path)
    revision = checked_output("git", ["rev-parse", "HEAD"], path).strip
    raise ExternalAuditError.new("#{repo.name}: cached checkout is at #{revision}, expected #{repo.revision}") unless revision == repo.revision

    changes = checked_output("git", ["--no-optional-locks", "status", "--porcelain", "--untracked-files=no"], path)
    raise ExternalAuditError.new("#{repo.name}: cached checkout has tracked changes: #{path}") unless changes.empty?
    path
  end

  private def fetch(repo, path)
    raise ExternalAuditError.new("#{repo.name}: missing cached checkout for #{repo.revision} (offline mode)") if @offline

    puts "Fetching #{repo.name} at #{repo.revision}"
    FileUtils.mkdir_p(File.dirname(path))
    staging = "#{path}.#{Random::Secure.hex(8)}"
    Dir.mkdir(staging)
    begin
      checked_output("git", ["init", "--quiet"], staging)
      checked_output("git", ["fetch", "--quiet", "--depth=1", "--no-tags", repo.url, repo.revision], staging)
      checked_output("git", ["-c", "core.hooksPath=/dev/null", "checkout", "--quiet", "--detach", repo.revision], staging)
      begin
        File.rename(staging, path)
      rescue ex : File::Error
        # Another run may have populated this same pin during the fetch.
        raise ex unless Dir.exists?(path)
      end
    ensure
      FileUtils.rm_rf(staging)
    end
  end

  private def check_repository(repo, comparison)
    path = checkout(repo)
    tracked = checked_output("git", ["ls-files", "-z", "--", "*.cr"], path).split('\0', remove_empty: true)
    files, excluded = tracked.partition do |file|
      absolute = File.join(path, file)
      File.file?(absolute) && !File.symlink?(absolute)
    end

    start = Time.instant
    absolute_paths = files.map { |file| File.join(path, file) }
    failed = Set(String).new
    for_batches(absolute_paths) do |args, batch|
      failed.concat(parse_batch(repo, args, batch))
    end
    rejected_by_both, parser_failures = failed.to_a.sort.partition { |file| compiler_rejects?(file) }
    diagnostics = parser_failures.flat_map { |file| parse_diagnostics(repo, path, file) }
    clean = absolute_paths.reject { |file| failed.includes?(file) }
    ast_mismatches = [] of ExternalAstMismatch
    for_batches(clean) do |args, batch|
      trees = parse_trees(repo, args, batch.size)
      batch.zip(trees).each do |file, tree|
        if (mismatch = comparison.compare(repo.name, file.lchop("#{path}/"), File.read(file), tree))
          ast_mismatches << mismatch
        end
      end
    end
    elapsed = (Time.instant - start).total_seconds
    puts "#{repo.name}: #{clean.size}/#{files.size} clean, #{diagnostics.size} diagnostics"
    puts "  #{clean.size - ast_mismatches.size}/#{clean.size} normalized ASTs match"
    puts "  #{rejected_by_both.size} rejected by both parsers" unless rejected_by_both.empty?
    excluded.each { |file| puts "  Skipped non-regular source: #{file}" }
    ExternalResult.new(repo.name, repo.revision, files.size, excluded, rejected_by_both.map(&.lchop("#{path}/")), elapsed, diagnostics, clean.size, ast_mismatches)
  end

  private def compiler_rejects?(file)
    Crystal::Parser.parse(File.read(file))
    false
  rescue Crystal::SyntaxException
    true
  end

  private def for_batches(paths, &)
    # Names containing a newline cannot go into the CLI's line-based manifest.
    regular, unusual = paths.partition { |file| !file.includes?('\n') }
    unless regular.empty?
      File.tempfile("external-crystal", ".paths") do |manifest|
        regular.each { |file| manifest.puts file }
        manifest.flush
        yield ["--paths", manifest.path], regular
      end
    end
    unusual.each { |file| yield ["--", file], [file] }
  end

  private def parse_trees(repo, args, count)
    status, output, error = parse(["--no-ranges"] + args)
    # The CLI prints one root at column zero per input in manifest order.
    trees = output.strip.split(/(?=^\()/m, remove_empty: true).map(&.strip)
    unless status.success? && trees.size == count && trees.all?(&.starts_with?("(expressions"))
      raise ExternalAuditError.new("#{repo.name}: expected #{count} complete Tree-sitter trees, got #{trees.size} (#{status})\n#{error}")
    end
    trees
  end

  private def parse(args)
    output = IO::Memory.new
    error = IO::Memory.new
    status = Process.run(@tree_sitter, ["parse", "--config-path", @config] + args, chdir: ROOT,
      env: {"XDG_CACHE_HOME" => @parser_cache}, output: output, error: error)
    {status, output.to_s, error.to_s}
  end

  private def parse_batch(repo, args, paths)
    status, output, error = parse(["--quiet", "--json"] + args)
    # The CLI prints human-readable first-error lines before its JSON summary.
    json = output.lstrip
    json = output[output.rindex("\n{").try(&.+(1)) || output.size..] unless json.starts_with?('{')
    begin
      summaries = JSON.parse(json)["parse_summaries"].as_a
      actual = summaries.map(&.["file"].as_s)
      failed = summaries.reject(&.["successful"].as_bool).map(&.["file"].as_s)
      unless actual.sort == paths.sort && status.exit_reason.normal? && status.exit_code == (failed.empty? ? 0 : 1)
        raise ExternalAuditError.new("#{repo.name}: incomplete or failed Tree-sitter batch (#{status})\n#{error}")
      end
      failed
    rescue JSON::ParseException | KeyError | TypeCastError
      raise ExternalAuditError.new("#{repo.name}: missing or invalid Tree-sitter summary (#{status})\n#{error}")
    end
  end

  private def parse_diagnostics(repo, checkout, file)
    status, output, error = parse(["--cst", "--", file])
    unless status.exit_reason.normal? && status.exit_code == 1
      raise ExternalAuditError.new("#{repo.name}: unable to read diagnostics for #{file} (#{status})\n#{error}")
    end

    relative = file.lchop("#{checkout}/")
    diagnostics = output.lines.compact_map do |line|
      if (match = CST_DIAGNOSTIC.match(line))
        kind = match[5].lchop('•')
        ExternalDiagnostic.new(repo.name, relative, kind, {match[1].to_i, match[2].to_i}, {match[3].to_i, match[4].to_i})
      end
    end
    return diagnostics unless diagnostics.empty?

    # The CLI can omit a missing named node from the CST and report it only in
    # the trailing first-error summary.
    if (summary = output.lines.last?) && (match = FIRST_DIAGNOSTIC.match(summary))
      kind = match[1].sub(/^MISSING /, "MISSING: ")
      return [ExternalDiagnostic.new(repo.name, relative, kind, {match[2].to_i, match[3].to_i}, {match[4].to_i, match[5].to_i})]
    end

    raise ExternalAuditError.new("#{repo.name}: Tree-sitter reported a failure without diagnostics for #{relative}")
  end
end

tree_sitter = "tree-sitter"
cache = ExternalAudit::DEFAULT_DIR
offline = false
update = false
selected = Set(String).new

OptionParser.parse do |options|
  options.banner = "Usage: crystal run test/external/run.cr -- [options]"
  options.on("--tree-sitter PATH", "Tree-sitter CLI executable") { |path| tree_sitter = path }
  options.on("--cache DIR", "Checkout and report cache directory") { |path| cache = File.expand_path(path) }
  options.on("--offline", "Require all selected checkouts to be cached") { offline = true }
  options.on("--repo NAME", "Test one repository (can be repeated)") { |name| selected << name }
  options.on("--update", "Replace the diagnostic and AST baselines after a complete run") { update = true }
  options.on("-h", "--help", "Show this help") do
    puts options
    exit
  end
  options.invalid_option { |flag| abort "Unknown option: #{flag}" }
  options.unknown_args { |args| abort "Unexpected arguments: #{args.join(" ")}" unless args.empty? }
end

abort "--update requires the entire external suite" if update && !selected.empty?
repos = Array(ExternalRepository).from_json(File.read(ExternalAudit::MANIFEST))
abort "No external repositories in manifest" if repos.empty?
names = repos.map(&.name).to_set
abort "Duplicate names in external repository manifest" unless names.size == repos.size
abort "Unknown external repository: #{(selected - names).join(", ")}" unless selected.subset_of?(names)
repos = repos.select { |repo| selected.includes?(repo.name) } unless selected.empty?
begin
  exit(ExternalAudit.new(tree_sitter, cache, offline).run(repos, update) ? 0 : 1)
rescue ex : ExternalAuditError
  abort ex.message
end
