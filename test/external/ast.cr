require "digest/sha256"
require "json"

require "../util"

record ExternalAstMismatch, repo : String, path : String, kind : String, fingerprint : String do
  include JSON::Serializable
end

class ExternalAstComparison
  def initialize(@output : IO)
  end

  def compare(repo : String, relative : String, source : String, tree : String) : ExternalAstMismatch?
    test = CorpusTest.new(relative, [":language(crystal)"], source, tree)
    tree_sitter = test.expected_output
    crystal = begin
      test.crystal_tree
    rescue ex : Crystal::SyntaxException
      return record(repo, relative, "compiler_syntax_error", tree_sitter, message: ex.message)
    rescue ex : NotImplementedError
      return record(repo, relative, "unsupported_ast", tree_sitter, message: ex.message)
    rescue ex
      return record(repo, relative, "visitor_error", tree_sitter, message: "#{ex.class}: #{ex.message}")
    end

    return if tree_sitter == crystal
    record(repo, relative, "tree_mismatch", tree_sitter, crystal)
  end

  private def record(repo, relative, kind, tree_sitter, crystal : String? = nil, message : String? = nil)
    fingerprint = Digest::SHA256.hexdigest({tree_sitter, crystal, message}.to_json)
    mismatch = ExternalAstMismatch.new(repo, relative, kind, fingerprint)
    {mismatch: mismatch, tree_sitter: tree_sitter, crystal: crystal, message: message}.to_json(@output)
    @output.puts
    mismatch
  end
end
