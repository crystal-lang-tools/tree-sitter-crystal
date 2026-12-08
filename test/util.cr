require "compiler/crystal/syntax"

require "./s_exp_visitor"

# Keep pseudo-constants as syntax nodes before the compiler expands them to
# strings or numbers. Expansion can also fold away entire interpolations.
class CrystalComparisonParser < Crystal::Parser
  def parse_atomic_without_location
    case @token.type
    when .magic_file?, .magic_dir?, .magic_line?
      node_and_next_token Crystal::MagicConstant.new(@token.type).at(@token.location)
    else
      super
    end
  end
end

# A tree-sitter corpus test file
class CorpusFile
  getter file_path : String | Path

  def initialize(@file_path)
  end

  def tests
    corpus_tests = [] of CorpusTest

    lines = File.read_lines @file_path

    sections = lines.slice_before(&.starts_with?("==="))

    sections.each_slice(2) do |(header, test_lines)|
      title = header[1].strip
      tags = header[2..-1]

      test_body, expected_output = test_lines[1..-1].join("\n").split(/-{3,}\n/)
      expected_output = expected_output.lines.join("\n").strip

      corpus_tests << CorpusTest.new(title, tags, test_body, expected_output)
    end

    corpus_tests
  end
end

# Takes an tree-sitter parse output and reformats it to match the Crystal compiler's AST
class TreeSitterParseCleaner
  # These nodes will be removed from the expected output
  STRIPPED_NODES = [
    "regex_modifier", # TODO think about keeping this in the tree

    # comments aren't included in the crystal parser's syntax tree
    "comment",
  ]

  # These nodes will be renamed in the expected output
  RENAMED_NODES = {
    "assign_call"     => "call",
    "escape_sequence" => "literal_content",
  }

  JOINED_NODES = [
    "literal_content",
    "macro_content",
  ]

  def self.clean(content)
    content = move_heredoc_bodies(content)
    content = normalize_macro_text(content)
    content = collapse_chained_strings(content)

    STRIPPED_NODES.each do |node_name|
      content = strip_node(content, node_name)
    end

    # A body containing only comments has no compiler expressions.
    content = content.gsub(/\s*body: \(expressions\)/, "")

    RENAMED_NODES.each do |old_name, new_name|
      content = rename_node(content, old_name, new_name)
    end

    content = collapse_static_interpolations(content)

    content = normalize_bare_calls(content)

    JOINED_NODES.each do |node_name|
      content = join_node(content, node_name)
    end

    content
  end

  # A bare name ending in ! or ? can be a method or a local variable.
  def self.normalize_bare_calls(content)
    content.gsub(/\(call\n[ ]+method: \(identifier\)\)/, "(identifier)")
  end

  # Crystal folds interpolation of a literal string into its surrounding text.
  def self.collapse_static_interpolations(content)
    content.gsub(/\n([ ]*)\(interpolation\n[ ]+\(string((?:\n[ ]+\(literal_content\))*)\)\)/) do |_, match|
      match[2].empty? ? "" : "\n#{match[1]}(literal_content)"
    end
  end

  # A continued string is several concrete literals but one compiler node.
  def self.collapse_chained_strings(content)
    content.gsub(/^([ ]*)(\w+: )?\(chained_string((?:[^()]++|(?<node>\((?:[^()]++|(?&node))*\)))*)\)/m) do |_, match|
      indent = match[1]
      pieces = match[3].scan(/^(#{indent}  )\(string((?:[^()]++|(?<node>\((?:[^()]++|(?&node))*\)))*)\)/m)
      children = pieces.join(&.[2].gsub(/\n  /, "\n"))
      "#{indent}#{match[2]?}(string#{children})"
    end
  end

  # The compiler treats generated Crystal code as text until it expands the
  # macro. Keep macro constructs nested in that text, such as `#{obj.{{name}}}`.
  def self.normalize_macro_text(content)
    content.gsub(/^([ ]*)\(macro_content(?=\s)((?:[^()]++|(?<node>\((?:[^()]++|(?&node))*\)))*)\)/m) do |_, match|
      indent = match[1]
      nested = match[2].scan(/^([ ]*)(?:\w+: )?(\(macro_(?!content\b)\w+(?:[^()]++|(?<node>\((?:[^()]++|(?&node))*\)))*\))/m)
      String.build do |output|
        last = nil
        nested.each do |entry|
          unless last && last[1].size == indent.size + 2 && last[1] == entry[1] &&
                 match[2].byte_slice(last.byte_end(0)...entry.byte_begin(0)).blank?
            output << indent << "(macro_content)\n"
          end
          output << indent << entry[2].gsub(/\n#{entry[1]}/, "\n#{indent}") << '\n'
          last = entry
        end
        output << indent << "(macro_content)"
      end
    end
  end

  # Tree-sitter emits the bodies at the end of the line, while the compiler
  # attaches each body (including its interpolations) to its opener.
  def self.move_heredoc_bodies(content)
    return content unless content.includes?("(heredoc_start)")

    bodies = [] of {Int32, Array(String)}
    without_bodies = content.gsub(/\n([ ]*)\(heredoc_body\b((?:[^()]++|(?<node>\((?:[^()]++|(?&node))*\)))*)\)/) do |_, match|
      children = strip_node(match[2], "heredoc_end").lines.reject(&.blank?)
      bodies << {match[1].size, children}
      ""
    end

    start = /^([ ]*)(\w+: )?\(heredoc_start\)/m
    return content unless without_bodies.scan(start).size == bodies.size

    without_bodies.gsub(start) do |_, match|
      old_indent, children = bodies.shift
      indent = match[1]
      adjusted = children.map { |line| indent + line[old_indent..] }
      "#{indent}#{match[2]?}(string#{adjusted.empty? ? "" : "\n" + adjusted.join("\n")})"
    end
  end

  def self.strip_node(string, node_name)
    string.gsub(/\s*\(#{node_name}\)/, "")
  end

  def self.join_node(string, node_name)
    neighboring_nodes = /\(#{node_name}\)\s*\(#{node_name}\)/

    while string.matches? neighboring_nodes
      string = string.gsub(neighboring_nodes, "(#{node_name})")
    end

    string
  end

  def self.rename_node(string, old_name, new_name)
    string.gsub(/\(#{old_name}(?!\w)/, "(#{new_name}")
  end
end

# A single corpus test example
class CorpusTest
  getter name : String
  getter tags : Array(String)
  getter test_body : String
  getter expected_output : String

  def initialize(@name, @tags, @test_body, expected_output, @print_diff = true)
    @expected_output = TreeSitterParseCleaner.clean(expected_output)
  end

  def runnable?
    @tags.any?(":language(crystal)") && @tags.none?(":skip")
  end

  def skipped?
    @tags.any?(":skip")
  end

  def error?
    @tags.any?(":error")
  end

  def inspect(io)
    io << "<CorpusTest \"" << @name << "\": "
    io << @test_body.lines.size << " lines>"
  end

  @crystal_tree : String?

  def crystal_tree
    @crystal_tree ||= begin
      node = CrystalComparisonParser.parse(@test_body)

      visitor = SExpVisitor.new(@test_body)
      as_expressions(node).accept(visitor)
      visitor_output = visitor.output.strip
      visitor_output = TreeSitterParseCleaner.collapse_static_interpolations(visitor_output)
      visitor_output = TreeSitterParseCleaner.normalize_bare_calls(visitor_output)
      TreeSitterParseCleaner::JOINED_NODES.each do |node_name|
        visitor_output = TreeSitterParseCleaner.join_node(visitor_output, node_name)
      end
      visitor_output
    end
  end

  def as_expressions(node)
    case node
    when Crystal::Nop
      Crystal::Expressions.new
    when Crystal::Expressions
      node
    else
      Crystal::Expressions.new([node])
    end
  end

  # A very basic diff that just compares lines directly
  def format_diff
    expected_lines = expected_output.lines
    actual_lines = crystal_tree.lines

    while expected_lines.size < actual_lines.size
      expected_lines << ""
    end

    expected_vs_actual = expected_lines.zip?(actual_lines)

    while !expected_vs_actual.empty?
      expected, actual = expected_vs_actual.shift
      if expected == actual
        puts "  " + expected
      else
        present = [actual]
        absent = [expected]

        while !expected_vs_actual.empty? &&
              expected_vs_actual[0][0] != expected_vs_actual[0][1]
          expected, actual = expected_vs_actual.shift

          present << actual
          absent << expected
        end

        puts present.compact.map { |i| "- " + i }.join("\n").rstrip.colorize.red
        puts absent.compact.map { |i| "+ " + i }.join("\n").rstrip.colorize.green
      end
    end
  end

  def run
    if expected_output == crystal_tree
      puts "PASS: #{@name}".colorize.green
      true
    else
      puts "FAIL: #{@name}".colorize.red
      if @print_diff
        puts "::group::#{@name} formatted dif"
        format_diff
        puts "::endgroup::"
      end
      false
    end
  rescue ex : Crystal::SyntaxException | NotImplementedError
    puts "FAIL: #{@name}".colorize.red
    puts ex
    false
  end
end

def info(key, value)
  puts "#{key}: #{value.colorize.blue}"
end

def find_stdlib_files
  # Find stdlib path and version
  stdlib_path = Crystal::PATH.split(":").find do |path|
    File.exists?(Path[path, "array.cr"])
  end
  abort("Stdlib path not found.") if stdlib_path.nil?

  stdlib_version = File.read(Path[stdlib_path, "VERSION"]).strip

  info("stdlib version", stdlib_version)
  info("stdlib path", stdlib_path)

  # Grab all stdlib files
  {stdlib_path, Dir["#{stdlib_path}/**/*.cr"].sort!}
end
