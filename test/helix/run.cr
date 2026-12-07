TREE_SITTER = ARGV.empty? ? ["tree-sitter"] : ARGV
CAPTURE     = /^ +capture: (?:\d+ - )?([\w.-]+), start: \((\d+), (\d+)\), end: \((\d+), (\d+)\)/
ANNOTATION  = /^[ \t]*(#)[ \t]*(<-|\^+(?:[ \t]+\^+)*)[ \t]*(.*)/
QUERY_TOKEN = /"(?:\\.|[^"\\])*"|;[^\r\n]*|[()\[\]]|[^\s()\[\]";]+/

alias Position = Tuple(Int32, Int32)
alias QueryProperties = Hash(String, String?)
record Capture, name : String, start : Position, stop : Position
record CaptureGroup, pattern : Int32, captures : Array(Capture)
record Assertion, capture : String, settings : Array(String), spans : Array(Range(Position, Position)), line : Int32

def run_query(query, source = "", quiet = false)
  args = TREE_SITTER.skip(1) + [
    "query",
    "--config-path",
    File.join(__DIR__, "tree-sitter-config.json"),
    query,
  ]
  args << "--quiet" if quiet
  output = IO::Memory.new
  errors = IO::Memory.new
  # The CLI uses a fixed temporary path for stdin, which can race with another test run.
  fixture = File.tempfile("helix-query", ".cr")
  status = begin
    fixture.print(source)
    fixture.flush
    Process.run(TREE_SITTER.first, args + [fixture.path], output: output, error: errors)
  ensure
    fixture.close
    fixture.delete
  end
  unless status.success?
    STDERR.print errors.to_s
    abort "Query failed: #{query}"
  end
  output.to_s
end

def capture_groups(output, textobjects)
  matches = [] of CaptureGroup
  output.each_line do |line|
    if line.starts_with?("  pattern: ")
      matches << CaptureGroup.new(line.lchop("  pattern: ").to_i, [] of Capture)
    elsif (capture = CAPTURE.match(line))
      matches.last.captures << Capture.new(capture[1], {capture[2].to_i, capture[3].to_i}, {capture[4].to_i, capture[5].to_i})
    end
  end

  groups = Hash(String, Array(CaptureGroup)).new { |hash, name| hash[name] = [] of CaptureGroup }
  matches.each do |match|
    match.captures.group_by(&.name).each do |name, group|
      # Helix treats same-named text-object captures in a match as one selection.
      if textobjects && group.size > 1
        group = [Capture.new(name, group.min_of(&.start), group.max_of(&.stop))]
      end
      groups[name] << CaptureGroup.new(match.pattern, group)
    end
  end
  groups
end

# The CLI prints each match's pattern number, but omits its #set! properties.
def pattern_properties(query)
  tokens = query.scan(QUERY_TOKEN).map(&.[0]).reject(&.starts_with?(';'))
  patterns = [] of QueryProperties
  depth = 0
  tokens.each_with_index do |token, index|
    case token
    when "(", "["
      if depth.zero?
        patterns << QueryProperties.new
      elsif tokens[index + 1]? == "#set!"
        key_index = index + 2
        key_index += 1 if tokens[key_index].starts_with?('@')
        key, value = tokens[key_index], tokens[key_index + 1]
        patterns.last[key.lchop('"').rchop('"')] = value == ")" ? nil : value.lchop('"').rchop('"')
      end
      depth += 1
    when ")", "]"
      depth -= 1
    else
      patterns << QueryProperties.new if depth.zero? && (token.starts_with?('"') || token == "_")
    end
  end
  patterns
end

def match_settings?(settings, properties)
  settings.all? do |setting|
    if setting.starts_with?('!')
      !properties.has_key?(setting.lchop('!'))
    else
      key, value = setting.split('=', 2)
      properties[key]? == value
    end
  end
end

Dir["queries/helix/*.scm"].sort.each do |query|
  puts "Checking #{query}"
  run_query(query, quiet: true)
end

# Fixtures under test/helix/<query-name>/ use the same caret notation as highlight tests.
# Separated caret runs on one line must belong to a single query match.
# A capture can be followed by key=value or !key to check the match's #set! properties.
# Strip assertion comments before parsing so they cannot change the captures.
failed = false
Dir["test/helix/*/*.cr"].sort.each do |fixture|
  puts "Testing #{fixture}"
  source = [] of String
  assertions = [] of Assertion
  File.read(fixture).each_line(chomp: false).with_index(1) do |line, number|
    match = ANNOTATION.match(line)
    unless match
      source << line
      next
    end

    arrows, fields = match[2], match[3].split
    capture = fields.first? || ""
    settings = fields.skip(1)
    row = source.size - 1
    spans = arrows.scan(/\^+|<-/).map do |mark|
      column = mark[0] == "<-" ? match.byte_begin(1) : match.byte_begin(2) + mark.byte_begin
      width = mark[0] == "<-" ? 1 : mark[0].bytesize
      {row, column}..{row, column + width - 1}
    end
    if !capture.matches?(/\A!?[\w.-]+\z/) || source.empty? || spans.last.end[1] >= source.last.chomp.bytesize
      abort "#{fixture}:#{number}: invalid capture assertion"
    end
    unless settings.all?(&.matches?(/\A(?:![\w.-]+|[\w.-]+=[\w.-]+)\z/))
      abort "#{fixture}:#{number}: invalid capture setting assertion"
    end

    assertions << Assertion.new(capture, settings, spans, number)
  end
  abort "#{fixture}: no capture assertions" if assertions.empty?

  query_name = File.basename(File.dirname(fixture))
  query = "queries/helix/#{query_name}.scm"
  groups = capture_groups(run_query(query, source.join), query_name == "textobjects")
  properties = assertions.any? { |assertion| !assertion.settings.empty? } ? pattern_properties(File.read(query)) : [] of QueryProperties

  assertions.each do |assertion|
    negative = assertion.capture.starts_with?('!')
    name = assertion.capture.lchop('!')
    # Positive assertions require full coverage. Negative ones forbid any overlap.
    matched = groups[name]?.try &.any? do |group|
      next false unless assertion.settings.empty? || match_settings?(assertion.settings, properties[group.pattern])

      if negative
        assertion.spans.any? { |span| group.captures.any? { |capture| capture.start <= span.end && capture.stop > span.begin } }
      else
        assertion.spans.all? { |span| group.captures.any? { |capture| capture.start <= span.begin && capture.stop > span.end } }
      end
    end
    next if negative ? !matched : matched

    expected = negative ? "no #{name}" : name
    expected = "#{expected} with #{assertion.settings.join(' ')}" unless assertion.settings.empty?
    STDERR.puts "#{fixture}:#{assertion.line}: expected #{expected} at source column #{assertion.spans.first.begin[1] + 1}"
    failed = true
  end
end
exit 1 if failed
