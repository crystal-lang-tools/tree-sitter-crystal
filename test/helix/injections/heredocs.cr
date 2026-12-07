html = <<-HTML
  <div class="#{style}">Hi #{user}</div>
# ^^^^^^^^^^^^        ^^^^^       ^^^^^^ injection.content injection.language=html !injection.combined
#             ^^^^^^^^     ^^^^^^^ !injection.content
  HTML
# ^^^^ !injection.content
# ^^^^ !injection.language

second = <<-HTML
  <p>Another</p>
# ^^^^^^^^^^^^^^ injection.content injection.language=html !injection.combined
  HTML
# ^^^^ !injection.content

sql = <<-SQL
  SELECT id FROM #{table} WHERE id = 1
# ^^^^^^^^^^^^^^^        ^^^^^^^^^^^^^ injection.content injection.language=sql !injection.combined
#                ^^^^^^^^ !injection.content
  SQL
# ^^^ !injection.content
# ^^^ !injection.language

js = <<-javascript
  foo("#{name}")
# ^^^^^       ^^ injection.content !injection.language !injection.combined
#      ^^^^^^^ !injection.content
  javascript
# ^^^^^^^^^^ injection.language
# ^^^^^^^^^^ !injection.content
