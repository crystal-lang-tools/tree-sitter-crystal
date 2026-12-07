((comment) @injection.content
  (#set! injection.language "comment"))

; Capture all literal fragments of one heredoc in the same match. Interpolations
; and escapes participate in the match but stay outside the injected language.
((heredoc_body
  . [(literal_content) @injection.content (interpolation) (escape_sequence)]+
  . (heredoc_end) @injection.language .)
  (#not-any-of? @injection.language "SQL" "HTML"))

((heredoc_body
  . [(literal_content) @injection.content (interpolation) (escape_sequence)]+
  . (heredoc_end) @_end .)
  (#eq? @_end "SQL")
  (#set! injection.language "sql"))

((heredoc_body
  . [(literal_content) @injection.content (interpolation) (escape_sequence)]+
  . (heredoc_end) @_end .)
  (#eq? @_end "HTML")
  (#set! injection.language "html"))
