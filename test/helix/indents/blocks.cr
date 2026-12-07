while ready
# <- indent
  work
# ^^^^ indent
end
# <- outdent

until ready
# <- indent
  work
# ^^^^ indent
end
# <- outdent

begin
# <- indent
  work
# ^^^^ indent
rescue
# <- outdent
  recover
# ^^^^^^^ indent
# ^^^^^^^ !outdent
ensure
# <- outdent
  cleanup
# ^^^^^^^ indent
# ^^^^^^^ !outdent
end
# <- outdent
