class Example < Base
# <- class.around
#               ^^^^ !class.inside
  # Documents the first member.
#   ^^^^^^^^^ class.inside
  VALUE = 1
# ^^^^^^^^^ class.inside
end

struct Record < Parent
# <- class.around
#               ^^^^^^ !class.inside
  VALUE = 1
# ^^^^^^^^^ class.inside
end

enum Flags : UInt8
# <- class.around
#            ^^^^^ !class.inside
  # Documents the first member.
#   ^^^^^^^^^ class.inside
  Ready
# ^^^^^ class.inside
end

class Empty
# <- class.around
#     ^^^^^ !class.inside
end
# <- class.around

# Outside the declaration.
# <- !class.inside
class CommentOnly
# <- class.around
  # First interior comment.
#   ^^^^^ class.inside
  # Second interior comment.
#   ^^^^^^ class.inside
end
# <- !class.inside

module EmptyModule
# <- class.around
#      ^^^^^^^^^^^ !class.inside
end

lib Foreign
# <- class.around
  fun example : Int32
# ^^^^^^^^^^^ class.inside
end
