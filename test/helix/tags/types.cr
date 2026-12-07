class Box(T)
# <- definition.class
#     ^^^ name
#         ^ !name
end

struct Pair(T, U)
# <- definition.struct
#      ^^^^ name
#           ^  ^ !name
end

module Iterable(T)
# <- definition.module
#      ^^^^^^^^ name
#               ^ !name
end

class Plain
# <- definition.class
#     ^^^^^ name
end
