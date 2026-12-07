def combine(left : Int32, right : Int32 = 1) : Int32
# <- function.around
# <- !parameter.around
#           ^^^^^^^^^^^^ parameter.inside
#           ^^^^^^^^^^^^^ parameter.around
#                       ^ !parameter.inside
#                        ^ !parameter.around
#                         ^^^^^^^^^^^^^^^^^ parameter.inside
#           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ !function.inside
#                                              ^^^^^ !function.inside
  left + right
# ^^^^^^^^^^^^ function.inside
end
# <- !function.inside

def forward(*args, **options, &callback)
#           ^^^^^ parameter.inside
#                  ^^^^^^^^^ parameter.inside
#                             ^^^^^^^^^ parameter.inside
#           ^^^^^^^^^^^^^^^^^^^^^^^^^^^ !function.inside
  callback
# ^^^^^^^^ function.inside
end

pairs.each do |left, right|
#          ^^ function.around
#              ^^^^ parameter.inside
#                  ^ parameter.around
#                    ^^^^^ parameter.inside
#              ^^^^^^^^^^^ !function.inside
  combine(left, right)
# ^^^^^^^^^^^^^^^^^^^^ function.inside
# ^^^^^^^^^^^^^^^^^^^^ !parameter.around
end

pairs.each { |left, right| combine(left, right) }
#             ^^^^ parameter.inside
#                   ^^^^^ parameter.inside
#                          ^^^^^^^^^^^^^^^^^^^^ function.inside
#             ^^^^^^^^^^^ !function.inside
