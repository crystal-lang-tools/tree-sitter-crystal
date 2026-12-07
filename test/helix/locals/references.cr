def render(query, client)
#          ^^^^^ local.definition.variable.parameter
#                 ^^^^^^ local.definition.variable.parameter
#   ^^^^^^ ^^^^^ !local.reference
  client.query(query: query)
# ^^^^^^ local.reference
#                     ^^^^^ local.reference
#        ^^^^^ ^^^^^ !local.reference
  client.query(
    label: # Forward the current query.
#   ^^^^^ !local.reference
      query
#     ^^^^^ local.reference
  )
  query(query)
# ^^^^^ !local.reference
#       ^^^^^ local.reference
  assigned = query
# ^^^^^^^^ local.definition.variable
#            ^^^^^ local.reference
  assigned += query
# ^^^^^^^^ local.reference
#             ^^^^^ local.reference
  {query: query}
#  ^^^^^ !local.reference
#         ^^^^^ local.reference
  [query, assigned]
#  ^^^^^ local.reference
#         ^^^^^^^^ local.reference
  client[query]
# ^^^^^^ local.reference
#        ^^^^^ local.reference
  client.query = query
# ^^^^^^ local.reference
#                ^^^^^ local.reference
#        ^^^^^ !local.reference
  if query
#    ^^^^^ local.reference
    query
#   ^^^^^ local.reference
  end
end
