[
  (param_list)
  (array)
  (block)
  (call)
  (class_def)
  (struct_def)
  (module_def)
  (enum_def)
  (lib_def)
  (fun_def)
  (method_def)
  (case)
  (select)
  (if)
  (unless)
  (while)
  (until)
  (begin)
  (hash)
  (tuple)
] @indent

[
  ")"
  "}"
  "]"
  "end"
  "when"
  "in"
  "else"
  "elsif"
] @outdent

(begin
  [
    (rescue "rescue" @outdent)
    (ensure "ensure" @outdent)
  ])
