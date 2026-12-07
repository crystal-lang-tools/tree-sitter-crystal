(class_def
  name: (_)
  (_) @class.inside) @class.around

(struct_def
  name: (_)
  (_) @class.inside) @class.around

(module_def
  name: (_)
  (_) @class.inside) @class.around

(lib_def
  name: (_)
  (_) @class.inside) @class.around

(enum_def
  name: (_)
  (_) @class.inside) @class.around

(param_list
  ([
    (param)
    (splat_param)
    (double_splat_param)
    (block_param)
  ] @parameter.inside . ","? @parameter.around) @parameter.around)

(method_def
  body: (_)? @function.inside) @function.around

(block
  body: (_)? @function.inside) @function.around

(comment) @comment.inside
(comment)+ @comment.around

(array
  (_) @entry.around)
