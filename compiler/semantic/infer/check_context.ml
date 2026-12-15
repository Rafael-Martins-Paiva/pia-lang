(* The single inference context threaded through the checker core
   (`Check.check_expression_raw` and its mutually recursive helpers).
   The module, enclosing function, alias tables and registry are fixed
   for a whole checking pass; only the variable environment changes
   with scope and stays a separate parameter. This record is the seam
   that lets the recursive core later split into service-based modules
   (functors over this context) instead of one giant mutually recursive
   group threaded by four loose arguments. *)
type t = {
  module_name : string;
  function_info : Check_registry.function_info;
  aliases : Check_types.aliases;
  registry : Check_registry.registry;
  unsafe_depth : int;
}

(* Variable environment threaded separately by scope: name, (type,
   mutable, source-function qualified name for alias tracking). *)
type vars = (string * (Check_types.ty * bool * string option)) list

let create module_name function_info aliases registry =
  { module_name; function_info; aliases; registry; unsafe_depth = 0 }

let with_function_info context function_info =
  { context with function_info }
