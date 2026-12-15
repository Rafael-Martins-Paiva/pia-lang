val register_import :
  Check.registry ->
  'a ->
  unseal:Ast.ident list ->
  release:'b ->
  legacy_visibility:bool ->
  Ast.import_decl ->
  Check.aliases ->
  unit
