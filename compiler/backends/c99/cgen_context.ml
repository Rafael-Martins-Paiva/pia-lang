(* The single emission context threaded through the C99 backend's
   generation cluster: output emitter, checked registry and current
   module are fixed for a whole translation unit emission (the current
   module is switched through with_current_module where emission
   crosses into another module's functions). This record is the seam
   that lets the generation cluster split into service-functor modules
   instead of one mutually recursive group threaded by three loose
   arguments. *)
type t = {
  emitter : Cgen_emitter.emitter;
  registry : Check_registry.registry;
  current_module : string;
}

let create emitter registry current_module =
  { emitter; registry; current_module }

let with_current_module context current_module =
  { context with current_module }
