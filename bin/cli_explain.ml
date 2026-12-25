module Diagnostic = Pia.Diagnostic

let rec diagnostic_explanation code =
  match code with
  | "E_TYPE_MISMATCH" ->
      Some
        "Two checked types cannot unify, or an operation received operands it \
         does not support. Compare expected + actual types, conversions, \
         fields, return values, and argument types."
  | "E_TYPE_UNKNOWN" ->
      Some
        "A named type, constructor, value, or type parameter is not in scope. \
         Check spelling, scope, imports, #[expose], and type-param \
         declarations."
  | "E_TYPE_ARITY" ->
      Some
        "A constructor or type received the wrong number of arguments or type \
         arguments. Check declaration + call arity."
  | "E_TYPE_PARAM" ->
      Some
        "A type parameter or ordinary parameter is duplicated or invalid. Type \
         params use `def name[T](...)`, `record Name[T]`, `enum Name[T]`."
  | "E_TYPE_FIELD_UNKNOWN" ->
      Some
        "A record field does not exist on the inferred record type. Check \
         field spelling + inferred construction type."
  | "E_TYPE_CONSTRUCTOR_FIELD" | "E_TYPE_CONSTRUCTOR_FIELD_UNKNOWN"
  | "E_TYPE_CONSTRUCTOR_FIELD_DUPLICATE" ->
      Some
        "A constructor field is missing, unknown, duplicated, or incompatible. \
         Named matching + construction require declared `name: type` payloads."
  | "E_MATCH_REDUNDANT_CASE" ->
      Some
        "A match case can never run because an earlier unguarded case already \
         matches every value it matches. Remove the case or narrow the earlier \
         pattern. Guarded earlier cases do not make later cases redundant."
  | "E_MATCH_NON_EXHAUSTIVE" ->
      Some
        "A match does not cover every possible constructor + scalar value. Add \
         missing cases or `case _:`."
  | "E_MATCH_PATTERN" | "E_MATCH_PATTERN_TYPE" | "E_MATCH_PATTERN_ARITY"
  | "E_MATCH_PATTERN_FIELD" | "E_MATCH_PATTERN_VARS" ->
      Some
        "A pattern does not match the scrutinee, arity, payload fields, or \
         shared OR bindings. See `pia check` notes + docs/PROFILE matching \
         rules."
  | "E_MUTABILITY" ->
      Some
        "A mutation target is immutable. Use `let mut`, mutate a mutable \
         record field, or rebind immutably."
  | "E_LEX" ->
      Some
        "The lexer rejected source text. Check indentation, string escapes, \
         numeric literals, attributes, or invalid characters."
  | "E_PARSE_UNEXPECTED_TOKEN" | "E_PARSE_EXPECTED_EXPRESSION"
  | "E_PARSE_EXPECTED_INDENT" ->
      Some
        "The parser found a token that cannot occur at this position. Check \
         preceding syntax, indentation, `:`, `case`, `else`, and block \
         structure."
  | "E_IO" ->
      Some
        "A source or artifact path could not be read or written. Check path, \
         permissions, and directory existence."
  | "E_USAGE" -> Some "The CLI command or options are invalid. Run `pia help`."
  | "E_BUILD" ->
      Some
        "The generated C build failed. Inspect the `.build.log`, C compiler \
         output, and generated `.exe.c`."
  | "E_RUN" ->
      Some
        "The built program exited non-zero. Inspect runtime diagnostics above."
  | "E_TEST" ->
      Some
        "One or more `pia test` test programs failed. Inspect per-test output."
  | "E_CAP_UNAUTHORIZED" | "E_CAP" ->
      Some
        "A capability required by called code is not available. Add an \
         appropriate `#[cap]` or `with`, respecting module ceilings."
  | "E_EFFECT_UNAUTHORIZED" | "E_EFFECT" ->
      Some
        "An effect required by called code is not permitted. Add an \
         appropriate `#[effect]`, respecting `pure` + module ceilings."
  | "E_TRUST" ->
      Some
        "A trust requirement cannot be established from checked module + \
         caller trust. No cryptographic trust root is implied."
  | "E_PRIVILEGE_UNKNOWN" | "E_PRIVILEGE_PARAM" | "E_PRIVILEGE_VALUE"
  | "E_PRIVILEGE_DUPLICATE" ->
      Some
        "A #[privileges(...)] entry is unknown or malformed. Use catalog \
         entries such as `filesystem.read`, `filesystem.write(max_bytes=N)`, \
         `crypto.verify`, `net.connect(hosts=[...])`, `env.read(names=[...])`, \
         or a domain wildcard `filesystem.*`."
  | "E_PRIVILEGE_MISSING" ->
      Some
        "Code uses a privileged operation that its declared #[privileges(...)] \
         (function, module, or library) does not grant. Declare the operation, \
         widen its bound, or remove the use."
  | "E_PRIVILEGE_MISSING_CALLER" ->
      Some
        "A called function's required privileges exceed the caller's declared \
         privileges. Widen the caller's #[privileges(...)] (or grant via \
         `with`), or call a narrower exposed wrapper."
  | "E_PRIVILEGE_OUTSIDE_MODULE" ->
      Some
        "Declared privileges exceed the enclosing module/library ceiling. \
         Functions and nested modules may only narrow (smaller bounds, fewer \
         operations), never widen past the ceiling."
  | "E_PRIVILEGE_LIMIT" ->
      Some
        "A statically known literal argument exceeds a declared privilege \
         bound (`max_bytes`, `names`, `hosts`, `ports`, `commands`, range). \
         Pass a smaller/included value or widen the bound."
  | "E_PRIVILEGE_CONFLICT" ->
      Some
        "A privilege contradicts the declared #[cap]/#[effect] set on the same \
         item (e.g. `filesystem.read` without the `fs` capability, or any \
         privilege under #[effect(pure)]). Align both declarations."
  | "E_PRIVILEGE_NOT_GRANTED" ->
      Some
        "A path dependency requires a privilege that pia.toml \
         [permissions.<dep>] does not grant. Grant the privilege (optionally \
         bounded, e.g. `\"filesystem.write(max_bytes=N)\"`) or remove the \
         dependency feature."
  | "E_STRICT_UNDECLARED" ->
      Some
        "Strict mode (--strict, --release, or pia.toml [policy] strict=true) \
         requires every exposed function with inferred capabilities, effects, \
         or privileges to declare an envelope (#[cap], #[effect], or \
         #[privileges] at function or module level). Declare the envelope or \
         narrow the function behind a declared wrapper."
  | "E_TRAIT_ORPHAN" ->
      Some
        "Strict mode rejects an orphan trait implementation: neither the trait \
         nor the target type is defined in the implementing module. Move the \
         impl to the trait's or the type's module so its provenance is visible \
         in that module's contract."
  | "E_FFI" ->
      Some
        "An extern/native declaration is malformed or outside the isolated FFI \
         layer. Declare `extern def` only in a module with \
         #[privileges(ffi.native)], call it only inside `with unsafe: Unsafe:` \
         there, and expose safe wrappers plus opaque handles — the language \
         has no raw pointer type."
  | "E_SECRET_PUBLIC" ->
      Some
        "Secret-derived data cannot flow to a public output. Use \
         `declassify(value, reason=\"...\", authority=\"...\")` explicitly."
  | "E_IMPORT_UNKNOWN_MODULE" ->
      Some
        "No module with that dotted name was found from the package import \
         root ([package] src in pia.toml, or the manifest directory by \
         convention), a dependency root, the importing file's directory, or \
         the shipped stdlib. Check the spelling against the folder layout: \
         `from auth.users import ...` expects auth/users.pia under the import \
         root."
  | "E_IMPORT_DUPLICATE_MODULE" ->
      Some
        "Two different source files claim the same logical module name (for \
         example auth/users.pia and a nested `module users:` inside auth.pia, \
         both loaded). Keep exactly one definition per logical module name."
  | "W_IMPORT_FILE_RELATIVE" ->
      Some
        "The import only resolved relative to the importing file's directory, \
         not from the package import root. This is deprecated: rewrite it with \
         the package-root dotted name (shown in the warning) so the import \
         keeps working when files move."
  | "E_FORMAT" ->
      Some
        "The source differs from `pia fmt` output. Run `pia fmt --write \
         <file.pia>` to rewrite it in place."
  | "E_CACHE" ->
      Some
        "The build cache could not be read or cleared. Check the `--cache-dir` \
         path and permissions, or remove the cache directory."
  | "E_REPL" ->
      Some
        "A REPL entry could not be evaluated. Check the entry with `:type \
         <expr>` and review the declarations entered earlier."
  | "E_INTERNAL" ->
      Some
        "Internal compiler error: this is a bug in pia itself, not in your \
         source. Please report it together with the triggering source."
  | "E_CODEGEN" ->
      Some
        "The compiler could not generate code for a checked construct. This is \
         likely a pia bug; please report it with the source."
  | _ when String.starts_with ~prefix:"E_LEX" code ->
      diagnostic_explanation "E_LEX"
  | _ when String.starts_with ~prefix:"E_PARSE" code ->
      diagnostic_explanation "E_PARSE_UNEXPECTED_TOKEN"
  | _ when String.starts_with ~prefix:"E_TYPE_" code ->
      diagnostic_explanation "E_TYPE_MISMATCH"
  | _ when String.starts_with ~prefix:"E_MATCH_PATTERN" code ->
      diagnostic_explanation "E_MATCH_PATTERN"
  | _ when String.starts_with ~prefix:"E_TRUST" code ->
      diagnostic_explanation "E_TRUST"
  | _ when String.starts_with ~prefix:"E_CAP" code ->
      diagnostic_explanation "E_CAP"
  | _ when String.starts_with ~prefix:"E_EFFECT" code ->
      diagnostic_explanation "E_EFFECT"
  | _ when String.starts_with ~prefix:"E_IMPORT" code ->
      diagnostic_explanation "E_IMPORT_UNKNOWN_MODULE"
  | _ when String.starts_with ~prefix:"E_TRAIT" code ->
      Some
        "A trait declaration or implementation is invalid (unknown, duplicate, \
         ambiguous, or mismatched trait/type/method). Check the trait \
         declaration and every `impl` block against it."
  | _ when String.starts_with ~prefix:"E_PRIVILEGE" code ->
      Some
        "A #[privileges(...)] declaration is missing, malformed, exceeds its \
         module ceiling, or is not granted by the caller/dependency. See the \
         diagnostic message for the exact privilege involved."
  | _ when String.starts_with ~prefix:"E_EXPOSE" code ->
      Some
        "An #[expose(...)] declaration is invalid (unknown or duplicate \
         names). Expose only names declared in the module, once each."
  | _ when String.starts_with ~prefix:"E_UNSAFE" code ->
      Some
        "Unsafe code must be explicit. Use it only inside the isolated FFI \
         layer intended for it; see the E_FFI explanation."
  | _ -> None

let run_explain code =
  match diagnostic_explanation code with
  | Some explanation ->
      print_endline code;
      print_endline explanation;
      Ok ()
  | None ->
      Error
        [
          Diagnostic.error ~code:"E_USAGE"
            ~message:("no extended explanation registered for `" ^ code ^ "`")
            ~hints:[ "run `pia check --json` for stable machine diagnostics" ]
            ();
        ]
