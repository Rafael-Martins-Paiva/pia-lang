# Project tour

A multi-file Pia project (scaffolded with `pia new`, then extended).
Run it from this directory:

```bash
pia run main.pia
pia check main.pia --strict
```

Layout:

```text
pia.toml            package manifest + [permissions.greeter] library grant
pia.lock            pinned dependency checksums (tree + contract sha256)
main.pia            entry point: greeter dep + auth facade
auth.pia            facade re-exporting auth.users.current_user
auth/users.pia      folder module (auth.users), own #[expose]
notes/greeting.txt  the only tree greeter may read (grant scope notes/**)
deps/greeter/       path dependency: own pia.toml + greeter.pia
```

Things demonstrated here that single-file examples cannot show:

- **Path dependencies + lockfile.** `greeter` resolves from
  `deps/greeter`; `pia.lock` pins its name, version, relative source
  path and tree/contract checksums, verified on every check/build
  (`E_LOCK` on drift). The `pia pion *` commands that regenerate the
  lock are an external tool, so the lock is committed as-is.
- **Library grants.** `[permissions.greeter] fs.read = ["notes/**"]`
  in `pia.toml`; the string scopes fill greeter's declared
  `filesystem.read(paths=[...])` parameter. Removing the grant fails
  with `E_PRIVILEGE_NOT_GRANTED`; caps the dep needs without any grant
  fail with `E_LOCK_CAP_NOT_GRANTED`.
- **Folder namespaces + facade.** `auth/users.pia` is module
  `auth.users` (no `__init__`); the sibling `auth.pia` is the package
  facade that re-exports `current_user` under its own `#[expose]`.
- **Separate compilation** is demonstrated in `../separate_tour`
  (object + signed `.piai`, source hidden, `--trust-root` at
  consumption). Inside this locked project the dependency source stays
  put by design: hiding `greeter.pia` breaks its `pia.lock` tree
  checksum (`E_LOCK`), and the vendored tree under
  `.pion/vendor/greeter/` is preferred only when it hashes exactly to
  the lock. `deps/greeter/pia.lock` (empty dependency list) lets the
  dependency also build standalone as its own package.
