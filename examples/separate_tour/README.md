# Separate compilation tour

`main.pia` consumes `dep` two ways. In this directory, with the source
present, `pia run main.pia` is a plain same-directory import. The
separate-compilation flow (all artifacts are generated, none committed):

```bash
pia build dep.pia --object                 # dep.o (+ dep.o.c artifacts)
pia keygen tour.seed                       # private seed (0600), prints the root line
pia contract --sign-key tour.seed dep.pia > dep.piai
mv dep.pia dep.pia.hidden                  # source leaves; contract remains
pia run main.pia --trust-root roots.txt    # roots.txt: "<key_id> <pubkey_hex>" from keygen
mv dep.pia.hidden dep.pia                  # restore
```

Notes:

- The loader only falls back to a sibling `.piai` when the `.pia` is
  absent; a missing `dep.o` then fails with `E_BUILD` naming the
  `--object` command.
- An **unsigned** `dep.piai` is rejected with
  `E_TRUST_UNSIGNED_CONTRACT`: strict mode requires a signature
  verifiable against configured trust roots (`--trust-root`,
  `PIA_TRUST_ROOTS`), and revocations apply via `--trust-revoke` /
  `PIA_TRUST_REVOCATIONS` (`key <key_id>` / `hash <sha256>` lines).
- Never commit `tour.seed`: the seed is private key material. The
  printed root line (key id + public key hex) is public and is the
  only part a consumer needs.
- Inside a locked project (see `../project_tour`), hiding a dependency
  source breaks its `pia.lock` tree checksum by design; separate
  compilation there goes through the vendored tree under
  `.pion/vendor/<dep>/` when it hashes exactly to the lock.
