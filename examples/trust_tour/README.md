# Trust tour

Source-level trust clauses (`dep.pia` signed, `main.pia` requiring a
signature) need no key material: the checker matches key names between
modules. Two consequences are demonstrated by trying to add calls:

- a `signed` module may only call items signed by the same key, so the
  chain cannot use the unsigned stdlib (`E_TRUST_UNSIGNED`);
- `#[trust(root ...)]` / `#[trust(allow ...)]` name build-configured
  trust roots and allowlists (`--trust-root <file>` repeated, or
  `PIA_TRUST_ROOTS`); without them the check fails with `E_TRUST_ROOT`.

Contract-level signing (Ed25519 over the canonical `.piai` bytes) is a
build workflow, kept out of the source tour because the private seed
must never be committed:

```bash
pia keygen release-key.seed   # writes the 0600 seed, prints the root line
pia contract --sign-key release-key.seed dep.pia > dep.piai
pia build main.pia --trust-root release-key.pub   # root line: <key_id> <pubkey_hex>
PIA_TRUST_ROOTS=release-key.pub pia check main.pia
pia check main.pia --trust-revoke revocations.txt # lines: key <key_id> / hash <sha256>
```

Under `--strict`, a consumer with `require_signed` rejects contracts
without a verifiable signature (`E_TRUST_UNSIGNED_CONTRACT`).
