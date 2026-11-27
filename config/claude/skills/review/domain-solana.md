# Domain: Solana

## Tooling

Run the **raw-input grep** over the changed Rust files:

```
rg -n 'invoke(_signed)?|CpiContext::new|new_with_signer|remaining_accounts|Instructions|load_(current_index|instruction_at)_checked|get_instruction_relative|ed25519|secp256(k1|r1)|UncheckedAccount|AccountInfo|try_from_unchecked|try_from_slice|try_borrow(_mut)?_data|init(_if_needed)?|close\s*=|realloc|resize|\bdup\b|Migration<|LazyAccount|get_stack_height|create_program_address|bump\s*=|lamports|\.round\(|as u(8|16|32|64)|new_unchecked|repr\(C\)|allow\(clippy::(arithmetic|as_conversions|cast)|[Cc]aller must|#\[account\(mut\)\]|token::transfer\b|transfer_checked|token_interface|\.amount\b|\.reload\(\)|is_signer|is_writable|owned_by|unsafe|as_ptr|transmute|from_bytes'
```

`cargo geiger` when installed, for `unsafe` blocks.

The scout also records, per changed crate, whether `[profile.release]` sets `overflow-checks = true` and whether `[lints.clippy]` or the crate root denies `arithmetic_side_effects`, `as_conversions`, and `wildcard_enum_match_arm`. A crate that lacks one of these is a low tooling hit, and its fix is the missing `deny` or profile line: without `wildcard_enum_match_arm`, a variant added later falls into an existing `_ =>` arm unseen.

The program's own tests are tooling too, as `forge test` is for EVM: `cargo test` for the unit tests, and `anchor test` (or `cargo test-sbf`, or the repo's LiteSVM, Mollusk, or Surfpool script, whichever the manifest or `Anchor.toml` names) for the instruction tests. When `trident-tests/` exists, `trident fuzz run` is tooling too. When no CI check already runs them, they are test runs per `scout.md`.
