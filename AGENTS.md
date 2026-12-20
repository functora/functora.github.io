# Functional Programming and Rust

- Write strictly functional, expression-oriented Rust. Prioritize immutability, correctness, composability, and efficiency.
- Prefer `const`, immutable bindings, iterators, combinators, chaining, piping, and `?`. Avoid `mut`, loops, explicit `return`, unnecessary nesting, redundant variables, clones, allocations, and intermediate collections.
- Prefer `&str` over `String`, standard library over dependencies, and zero-cost abstractions. Add dependencies only when necessary.
- Keep functions and types small and focused. Prefer generics over custom traits. Introduce traits and macros only when essential.
- Prefer algebraic data types over flags and loosely related fields. Make invalid states unrepresentable and transitions explicit. Avoid scalar and boolean blindness: use domain newtypes, finite enums, and dimensional types instead of raw strings, numbers, and booleans.
- Prefer `functora-tagged` refined newtypes to validate invariants once and preserve them through the type system. Prefer flat composite refinements.
- Match closed enums exhaustively. Never use wildcard (`_`) arms for closed enums.
- Implement conversions only when exactly one unambiguous, correct conversion exists; otherwise use named conversion functions.
- Production code MUST be panic-free: avoid `panic!`, `unreachable!`, `todo!`, `unimplemented!`, `unwrap()`, and `expect()`. Use precise typed error enums, preserve original source errors, and propagate using `?` whenever `From` exists. Never stringify or discard errors.
- Derive traits whenever possible. Use thin newtypes when foreign-type coherence requires custom implementations.
- Avoid global mutable state, hidden blocking, unbounded concurrency, resource leaks, races, and deadlocks. Every task, thread, process, and resource needs explicit ownership, bounded lifetime, and deterministic cleanup.
- Preserve existing architecture, public APIs, serialization formats, and user changes. Study relevant code and tests before editing. Prefer minimal targeted changes over broad refactoring.

# Tests, Lints and Validation

- For bug fixes, first write a regression test that fails before the fix. Test new behavior, edge cases, errors, and public contracts. Prefer deterministic property-based tests for invariants and roundtrips. Put tests in `./tests`.
- Every crate MUST use this exact lint configuration:

```toml
[lints.rust]
unused_results = "warn"
[lints.clippy]
pedantic = "warn"
# strict
or_fun_call = "warn"
must_use_unit = "warn"
ignored_unit_patterns = "warn"
let_underscore_must_use = "warn"
map_unwrap_or = "warn"
unwrap_used = "warn"
expect_used = "warn"
shadow_same = "warn"
shadow_reuse = "warn"
shadow_unrelated = "warn"
# relaxed
similar_names = { level = "allow", priority = 1 }
too_many_lines = { level = "allow", priority = 1 }
wildcard_imports = { level = "allow", priority = 1 }
missing_errors_doc = { level = "allow", priority = 1 }
semicolon_if_nothing_returned = { level = "allow", priority = 1 }
```

- Keep lint configuration identical across crates. Never suppress or weaken lints through attributes or other configuration, except narrowly for unavoidable third-party macro issues.
- Run relevant checks inside Nix, from the relevant manifest directory:

```sh
cargo clippy --all-features --all-targets
cargo test --all-features --all-targets
cargo tarpaulin --all-features --engine llvm -o Lcov
nix develop -c cargo-audit audit --file Cargo.lock
nix develop -c cargo-deny check
```

- Use flake-provided `cargo-audit` and `cargo-deny`, never global installations. Audit vulnerabilities, licenses, duplicate versions, dependency sources, and yanked packages. Never ignore real vulnerabilities. Inspect dependency trees before changes, review upgrade changelogs and new licenses, and synchronize affected lockfiles.
- Relevant checks must pass without warnings or errors. Run `cargo fmt` as the final code operation. Verify the diff contains only intended changes.

# Nix and Sandbox

- Nix flakes are the single source of truth for all tools, compilers, SDKs, libraries, and dependencies. Declare and pin everything in `flake.nix` and `flake.lock`. Never install globally or rely on host tools. Synchronize language lockfiles.
- Prefer explicit, statically inspectable Nix dependencies that can be verified during evaluation or build. Reference derivations directly at their point of use instead of relying on implicit dependencies, ambient `PATH`, or indirect runtime environments.
- In `pkgs.writeShellApplication`, invoke every external executable using its explicit store path, e.g. `"${pkgs.mpv}/bin/mpv"`. Do not put its package in `runtimeInputs` just to make a bare command such as `mpv` available. This makes the executable's provider and dependency explicit at the call site and avoids unnecessary or unused runtime inputs.
- Use `runtimeInputs` only when PATH-based command lookup is genuinely required. Keep it minimal and justify non-obvious entries. Prefer direct store-path references whenever possible.
- Use `nix develop` or `nix develop -c <command>` for development and validation. Run project commands from their manifest directories. Declare reusable commands and cross-compilation targets in the flake.
- The agent runs inside the nixpak/bubblewrap sandbox.
- `/nix/store` is a read-only host-store bind. There is no host daemon or `/nix/var/nix`. Writable persistent state belongs under `$HOME`.
- Inside the sandbox, use `nix develop --command <cmd>`. Do not rely on direnv, `use_flake`, or `nix print-dev-env`; their paths may reference unavailable store paths. Nix uses a rootless store under `$HOME/.local/share/nix/root`.
- Keep temporary files and experiments under `/tmp`, not the repository. Clean generated artifacts.

# Git and External Boundaries

- Git history, refs, index, remotes, and user work are read-only. Never commit, push, pull, fetch, reset, checkout, switch, restore, stash, merge, rebase, revert, or otherwise mutate Git state. Use inspection commands only. Leave changes unstaged and uncommitted.
- Never publish, upload, deploy, release, or perform remote writes. Prepare releases locally and provide commands for the user to execute manually. When remote behavior is uncertain, do not run the command.
- Never discard or overwrite unrelated user changes.
