# AoC 2026 — Rust

One Cargo package (`aoc2026`), one binary per day.

## Layout

```
AoC2026/rust/
├── Cargo.toml
├── src/bin/
│   ├── day1.rs
│   ├── day2.rs
│   └── ...
└── inputs/
    ├── day1.txt
    └── ...
```

## Conventions

- **Day files:** `src/bin/dayN.rs`, no zero padding (`day1.rs`, `day12.rs`).
  Cargo picks up every file in `src/bin/` as its own binary named `dayN`, so there is
  nothing to register in `Cargo.toml`.
- **Inputs:** `inputs/dayN.txt`, read with `std::fs::read_to_string("inputs/dayN.txt")`
  (paths are relative to this folder, which is where `cargo` and the VS Code tasks run).
  `*.txt` is gitignored, so puzzle inputs are never committed.
- **Tests:** put the puzzle's example in a `#[cfg(test)] mod tests` at the bottom of the
  day file.

## Running

From `AoC2026/rust`:

```bash
cargo run --release --bin day1
```

```bash
cargo test --bin day1
```

Or in VS Code: **Run Task → Run Rust Day / Test Rust Day** and enter the day number.
