# ◆ kanflow

[![CI](https://github.com/birthdates/kanflow/actions/workflows/ci.yml/badge.svg)](https://github.com/birthdates/kanflow/actions/workflows/ci.yml)
[![License: GPL-3.0](https://img.shields.io/badge/License-GPLv3-blue.svg)](LICENSE)
[![Haskell](https://img.shields.io/badge/Haskell-GHC%209.14-purple.svg)](https://www.haskell.org/)
[![Dependencies](https://img.shields.io/badge/Hackage%20deps-0-brightgreen.svg)](#)

A fast, zero-dependency, keyboard-driven **terminal Kanban board and workflow manager** written in pure Haskell using only GHC boot libraries.

```text
  ◆ KANFLOW  Kanflow Engineering Board   [dracula]   9 cards  •  2 done (22%)  •  CRIT:1 HIGH:3 MED:4 LOW:1

┌ Backlog (3)                ┐ ┌ In Progress (2)            ┐ ┌ Review (2)                 ┐ ┌ Done (2)                   ┐
│#1 [MED] Plugin hook API    │ │#4 [HIGH] Zero-dep JSON par…│ │#6 [HIGH] Undo/Redo history…│ │#8 [HIGH] Core algebraic da…│
│#2 [LOW] SQLite optional ba…│ │#5 [MED] Theme hot-switching│ │#7 [MED] Markdown exporter  │ │#9 [CRIT] GPL-3.0 licensing…│
│#3 [MED] Mouse click select…│ │                            │ │                            │ │                            │
└────────────────────────────┘ └────────────────────────────┘ └────────────────────────────┘ └────────────────────────────┘

  Ready  •  Press ? for shortcuts
  [h/j/k/l] Move  [H/L] Shift Card  [a] Add  [e] Edit  [d] Del  [p] Priority  [/] Search  [t] Theme  [u/U] Undo/Redo  [?] Help  [q] Quit
```

## Why I built this

Most terminal Kanban tools pull in dozens of external dependencies, break across GHC upgrades, or start with a blank screen requiring manual setup. **kanflow** was built to be an instant, self-contained evolution of minimalist terminal Kanban boards:

- **Zero Hackage dependencies** — builds in seconds using only GHC boot libraries (`base`, `containers`, `directory`, `filepath`, `time`, `unix`, `deepseq`).
- **Alive on first launch** — seeds a realistic engineering demo board automatically on first run.
- **Tactile keyboard UX** — vim/arrow navigation, shift-move cards across columns, 50-step undo/redo, live search filtering, 4 hot-swappable color themes, and a `?` help overlay.
- **Scriptable CLI** — manage cards from shell scripts or CI pipelines with `list`, `add`, `move`, `stats`, `export`, and `bench`.

## Features

| Feature | Description |
| :--- | :--- |
| **Interactive ANSI TUI** | Alternate screen buffer, 256-color rendering, box-drawing columns, responsive selection highlight |
| **Zero-dep JSON Store** | Strict RFC 8259 parser & serializer with human-readable error messages (`~/.config/kanflow/board.json`) |
| **Undo / Redo** | 50-step immutable snapshot history (`u` to undo, `U` or `Ctrl+r` to redo) |
| **4 Built-in Themes** | Hot-switch between `dracula`, `nord`, `gruvbox`, and `solarized` (`t`) |
| **Live Search Filter** | Filter across titles, descriptions, tags, IDs, and priorities (`/`) |
| **Priority Cycling** | Rotate cards through `LOW → MED → HIGH → CRIT` (`p`) |
| **Markdown Export** | One-key export (`x`) or `kanflow export` to stdout |
| **CLI Subcommands** | `list`, `add`, `move`, `stats`, `export`, `preview`, `bench` |
| **Clean Error Handling** | Every invalid input produces a readable error message, never a raw stack trace |

## Quick Start

```bash
# Clone and run immediately (builds in seconds, zero Hackage deps)
git clone https://github.com/birthdates/kanflow.git
cd kanflow
make run
```

Or use the CLI commands directly:

```bash
make demo      # Launch TUI with in-memory demo board
make test      # Run full test suite (27 assertions)
make bench     # Run reproducible benchmarks
make preview   # Render a single ANSI frame
```

## Keyboard Shortcuts

| Key | Action |
| :--- | :--- |
| `h` / `l` or `←` / `→` | Switch column |
| `j` / `k` or `↓` / `↑` | Select card |
| `H` / `L` or `Shift+←/→` | Move selected card left / right |
| `a` | Add a new card to the current column |
| `e` | Edit the selected card's title |
| `d` | Delete selected card (with confirmation) |
| `p` | Cycle card priority (`LOW → MED → HIGH → CRIT`) |
| `/` | Live search/filter (`Esc` to clear) |
| `t` | Cycle color theme |
| `u` / `U` (`Ctrl+r`) | Undo / Redo last mutation |
| `x` | Export board to `kanflow-export.md` |
| `?` | Toggle help overlay |
| `q` | Save and quit |

## Benchmarks

Run `make bench` (`kanflow bench`) to reproduce locally. Measured on Apple Silicon (GHC 9.14.1, `-O1`):

| Benchmark | Measured Result |
| :--- | :--- |
| Build 500 cards (pure state updates) | `0.99 ms` |
| Encode JSON (`97,745` bytes) | `41.76 ms` |
| Decode JSON (`×100` iterations) | `4.32 ms` (`0.04 ms/op`) |

## License

Licensed under the **GNU General Public License v3.0 (GPL-3.0)**. See [LICENSE](LICENSE) for full details.
