# ~/.emacs.d

English | [简体中文](README.zh-CN.md) | [日本語](README.ja.md)

My personal Emacs configuration for macOS. I run Emacs as a daemon and connect with emacsclient, either from a terminal (Ghostty or iTerm2) or from a GUI frame. Day to day it's mostly front-end work (TypeScript, Vue, the web in general) and Chinese input.

## Layout

```
.
├── early-init.el        Runs first: native-comp deployment target, GC off during startup
├── init.el              Entry point: package archives, use-package, small global tweaks, then loads config/
├── custom.el            Written by Custom; don't edit by hand
├── config/              Configuration, one module per area
├── bin/                 Shell scripts (connecting to the server, building the dictionary, ...)
├── pyim/                Input method dictionaries and the blocklist
├── snippets/            yasnippet snippets (JS / TS / TSX / Vue / Org)
└── test/                ERT tests
```

### config/

`init.el` loads these in order:

| Module | What's in it |
| --- | --- |
| `pkg-basic.el` | Basics: font size switching, focusing new frames, isearch, exec-path-from-shell |
| `pkg-global.el` | General editing: counsel/ivy, amx, rg + wgrep, avy, multiple-cursors, vundo + undo-fu-session, ace-window, clipboard (xclip / clipetty), kkp keyboard protocol, elfeed, and more |
| `pkg-dired.el` | dired and dired-sidebar |
| `pkg-dev.el` | Development: treesit-auto (with the Vue grammar and a cache for its readiness check), projectile, magit, git-gutter, yasnippet, expand-region, dap-mode, ediff, and more. Also loads `pkg-web` and `pkg-lsp` |
| `pkg-web.el` | Front end: web-mode, vue-ts-mode, json-ts-mode, emmet, prettier, flycheck, lsp-tailwindcss, reformatter |
| `pkg-lsp.el` | Completion and LSP: corfu, orderless, lsp-mode, lsp-ui |
| `pkg-center-block.el` | `M-o` centers the code block around point in the window and briefly highlights it (uses tree-sitter when available) |
| `pkg-theme.el` | zenburn theme |
| `pkg-input.el` | pyim Chinese input; see below |
| `pkg-terminal.el` | Terminal Emacs with Ghostty / iTerm2: hands the Command key to Emacs as Meta, makes the cursor and background follow the theme, and implements the editor mode behind `ec --as-editor` |
| `pkg-lang.el` | Modes for Markdown, Dockerfile, YAML, CSV, etc. |
| `pkg-org.el` | org-mode settings (currently commented out in `init.el`) |

### bin/

| Script | What it does |
| --- | --- |
| `eds [name]` | Starts an Emacs daemon (name defaults to `server`). Does nothing if it's already running |
| `ec [@name] [file ...]` | Connects to the server from the current terminal, starting it first if needed |
| `eca` | Symlink to `ec`, same as `ec --as-editor`. Meant for `$EDITOR` / `$VISUAL` (git commit, Ctrl+G in Claude Code, ...): `C-c C-c` saves and returns, `C-c C-k` discards and returns |
| `ecg [@name] [file ...]` | Connects to the server in a GUI frame |
| `make-ec-app [path]` | Builds "Emacs Client.app", a thin AppleScript wrapper around `ecg`. Click it, or drop files on it. Rebuild it if you move `~/.emacs.d` |
| `rime-ice-to-pyim.py` | Converts the rime-ice dictionary to pyim's format; see below |

All scripts expect Emacs at `/Applications/Emacs.app`.

## Chinese input (pyim)

Everything lives in `config/pkg-input.el`:

- Microsoft Shuangpin, no fuzzy pinyin, no prefix completion, 5 candidates per page on a single line
- The cursor color shows the state: theme color means pyim is off, blue means pyim is on but typing English, green means typing Chinese
- Whether you get Chinese or English depends only on the character before point
- Blocklist: words you delete by hand are saved to `pyim/blocked-words.el` and never show up as candidates again
- Undoing a new word: if pyim just learned a word from your selection, pressing a delete key within 2 seconds takes it back
- `M-j` converts the pinyin before point into Chinese (`M-i` inside swiper)

What's in `pyim/`:

| File | Purpose | Committed? |
| --- | --- | --- |
| `mine.pyim` | My hand-written dictionary | Yes |
| `blocked-words.el` | The blocklist, maintained by `pkg-input.el` | Yes |
| `rime-ice.pyim` | Main dictionary, generated from rime-ice | No (`.gitignore`) |
| `dcache/` | pyim's dictionary cache and personal word frequencies | No (`.gitignore`) |

### Generating rime-ice.pyim

`pyim/rime-ice.pyim` is built by `bin/rime-ice-to-pyim.py` from the `cn_dicts` of [rime-ice](https://github.com/iDvel/rime-ice). The rime-ice data is GPL-3.0, so the file is generated locally and never committed. Without it, pyim falls back to `pyim-basedict`, so a fresh clone can still type Chinese right away.

The script needs nothing beyond the Python 3 standard library.

**Option 1: from inside Emacs (recommended)**

```
M-x my/pyim-use-rime-ice
```

This runs the script in the background and logs to the `*rime-ice-to-pyim*` buffer. When it finishes, the running Emacs switches to the rime-ice dictionary and rebuilds its cache in the background; give it a few seconds. From then on Emacs picks the file up automatically at startup. Run the same command again whenever you want to update the dictionary.

Each daemon switches on its own. If you run the command in one daemon, restart the others or run it in each of them.

**Option 2: from the command line**

```sh
# Download the 8105, base and ext dictionaries from GitHub and write pyim/rime-ice.pyim
python3 bin/rime-ice-to-pyim.py

# Use a cn_dicts directory you already have (containing *.dict.yaml); no network needed
python3 bin/rime-ice-to-pyim.py --src ~/path/to/rime-ice/cn_dicts

# Choose which dictionaries to merge, e.g. add the 41448 character table
python3 bin/rime-ice-to-pyim.py --dicts 8105 41448 base ext

# Write somewhere else
python3 bin/rime-ice-to-pyim.py -o /path/to/out.pyim
```

After generating it this way, restart Emacs (or run `M-x my/pyim-use-rime-ice` once) to switch over.

**How the conversion works**

- By default it merges three dictionaries: `8105` (the standard list of common characters), `base` (core words) and `ext` (extended words)
- A rime line is "word TAB space-separated pinyin TAB weight". It becomes a pyim line: "pinyin joined with `-`, then word1 word2 ..."
- Words under the same pinyin are sorted by weight, highest first, and pyim offers candidates in that order. If a word appears in several dictionaries, the highest weight wins
- Dictionaries without a pinyin column (such as `tencent`) are skipped, as are lines whose pinyin isn't plain lowercase letters and lines whose word contains a space
- Output goes to `rime-ice.pyim.tmp` first and replaces the real file only once it's complete, so a failed run leaves the old dictionary intact

The result is about 24 MB and 780,000 lines. The second line of the header records which dictionaries were used:

```
;; -*- coding: utf-8-unix; -*-
;; 由 bin/rime-ice-to-pyim.py 从雾凇拼音生成，词库：8105 base ext
a 啊 阿 吖 锕 腌 呵 嗄
a-a 啊啊
...
```

## Tests

`test/pyim-test.el` covers the pyim customizations in `pkg-input.el`. It uses a tiny fake dictionary and never touches `pyim/dcache`, so your personal dictionary is safe:

```sh
/Applications/Emacs.app/Contents/MacOS/Emacs --batch -l test/pyim-test.el -f ert-run-tests-batch-and-exit
```
