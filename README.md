# My emacs config

Originally based on [Sean Miller](https://github.com/smiller/.emacs.d)'s emacs config

With some additions from [Setting up Emacs as Ruby development environment on OSX](http://crypt.codemancers.com/posts/2013-09-26-setting-up-emacs-as-development-environment-on-osx/?utm_source=rubyweekly&utm_medium=email)

And a few pieces stolen directly and indirectly from [Ryan Davis](https://github.com/zenspider)

And mostly rewritten by me at this point. ;-)

Ruby (+ ERB), Go, TypeScript/JavaScript (+ React), and Vue all get tree-sitter
major modes and LSP (via `eglot`) out of the box.

# Prerequisites

## Emacs

Emacs 29 or later (tested on 30.x). Tree-sitter and `eglot` are both built
in, so no extra elisp packages are needed for either.

You'll also need a C compiler on your `PATH` (Xcode Command Line Tools on
macOS: `xcode-select --install`) — Emacs uses it to build the tree-sitter
grammars the first time you launch.

## mise

Language runtimes are managed with [mise](https://mise.jdx.dev/). Register
them **globally** (`~/.config/mise/config.toml`), not in a project-local
`mise.toml` — a project-local config only activates while your shell's cwd
is inside that project, which breaks things like Emacs's own LSP client
that has no reason to run from inside a specific project directory.

```toml
[tools]
go = "latest"
ruby = "latest"
node = "latest"
```

Emacs itself doesn't inherit your shell's `PATH` when launched from the
Dock/Finder, so `init.el` uses
[exec-path-from-shell](https://github.com/purcell/exec-path-from-shell) to
pull it in from your login shell (where mise's `eval "$(mise activate zsh)"`
hook has already run) — as long as `mise activate` is wired up in your
`.zshrc`/`.zprofile`, this is automatic.

## Language servers

Install these with mise's tools already on your `PATH`:

```
gem install ruby-lsp
npm install -g typescript-language-server typescript @vue/language-server
```

`gopls` comes from `go`'s own toolchain — running `go install
golang.org/x/tools/gopls@latest`, or just having a recent Go via mise, is
enough; nothing else to install.

None of these need to be added to a project's `Gemfile`/`package.json`/
`go.mod` — they're standalone tools that inspect whatever project you point
Emacs at, not project dependencies. The one nuance: `typescript-language-server`
and `vue-language-server` prefer a project's own `node_modules/typescript`
when present, falling back to the global one otherwise.

## Clone this repo

```
git clone https://github.com/elight/.emacs.d.git ~/.emacs.d
```

## First launch

Just start Emacs. `init.el` installs any missing elisp packages (GNU ELPA +
MELPA) and compiles any missing tree-sitter grammars automatically — this
takes a little while the very first time, then never again.

# Language support

| Language              | Major mode                         | LSP server                  |
|------------------------|------------------------------------|------------------------------|
| Ruby                   | `ruby-ts-mode`                     | `ruby-lsp`                   |
| ERB                    | `web-mode`                         | —                             |
| Go                     | `go-ts-mode`                       | `gopls`                       |
| TypeScript             | `typescript-ts-mode`               | `typescript-language-server` |
| JavaScript             | `js-ts-mode`                       | `typescript-language-server` |
| JSX / TSX / React      | `tsx-ts-mode`                      | `typescript-language-server` |
| Vue                    | `vue-mode`                         | `vue-language-server` (Volar)|

LSP features (`M-.` to jump to a definition, inline diagnostics,
completion, etc.) come from `eglot`, which starts automatically when you
open a file in one of these modes.

# Some basic tips

## Finding files ([Projectile](https://github.com/bbatsov/projectile))

*C-x p* brings up a file chooser

*C-u C-u C-x p* invalidates Projectile's cache and then brings up the file chooser. You'll want to do this after you delete or create a new file.

## [Multi-term](http://www.emacswiki.org/emacs/download/multi-term.el) (Thanks, Avdi!)

*C-x m* spawns a terminal in your current window

Scrolling behaves basically the same as scrolling in a normal emacs Window

## Window numbering (Thanks, Sean!)

*C-x 3* creates a vertical window split

*C-x 2* creates a horizontal window split

Windows are numbered! See the first character in the bottom left!

*M-window_number_here* jumps you to the numbered window

## Searching

*M-x ag* prompts for a search term and a search directory

Move the cursor to the desired result, hit return, and enjoy the navigational awesomeness
