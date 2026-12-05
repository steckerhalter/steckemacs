# AGENTS.md — steckemacs

Single-file Emacs init (`steckemacs.el`, ~1300 lines) that installs and
byte-compiles packages straight from their Git repos via
[`quelpa2`](https://github.com/quelpa/quelpa2) instead of a package archive.
There is no build step for the config itself: "building" means loading it in
Emacs, which may install packages from the network as a side effect.

The repo is also the source of the user's live `~/.emacs` (symlinked), so treat
every edit as production config. Emacs **30.1** is required (file header and
README); CI pins 30.1.

## Layout

| Path | Purpose |
|---|---|
| `steckemacs.el` | the entire configuration |
| `Makefile` | `run` / `sandbox` / `batch` / `check` / `clean` |
| `.github/workflows/ci.yml` | loads the init on a clean Ubuntu runner |
| `README.md`, `screenshot.png` | user docs |

`.sandbox/` and `build/` are gitignored; nothing generated is committed, and
there is no `.elc` in the repo.

`steckemacs.el` is organized with outshine headings (`C-M-i` folds):
`;;; initialization`, `;;; settings`, `;;; key bindings`, `;;; functions`,
`;;; package configurations`. Under the last one, each package gets a
`;;;; name` block **in alphabetical order**, of the form:

```elisp
;;;; foo
(quelpa2 "https://github.com/owner/foo")
(require 'foo)
;; configuration
```

## Commands

```sh
make check     # CI parity: batch-load the init, exit non-zero on failure
make batch     # same load, logs to build/startup.log and prints elapsed time
make sandbox   # emacs -Q --init-directory=.sandbox ; fresh install of everything
make run        # emacs -Q -l steckemacs.el (uses the user's installed packages)
```

- **Loading is not a syntax check.** `make check`/`batch` run the real init:
  they touch the network (quelpa2, pvrecipe recipes) and write caches outside
  the repo (`~/.recentf`, `~/.emacs.d/ido.last`, company-statistics cache).
  On a machine with no packages installed, the first load takes minutes.
- For a fast, side-effect-free syntax check:
  `emacs -Q --batch --eval '(progn (find-file "steckemacs.el") (check-parens))'`
- `make sandbox` installs the full package set into `.sandbox/elpa` — slow and
  network-heavy; only run it when the task needs a clean-room install.
- There are **no unit tests**. CI is the test: a broken package spec or a
  malformed form fails the batch load. Green runs take ~1.5–2 min because the
  runner starts with no packages.

## quelpa2 spec rules (important)

`quelpa2` accepts three forms: a bare symbol (resolve via `Package-Origin`),
a URL string, or a VC spec list. The short form derives the package name from
the URL with `file-name-base`, so:

```elisp
(quelpa2 "https://github.com/dgutov/diff-hl")      ; -> package `diff-hl'
(quelpa2 '(company :url ".../company-mode"))       ; name != repo basename
(quelpa2 '(helm :url "..." :ignored-files ("test*")))
```

Use the **short form only when the repo basename equals the package name and no
keywords are needed**. Otherwise keep the plist. Reasons a spec must stay long:

- **Package name ≠ repo name** — `aggressive-indent` (repo
  `aggressive-indent-mode`), `company` (`company-mode`), `bash-completion`
  (`emacs-bash-completion`), `systemd` (`systemd-mode`),
  `ido-completing-read+` (`ido-completing-read-plus`; also takes
  `:ignored-files`).
- **Extra keywords** — `:ignored-files` (`helm`, `shell-switcher`,
  `smart-mode-line`, `yaml-mode`, `writeroom-mode`, `ido-completing-read+`),
  `:lisp-dir` (`pdf-tools`), `:update` (`pvrecipe`, always upgraded).

Do not "clean up" those twelve entries. Repos ending in `.el`
(`highlight-symbol.el`, `multiple-cursors.el`, …) are fine in short form
because `file-name-base` drops the extension.

Update policy: `quelpa2-update-p` is `nil`, so startup never upgrades installed
packages; pass `:update t` in a spec to upgrade that one. `pvrecipe` is
installed with `:update t` before `quelpa2-use-pvrecipe` is enabled, because a
stale copy translates MELPA recipes incorrectly.

To check what a URL form resolves to, load quelpa2 and ask it:

```sh
emacs -Q --batch -L ~/code/quelpa2 -l quelpa2 \
  --eval '(princ (car (quelpa2--normalize-spec "https://github.com/owner/repo")))'
```

## Gotchas

- **magit is installed with `package-install` on purpose.** With `package-vc`
  its package desc gets version 0, so Emacs 30's built-in magit wins. The
  comment in the file says so; don't convert it to `quelpa2`.
- **Customize is redirected.** `custom-file` is
  `~/.emacs.d/custom-file.el` and is loaded with `noerror`; the optional
  `~/.user.el` is loaded too. Personal settings belong `setq`/`setq-default`
  in `steckemacs.el`, not in `custom-set-variables` blocks.
- **`dsh-emacs`** (`;;;; dsh-emacs` block) integrates the DSH GUI: it sets
  `dsh-emacs-base-url`, disables auto-start, binds `RET` to send and `S-RET`
  to newline, and feeds the current `dsh-web.service` journal token to
  dsh-emacs (`dsh-emacs-server-auth-token` plus advices on
  `dsh-emacs--server-auth-token` and `dsh-emacs-connect`). It is deliberate;
  don't remove the bindings or advices as redundant.
- **Sandboxed/read-only `$HOME`** produces "read-only file system" warnings and
  errors inside `kill-emacs-hook` from `make batch` (`ido.last`,
  company-statistics cache). The load still exits 0; this is an environment
  limitation, not a config bug.
- The user may be running an Emacs daemon. Don't kill or restart it, and don't
  edit files under `~/.emacs.d` (packages, caches) by hand.
- `load-prefer-newer` is set at the top of the file.

## Style

- **No commits without explicit instruction.** AI is prohibited from committing
  unless explicitly instructed by the user.
- Elisp with `lexical-binding: t`; standard 2-space body indent; file ends with
  `;;; steckemacs.el ends here`.
- Keep package blocks alphabetical, lowercase, and minimal — spec, `require`,
  then only the settings that are actually wanted.
- Changes should stay focused: no reindenting or reordering of unrelated code.
- Commit messages are short, lowercase, and unprefixed, e.g.
  `use short notation for installs`, `add speed command to refile to any file`.
- After editing a package spec, run the paren check above; mention the CI
  implication (fresh-runner install) in the summary when a package is added or
  removed.
