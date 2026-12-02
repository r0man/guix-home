# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working
with code in this repository.

## Overview

This repository contains GNU Guix Home configuration for managing user
environments across multiple systems. It uses Guix's declarative
configuration approach to manage packages, services, and dotfiles across
different machines (M1 MacBook and servers).  It also contains the
Guix System configuration of the MacBook.

## Architecture

### Module Organization

The codebase follows Guix's module structure under `modules/r0man/guix/`:

- **`home/services/`** - Home service types, one module per program
  (`btop.scm`, `emacs.scm`, `git.scm`, `niri.scm`, ...)
  - Each module exports `home-<name>-service-type` and its
    `home-<name>-configuration` record

- **`home/`** - Presets for service types that Guix provides
  (`bash.scm`, `channels.scm`, `desktop.scm`, `gpg.scm`, `msmtp.scm`,
  `pm.scm`, `sound.scm`, `ssh.scm`, `tmux.scm`, `xdg.scm`)
  - `packages.scm` defines the package lists `packages-base`,
    `packages-desktop` and `packages-aarch64`
  - `files/` subdirectory contains dotfiles and configuration files

- **`home/environments/`** - Complete `home-environment` declarations
  - `m1.scm` - M1 MacBook (aarch64, desktop)
  - `server.scm` - Headless servers
  - `container.scm` - Minimal environment for `guix home container`

- **`system/`** - `operating-system` declarations (`base.scm`,
  `desktop.scm`, `m1.scm`, `m1-test.scm`, `m1-runner-vm.scm`)

- **`system/services/`** - System service presets and service types

- **`deploy/`** - Machine lists for `guix deploy`

- **`secrets.scm`, `secrets/`** - SOPS-encrypted secrets

### Service Pattern

Home modules follow one of three patterns:

**1. Service Type Pattern** (the modules in `home/services/`):
```scheme
(define-module (r0man guix home services <name>)
  #:use-module (gnu home services ...)
  #:use-module (guix records)
  #:export (home-<name>-configuration
            home-<name>-service-type))

(define-record-type* <home-<name>-configuration>
  home-<name>-configuration make-home-<name>-configuration
  home-<name>-configuration?
  ...)

(define home-<name>-service-type
  (service-type
   (name 'home-<name>)
   (extensions ...)
   (default-value (home-<name>-configuration))
   (description "...")))
```

Home environments instantiate with: `(service home-<name>-service-type)`

**2. Preset Pattern** (most modules in `home/`): a configuration value
for a service type that Guix provides.
```scheme
(define-module (r0man guix home <name>)
  #:export (home-<name>-default-configuration))

(define home-<name>-default-configuration
  (home-<name>-configuration ...))
```

Home environments instantiate with:
`(service home-<name>-service-type home-<name>-default-configuration)`

**3. Service List Pattern** (for multi-service modules): a list of
services such as `home-tmux-services` in `home/tmux.scm`, or a
procedure returning one such as `make-home-dbus-services` in
`home/desktop.scm`.
```scheme
(define-module (r0man guix home <name>)
  #:export (home-<name>-services))

(define home-<name>-services
  (list (service ...) (service ...)))
```

Home environments in `home/environments/` compose services with
`append`:
- Use `(service home-<name>-service-type)` for service types
- Use `(service <upstream-service-type> <preset>)` for presets
- Use `home-<name>-services` or `(make-home-<name>-services)` directly
  for service lists

### Channel Dependencies

`modules/r0man/guix/channels.scm` defines the six channels the
configuration is built from (the `channels` list):
- `guix` - Official GNU Guix channel (pinned to a commit)
- `nonguix` - Non-free software (e.g., proprietary firmware)
- `asahi` - Asahi Linux packages for Apple Silicon
- `r0man-guix` - Personal package channel at github.com/r0man/guix-channel
- `sops-guix` - Services that decrypt SOPS secrets
- `r0man-home` - This repository

`.guix-channel` declares the four dependencies of this channel:
`asahi`, `nonguix`, `r0man-channel` and `sops-guix`.  `guix.scm` pins
the same four as packages for the development shell; bump a pin there
when `make` fails with "unbound variable" or "no code for module".

## Commands

### Building and Testing

Test configuration without applying changes:
```bash
guix home -L modules --dry-run reconfigure modules/r0man/guix/home/environments/m1.scm
```

Apply home environment configuration:
```bash
guix home -L modules reconfigure modules/r0man/guix/home/environments/m1.scm
```

Compile all modules, build the manual and run the unit tests:
```bash
guix shell -D -f guix.scm
./bootstrap && ./configure && make -j$(nproc) && make check
```

### Channel Management

Configure channels (one-time setup):
```bash
mkdir -p ~/.config/guix/
rm -f ~/.config/guix/channels.scm
ln -s "$(pwd)/modules/r0man/guix/channels.scm" ~/.config/guix/channels.scm
```

Update channels and packages (the channel file is a Guile module, hence
the option):
```bash
guix pull --unsafe-channel-evaluation
```

### Development

Search for packages:
```bash
guix search <package-name>
```

Check module imports and syntax:
```bash
guix repl -L modules
,use (r0man guix home packages)
```

## Key Implementation Details

### Package Lists

`home/packages.scm` exports three plain lists: `packages-base` (every
environment), `packages-desktop` (graphical environments) and
`packages-aarch64` (currently empty).  Each home environment appends
the lists it wants; there is no `packages-x86-64` list and no
architecture predicate in that module.

### Service Composition

Home environments use `append` to compose service lists from multiple
modules. The pattern allows modular service definitions while keeping
the environment files simple.

### File Management

Configuration files are managed via `local-file` in service definitions,
pointing to `files/` subdirectories. Files are symlinked into `$HOME`
during `guix home reconfigure`.

### Emacs Configuration

Emacs is managed through Guix packages (not package.el). The
configuration includes:
- ~180 Emacs packages declared in `home/services/emacs.scm`
  (`emacs-pgtk` is the Emacs package)
- Literate configuration in `home/files/emacs/init.el.org` and
  `home/files/emacs/early-init.el.org`, tangled at build time by
  `tangle-org-file` into `init.el` and `early-init.el`

## Manual

The reference manual is written in Texinfo, in the style of the GNU
Guix Reference Manual.  Its sources are in `doc/`:
`r0man-guix-home.texi` is the main file and includes one file per
chapter.  It is published at https://r0man.github.io/guix-home/ by
`.github/workflows/pages.yml`.

Build it (after `./bootstrap && ./configure`):
```bash
make -C doc info html
```

Rules:
- Every exported service type needs a `@defvar NAME` entry, and every
  exported configuration record a `@deftp {Data Type} NAME` entry with
  one `@item @code{FIELD}` line per field.  `make check` fails otherwise
  (`tests/r0man/guix/manual.scm`), and also when the manual documents a
  variable, record or field that no longer exists, or has a `@node`
  that is in no `@menu`.
- `makeinfo` must print no warnings.
- Follow the Guix manual's style: complete sentences, second person,
  two spaces after a period, `@cindex` entries at the start of a node,
  cross-references with `@xref`/`@pxref`.  See the "Building the
  Manual" section of the manual (`doc/contributing.texi`).

## Workflow Notes

When adding new services:
1. Create module in `modules/r0man/guix/home/services/<name>.scm`
2. Export `home-<name>-service-type` and `home-<name>-configuration`
3. Add the module to `SOURCES` in `Makefile.am` (and files it refers to
   with `local-file` to `NOCOMP_SOURCES`)
4. Add `(service home-<name>-service-type)` to the environments in
   `home/environments/*.scm`
5. Document it in `doc/home-services.texi` or
   `doc/home-services-desktop.texi`
6. Run dry-run and `make check` to validate
7. Apply with `guix home reconfigure`

When adding packages:
- Base packages (all systems): Add to `packages-base` in `packages.scm`
- Desktop packages: Add to `packages-desktop`
- aarch64-only packages: Add to `packages-aarch64`
- Service-specific: Add to the default of the service's `packages` field

## Beads Issue Tracker

This project uses **bd (beads)** for issue tracking. Run `bd prime` to see full workflow context and commands.

### Quick Reference

```bash
bd ready              # Find available work
bd show <id>          # View issue details
bd update <id> --claim  # Claim work
bd close <id>         # Complete work
```

### Rules

- Use `bd` for ALL task tracking — do NOT use TodoWrite, TaskCreate, or markdown TODO lists
- Run `bd prime` for detailed command reference and session close protocol
- Use `bd remember` for persistent knowledge — do NOT use MEMORY.md files

## Session Completion

**When ending a work session**, you MUST complete ALL steps below. Work is NOT complete until `git push` succeeds.

**MANDATORY WORKFLOW:**

1. **File issues for remaining work** - Create issues for anything that needs follow-up
2. **Run quality gates** (if code changed) - Tests, linters, builds
3. **Update issue status** - Close finished work, update in-progress items
4. **PUSH TO REMOTE** - This is MANDATORY:
   ```bash
   git pull --rebase
   bd dolt push
   git push
   git status  # MUST show "up to date with origin"
   ```
5. **Clean up** - Clear stashes, prune remote branches
6. **Verify** - All changes committed AND pushed
7. **Hand off** - Provide context for next session

**CRITICAL RULES:**
- Work is NOT complete until `git push` succeeds
- NEVER stop before pushing - that leaves work stranded locally
- NEVER say "ready to push when you are" - YOU must push
- If push fails, resolve and retry until it succeeds
