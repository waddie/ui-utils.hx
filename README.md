# ui-utils.hx

Shared UI functions for my Helix plug-ins ([juju](https://github.com/waddie/juju),
[nrepl.hx](https://github.com/waddie/nrepl.hx)): overlay geometry, frame and
row drawing, key-event predicates, scroll math, a scrollable overlay-view
shell, a transient menu, and a filterable list picker, all built on Steel’s
`helix/components`.

Not a plugin: there is nothing to require from `init.scm`.

## Installation

Plugins declare it as a forge dependency in their `cog.scm`:

```scheme
(define dependencies
  '((#:name "ui-utils.hx"
     #:git-url "https://github.com/waddie/ui-utils.hx")))
```

Forge installs it to `~/.steel/cogs/ui-utils.hx/` alongside the plugin. For a
manual install from a checkout:

```sh
./install.sh
```

Forge skips already-installed packages, so to update an existing install run
`forge pkg install --force`, or re-run `install.sh`. One installed copy serves
every plugin that depends on it; upgrade dependent plugins together.

## Consuming from a plugin

```scheme
(require "ui-utils.hx/strings.scm")
(require "ui-utils.hx/keys.scm")
```

Modules are documented in their headers. The pure modules (`strings`, `scroll`,
`geometry`, `keys`, `nav`, `selection`, `menu-model`, `picker-model`) have no
Helix dependencies; the drawing and component modules (`style`, `draw`,
`overlay-view`, `menu`, `picker`) require `helix/components` and only load
inside Helix.

There is no library-level mutable state: plugins sharing the one Steel VM in
Helix must not affect each other, so styles and overlay scale are passed per
call (a `tag->style` function, an `#:overlay-scale` thunk).

## Development

```sh
./tests/run.sh
```

Runs the headless unit tests for the pure modules (`steel` on PATH, run from
the repo root). Drawing and component modules cannot load outside Helix and
are verified live.

## License

Copyright © 2026 Tom Waddington

Distributed under the MIT License. See LICENSE file for details.
