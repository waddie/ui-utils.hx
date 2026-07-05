# ui-utils.hx

Shared UI functions for my Helix plug-ins ([juju](https://github.com/waddie/juju),
[nrepl.hx](https://github.com/waddie/nrepl.hx)): overlay geometry, frame and
row drawing, key-event predicates, scroll math, a scrollable overlay-view
shell, a transient menu, and a filterable list picker, built on top of Steel’s
`helix/components`.

There are some `/examples`, but for real world use check the plug-ins above.

Probably vendor this if you want to use it in a plug-in of your own: high
likelihood of breaking changes, at least until Steel is in a stable Helix
release.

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

There is no library-level mutable state: styles and overlay scale are passed per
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
