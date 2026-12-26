# The agents-exe website

A [Kitchen-Sink](https://kitchensink-tech.github.io/) site, the same shape as
[tramaj's](https://github.com/lucasdicioccio/tramaj/tree/main/website) and
[salmon's](https://github.com/lucasdicioccio/salmon/tree/master/website). A
page is a `.cmark` file split into *sections* (content, metadata, CSS);
Kitchen-Sink assembles them into a static site.

- `src/` — the source: `kitchen-sink.json` (site config), the hand-written
  pages (`index.cmark`, `getting-started.cmark`, the hubs `docs.cmark`,
  `howtos.cmark`, `reference.cmark` and `log.cmark`, the articles
  `article-*.cmark`, `comparison.cmark`, `agent-harnesses.cmark`,
  `demo.cmark`, `budget-monitor.cmark`, `about.cmark`, `sponsors.cmark`, the log article `session-sandboxes-design.cmark`,
  `llms.txt`), the layout pages (`topics`, `hashtags`, `glossary`) and the
  CSS/JS they reference.
- `scripts/` — `sync-repo-docs.sh` regenerates the mirrored pages
  (`docs-*.cmark` from `documentation/`, `specs-*.cmark` and `specs.cmark` from
  `todos/`, `commands.cmark` from the README's command reference);
  `mirror.py` and `md_tables_to_html.py` are what it runs. Those outputs are
  gitignored: the repository's markdown is the source of truth, the site is
  a view of it. `publish.sh` then runs `add_sponsors_link.py`, which puts the
  Sponsors link in every produced page's top navigation (the dev server does
  not show it).
- `www/` — the dev server's output directory (gitignored). The published
  site is produced into the repository's `docs/`, which GitHub Pages serves
  from `main` (`scripts/publish.sh`).

## The sidebar

Pages with the `documentation` layout are listed in the sidebar, by
`group`, then `order` (their `build-info.json`). The groups, in order:
Start here (below 100), Articles (1xx), How-tos (2xx), Reference (3xx),
Log (5xx), Developer notes (7xx), Design specs (8xx). The hand-written
pages set theirs; `scripts/sync-repo-docs.sh` sets the mirrored pages'
(`doc_place` there), so a new file under `documentation/` lands in
Reference until it is given a place.

## Diagrams and generated listings

Diagrams are [graphviz](https://graphviz.org/) `.dot` files in `src/`
(`architecture-layers`, `agent-tree`, `session-lifecycle`, `async-tool-call`,
`server-overview`, `module-docs-graph`, `session-sandbox`, `serve-session`). `kitchen-sink produce`/`serve` renders
each to `/gen/images/<name>.dot.png`, which the pages reference. The hand-written
pages embed theirs directly; `scripts/sync-repo-docs.sh` adds one under the
title of the mirrored pages it belongs to (`figure_of` there). The PNGs are
produce output; the `.dot` files are the source.

The command reference links the exact `--help` text of each command, produced
by `=generator:cmd.json` sections that run the binary at produce time and
publish the output under `/gen/out/commands.cmark__help-<command>.txt`, so it
cannot drift from the code.

**Producing the site therefore requires `graphviz` (`dot`) and an
`agents-exe` executable on the `PATH`**, on top of `kitchen-sink`.

## Regenerate and preview

```sh
./website/scripts/sync-repo-docs.sh
kitchen-sink serve --srcDir website/src --outDir website/www --servMode DEV --httpPort 7655
```

Then open http://localhost:7655/. The dev server rebuilds on file changes
under `src/`; re-run the sync script after editing anything under
`documentation/`, `todos/` or the README.

To publish, produce the site into `docs/` and commit it:

```sh
./website/scripts/publish.sh    # sync, then kitchen-sink produce --srcDir website/src --outDir docs
```

`kitchen-sink.json`'s `basePath` is `/agents-exe`, so every absolute `/x.html`
link and every CSS import (through `$ctx.pathPrefix`) resolves under
`https://lucasdicioccio.github.io/agents-exe/`.

## Learn more

- [Features](https://kitchensink-tech.github.io/features.html) — what
  Kitchen-Sink can do.
- [Sections](https://kitchensink-tech.github.io/sections.html) — the
  section format used inside each `.cmark` file.
