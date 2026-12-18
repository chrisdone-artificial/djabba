# djabba

djabba keeps a SQLite store of **cells** (one declaration each) and
**blobs** (content-addressed, Merkle-linked). It **realizes** cells into
blobs by running locked-down *inferior* Claude Code agents.

* The **host MCP** (`djabba host-mcp`) is for humans to direct djabba.
* The **hermetic MCP** (`djabba hermetic-mcp`) is started by djabba, once per
  inferior agent run, and is the only thing that agent can see.

## Setup

```sh
direnv allow        # or: nix develop
cabal build
cabal test
nix build           # ./result/bin/djabba (finds the pinned `claude` if none is on PATH)
```

The dev shell provides GHC, cabal, HLS, sqlite, `tsc`, `esbuild`, Node and
`claude` (from `github:sadjow/claude-code-nix`). Its GHC also has `warp`,
`wai` and `http-types`, for Haskell cells to import.

To use the host MCP from your own Claude Code session:

```sh
claude mcp add djabba -- "$(cabal list-bin djabba)" --db "$PWD/djabba.db" host-mcp
```

Every host tool is also a command, named like the tool with hyphens, with
one option per argument (`djabba define-cell --help`):

```sh
djabba define-cell --name Shape --description "…" --content-type haskell-type \
  --attributes type-signature='Int -> Int'     # KEY=VALUE, repeatable
djabba --model sonnet realize-cell --uuid … --force
djabba set-root --name hs-main --cells … --cells …   # lists: repeat the option
djabba list-roots
djabba tools                                   # list the tools
djabba call define_cell '{"name":"Shape","description":"…","content_type":"haskell-type"}'
djabba audit -n 20                             # short for audit-log --limit 20
djabba realize-root hs-main                    # realize a root's cells, then repoint it
djabba compile hs-main                         # build a root into djabba-dist/hs-main/
```

Global options: `--db PATH` (default `$DJABBA_DB` or `./djabba.db`),
`--dist DIR` (default `$DJABBA_DIST` or `djabba-dist` next to the database),
`--ghc-package PKG` (repeatable; also `$DJABBA_GHC_PACKAGES`),
`--ghc-package-env FILE` (also `$DJABBA_GHC_PACKAGE_ENV`), and for
inferior agents `--claude EXE`, `--model`, `--bare`/`--no-bare`,
`--max-budget-usd`, `--timeout SECS`, `--pass-env VAR`, `--log-dir DIR`.

## Data model

| table | what |
|---|---|
| `cells` | UUID, name, description, content type, attributes (string map) |
| `cell_refs` | dependency edges, derived from references in description and attributes |
| `blobs` | `sha256(content)`, media type, bytes |
| `blob_refs` | Merkle edges (parent → child) |
| `cell_blobs` | many-to-many cell ↔ blob: `output` (current realization, at most one) or `asset` (opaque blob the cell mentions) |
| `roots`, `root_blobs`, `root_cells` | named sets of blobs (e.g. `hs-main`) and the cells they came from |
| `audit` | plain-text log of every change, written in the same transaction as the change |
| `hermetic_sessions` | one per inferior run: which cell, open/closed, the submission |

Content types: `haskell-value`, `haskell-type`, `typescript-value`,
`typescript-type`, `css-decl`. Values define `x`; types define `T`.

### References

| where | written as (in a cell) | after realization (in a blob) |
|---|---|---|
| any description | `564c2ddc-24a7-43a0-bc5b-a3076fe17040` | `<sha256>` |
| Haskell / TypeScript | `M_564c2ddc_24a7_43a0_bc5b_a3076fe17040.x` / `.T` | `M_<sha256>.x` / `.T` |
| CSS | `C_564c2ddc_24a7_43a0_bc5b_a3076fe17040` (class prefix) | `C_<sha256>` |
| asset (e.g. a PNG) | `<sha256>` | `<sha256>` |

References must point at existing cells or blobs. Cycles and
self-references are refused.

### Blobs and the Merkle forest

A blob's hash is the plain sha256 of its bytes. Generated code names every
dependency as `M_<hash>`, so a parent's hash covers its children's hashes.
Opaque blobs given `children` must mention each child's hash in their
content for the same reason.

The blob cannot contain its own hash. So the `module M_<hash> where` header
(Haskell) and the `C_SELF` → `C_<hash>` substitution (CSS) are applied only
when files are exported. Imports of dependencies (`import qualified M_<hash>`,
`import * as M_<hash> from "./M_<hash>"`) are generated from the references
the code actually uses.

### Updates

`update_cell` unlinks the cell's output, and the outputs of every cell that
transitively depends on it (their code names the old hash). The blobs
themselves stay until `gc`, which deletes anything not reachable from a
root or a cell's current links.

## Realization

`realize_cell` walks the dependency graph (recursive CTE, then a
topological sort) and, for each unrealized cell, dependencies first:

1. opens a hermetic session for the cell;
2. writes a prompt file describing the task, with UUID references
   translated to hashes;
3. runs `claude` with:
   * the prompt file on stdin, run from an empty temporary directory;
   * `--tools ""` (no Read/Bash/Edit/Web: no file system access);
   * `--strict-mcp-config --mcp-config <one-off file>` naming only
     `djabba hermetic-mcp --session <token>`;
   * `--allowedTools mcp__djabba__…` and `--permission-mode dontAsk`;
   * `--setting-sources ""`, `--disable-slash-commands`, a replaced
     `--system-prompt`, `--no-session-persistence`, and `--bare` when
     `ANTHROPIC_API_KEY` is set;
   * a whitelisted environment, with `ENABLE_TOOL_SEARCH=false` and
     `ENABLE_CLAUDEAI_MCP_SERVERS=false`;
4. re-validates the agent's submission, compiles it (see below), stores the
   blob and links it as the cell's output, then closes the session. If the
   cell changed meanwhile, the result is discarded.

## Compiling

Code is compiled before it is stored. Code that does not compile is never
stored, and the realization fails.

Each blob is compiled in its own directory under the dist directory, named
by its hash and filed under `_` and the hash's first four characters:

```
djabba-dist/_2b66/2b66c805…/M_2b66c805….hs   the source, with its module header
djabba-dist/_2b66/2b66c805…/M_2b66c805….hi   what `ghc -c` made of it
djabba-dist/_2b66/2b66c805…/M_2b66c805….o
```

* Haskell is compiled with `ghc -c`. It finds the dependencies' `.hi` files
  through one `-i` flag per blob it depends on. `ghc` must be on `PATH`.
  Only `base` is visible, plus the packages named with `--ghc-package` or
  `$DJABBA_GHC_PACKAGES` (space-separated), which that `ghc` must have.
  The inferior agent is told which packages it may import from. Give the
  same packages on every run, `compile` included.
* To compile against an existing project's dependencies, give its GHC
  package environment file with `--ghc-package-env FILE` or
  `$DJABBA_GHC_PACKAGE_ENV`: the file's package databases are used and the
  packages it lists are visible as well, at exactly the versions it names.
  `cabal build --write-ghc-environment-files=always` writes one in the
  project directory (`.ghc.environment.<arch>-<os>-<ghc version>`). The
  `ghc` on `PATH` must be the version the project is built with. The
  inferior agent is told only of the packages named with `--ghc-package`.
* TypeScript is type-checked with `tsc`, which leaves a `M_<hash>.d.ts`
  (and a `tsconfig.json` whose `rootDirs` lets `./M_<hash>` imports resolve
  across the blobs' directories). If `tsc` is not on `PATH`, TypeScript is
  stored unchecked. Cells may import npm packages: `tsc` finds them in a
  `node_modules` directory next to the dist directory, or above it.
* CSS and opaque blobs are not checked.

The check runs twice: when the inferior agent calls `submit`, so that it
sees the compiler's errors and can fix them, and again before the blob is
stored. The second is free when the first has passed, because a blob whose
compiled files exist is not compiled again. A dependency whose directory is
missing is compiled first.

`gc` also removes the dist directories of the blobs it deletes.

### Realizing a root

`djabba realize-root ROOT` (the `realize_root` tool) realizes every cell
the root records, and all they depend on, one cell at a time, and then
points the root at those cells' current outputs: what you want after
changing a cell, which leaves the root on the old blobs. Progress goes to
stderr, one line as each cell starts and one as it finishes:

```
djabba: realizing f1e3daac-… (mimeType)
djabba: realized f1e3daac-… (mimeType) -> 9c0d…
djabba: root graph -> 2f41…, 77ab…
```

If a cell fails, the root is left as it was; the cells realized before it
stay realized, so running it again carries on from there. A root that
holds blobs besides its cells' outputs (given to `set_root` as `blobs`) is
refused, since it would lose them.

### Compiling a root

A root that is out of date is not compiled: if a cell it records is
unrealized, deleted, or has an output that is not one of the root's blobs,
`compile` refuses and names the cells. `realize-root` brings it up to date.

`djabba compile ROOT` (the `compile_root` tool) builds the root's blobs
and all their descendants into `djabba-dist/ROOT/`.

* Haskell: a `Main.hs` is generated that imports the module of the root's
  blob and sets `main = M_<hash>.x`. `ghc --make -j` then builds the
  executable `djabba-dist/ROOT/ROOT`. The modules are not copied: GHC is
  given each blob's own dist directory with `-i`, so it reuses the `.hi`
  and `.o` files that realize produced and compiles only `Main.hs`. The root must hold exactly one Haskell
  blob, and its `x` must be an `IO` action.
* TypeScript: the modules are written into `djabba-dist/ROOT/` (files
  that have not changed are left alone), a `main.ts` is generated that imports the module of the
  root's blob and calls `M_<hash>.x()`, and `tsc` compiles everything to
  `.js`. The root must hold exactly one TypeScript blob, and its `x` must
  be a function of no arguments. If `esbuild` is on `PATH`, it bundles
  `main.js`, the modules and the npm packages they import into
  `bundle.js`. An `index.html` is written that loads `bundle.js` as a
  module script, or `main.js` when there is no bundle (then the page only
  works if no cell imports an npm package). If the modules import
  stylesheets (`import "pkg/style.css"`), esbuild writes them to
  `bundle.css` and `index.html` links it. Serve the directory over HTTP:
  browsers do not load module scripts from `file://`.

A root may hold one Haskell blob and one TypeScript blob, giving a server
and the page it serves in one directory: see `examples/graph`.

A root whose name starts with `_` cannot be compiled: that marks the
hash-prefix directories next to it.

### Exporting and importing cells

`djabba export [FILE]` (the `export` tool) writes every cell to a YAML
file, by default `djabba.yaml` next to the database. The file can be kept
in git, where the database cannot. It is a map from cell UUID to the cell's
metadata, without the generated code or its hash. Beside the cells, `roots`
maps each root's name to the UUIDs of the cells it records:

```yaml
roots:
  hs-main:
  - d83f855a-c0d2-4443-ac65-f9d1ecaab431
d83f855a-c0d2-4443-ac65-f9d1ecaab431:
  name: fib
  content_type: haskell-value
  description: fibonacci
  attributes:
    type-signature: Integer -> Integer
```

`djabba import [FILE]` (the `import` tool) creates or updates the cells in
such a file, keeping their UUIDs, all or nothing. Cells that are not in the
file are left alone, and a cell that changes loses its output, as with
`update_cell`, as do the cells that depend on it (`invalidated`). Each root
in the file is made to record the cells listed for it, and keeps the blobs
it holds (a new root holds none); roots that are not in the file are left
alone. The file carries no outputs, so after importing into an empty
database every cell needs realizing and every root is out of date:
`djabba realize-root ROOT` does both.

Every `realize` rewrites `djabba.lock.yaml`, beside `djabba.yaml`: a map
from the UUID of each realized cell to the hash of its output blob, with
unrealized cells left out.

```yaml
d83f855a-c0d2-4443-ac65-f9d1ecaab431: b9e1df492c4a292b6300d9953fdd9bc59d94ba57113b9be17e274b26d3363b7f
```

`djabba lock [FILE]` (the `lock` tool) rewrites it on demand. `update_cell`,
`import` and `delete_cell` do not, so after one of those it still lists the
outputs the cells have lost, until the next `realize` or `lock`. Nothing
reads it.

### Hermetic MCP tools

All of these are limited to the session's cell, its transitive dependencies
and their assets.

* `get_task`: the cell to implement (translated metadata, dependencies,
  how to write it)
* `lookup_cell {id}`: brief metadata by UUID, hash, or `M_…`/`C_…` reference
* `get_cell {id}`: full metadata plus the dependency's generated source
* `submit {source}`: validate, compile and record the declaration; resubmit on error

### Host MCP tools

`define_cell`, `update_cell`, `get_cell`, `list_cells`, `delete_cell`,
`cell_graph`, `realize_cell`, `realize_root`, `adopt_cell`, `put_blob`, `get_blob`, `set_root`,
`delete_root`, `list_roots`, `export_root`, `compile_root`, `export`, `import`,
`lock`, `gc`, `audit_log`.

`adopt_cell` gives a cell code you already have, compiled like any other but
with no agent. [`port/`](port/README.md) uses it to turn the modules of an
existing Haskell project into cells.

### Progress

`realize_cell`, `realize_root` and `compile_root` take a while, so they
report progress as they go. Over the host MCP, a client that sends a
`progressToken` in the `_meta` of its `tools/call` request gets a
`notifications/progress` for each step, before the response:

```json
{"jsonrpc":"2.0","method":"notifications/progress","params":{"progressToken":"tok-1","progress":3,"total":20,"message":"3 of 20 realised: mimeType"}}
```

Realizing counts cells: the cell (or the root's cells) and all they depend
on, each counted once. The first report says how many were realized
already, and one more follows as each cell is realized. Compiling a root
counts steps: one for each Haskell module, one for linking, one for `tsc`
and one for bundling. From the command line the same messages go to
stderr.

## Limits

* Without `ANTHROPIC_API_KEY`, `--bare` is off (it never reads OAuth
  credentials), so Claude Code's org-managed built-in plugins still load.
  The agent still has no built-in tools and no other MCP servers.
* `realize_cell` runs agents one at a time and blocks the host MCP while
  it runs.
