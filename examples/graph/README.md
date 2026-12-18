# graph: a viewer for djabba databases, written with djabba

A small web app whose every declaration is a djabba cell, realized by
inferior agents: a Haskell server (warp, sqlite-simple) and a React
TypeScript page (React Flow, laid out by dagre). It shows the roots of any djabba database as a graph of
blobs. Each node gives the cell's UUID, name, content type, description and
attributes and the blob's hash. Clicking the hash shows the blob's source.

Where a description, an attribute or a blob's source refers to a cell that
is on screen, by UUID or by blob hash, the viewer shows that cell's name
instead. Hovering over the name highlights the cell's card, and the tooltip
gives the UUID or hash as written.

![The graph viewer showing its own database: one root and its 18 blobs](screenshots/graph.png)

Clicking a hash opens the source of that blob, here the Haskell `app` and
the TypeScript `GraphView`:

![The source viewer showing a Haskell blob](screenshots/source-haskell.png)

![The source viewer showing a TypeScript blob](screenshots/source-typescript.png)

Run everything from the repository's dev shell (`nix develop`).

```sh
cd examples/graph
npm install                 # react, react flow, dagre: for tsc and esbuild
./define.py                 # define the cells (needs an empty database)
./dj call realize_cell '{"uuid":"<main>"}'      # UUIDs are in cells.json
./dj call realize_cell '{"uuid":"<mainTs>"}'
./dj call set_root '{"name":"graph","cells":["<main>","<mainTs>"]}'
./dj compile graph          # djabba-dist/graph/{graph,index.html,bundle.js,bundle.css}
```

`./dj` is `djabba --db djabba.db` with `$DJABBA_GHC_PACKAGES` set to the
packages the Haskell cells import.

Then serve any djabba database, this one included:

```sh
./djabba-dist/graph/graph DB STATIC_DIR [PORT] [HOST]
./djabba-dist/graph/graph djabba.db djabba-dist/graph 8091
```

`define.py` holds the cells' descriptions. The database itself is not in
git, and realizing it again gives different code each time.
