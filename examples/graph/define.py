#!/usr/bin/env python3
"""Define the cells of the graph viewer in this example's (empty) database.

Each cell is one declaration. A cell names the cells it builds on by UUID,
so they are defined dependencies-first and their UUIDs substituted in:
{name} in a description becomes the UUID of the cell called `name`, and
{name.x} / {name.T} in a type signature becomes M_<uuid>.x / M_<uuid>.T.
"""
import json
import os
import re
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
DJ = os.path.join(HERE, "dj")

uuids = {}


def dj(tool, args):
    out = subprocess.run([DJ, "call", tool, json.dumps(args)], check=True, capture_output=True, text=True)
    return json.loads(out.stdout)


def subst(text):
    def ref(m):
        name, member = m.group(1), m.group(2)
        if member:
            return "M_" + uuids[name].replace("-", "_") + member
        return uuids[name]

    return re.sub(r"\{(\w+)(\.[xT])?\}", ref, text)


def cell(name, content_type, signature, description):
    attributes = {"type-signature": subst(signature)} if signature else {}
    args = {
        "name": name,
        "content_type": content_type,
        "description": subst(" ".join(description.split())),
        "attributes": attributes,
    }
    uuids[name] = dj("define_cell", args)["uuid"]
    print(uuids[name], name)


if dj("list_cells", {}):
    sys.exit("this database already has cells")

SCHEMA = """
The database is a djabba SQLite database with these tables:
blobs(hash TEXT PRIMARY KEY, media_type TEXT, content BLOB, size INTEGER);
blob_refs(parent_hash TEXT, child_hash TEXT), the edges between blobs;
cells(uuid TEXT PRIMARY KEY, name TEXT, description TEXT, content_type TEXT,
attributes TEXT), where attributes is a JSON object of string to string;
cell_blobs(cell_uuid TEXT, blob_hash TEXT, role TEXT), where role 'output'
marks the blob that is the cell's current output;
roots(name TEXT PRIMARY KEY); root_blobs(root_name TEXT, blob_hash TEXT).
"""

GRAPH_JSON = """
The JSON has this shape:
{"roots": [{"name": string, "blobs": [hash]}],
"nodes": [{"hash": string, "media_type": string, "size": number,
"cell": null or {"uuid": string, "name": string, "content_type": string,
"description": string, "attributes": {string: string}}}],
"edges": [{"parent": hash, "child": hash}]}.
"""

# ------------------------------------------------------------------ backend

cell(
    "Config",
    "haskell-type",
    "",
    """The server's configuration, a record type T with one constructor
    named Config and the fields dbPath :: FilePath (the djabba database to
    show), staticDir :: FilePath (the directory holding index.html and its
    scripts), host :: String (the address to listen on) and port :: Int.
    Derive Show.""",
)

cell(
    "parseArgs",
    "haskell-value",
    "[String] -> Either String {Config.T}",
    """Parse the command line arguments DB STATIC_DIR [PORT] [HOST] into
    the configuration {Config}. PORT defaults to 8080 and HOST to
    "127.0.0.1". With too few or too many arguments, or a PORT that is not
    a number, return Left with a one-line usage message.""",
)

cell(
    "reachable",
    "haskell-value",
    "Database.SQLite.Simple.Connection -> [Data.Text.Text] -> IO [Data.Text.Text]",
    """Given blob hashes, return those hashes and the hashes of all their
    descendants, each exactly once, by following blob_refs from parent to
    child until nothing new is found. Uses sqlite-simple.""" + SCHEMA,
)

cell(
    "graphJson",
    "haskell-value",
    "Database.SQLite.Simple.Connection -> IO Data.Aeson.Value",
    """Describe every root of a djabba database, and every blob reachable
    from a root, as JSON. Uses {reachable} to find the reachable blobs.
    "nodes" has one entry for each reachable blob; its "cell" is the cell
    whose output the blob is (the first by name if there are several), or
    null. "edges" has the blob_refs rows between reachable blobs. Roots are
    ordered by name. Do not select the blobs' content. Decode the cells'
    attributes column from its JSON text.""" + GRAPH_JSON + SCHEMA,
)

cell(
    "blobText",
    "haskell-value",
    "Database.SQLite.Simple.Connection -> Data.Text.Text -> IO (Maybe Data.Text.Text)",
    """The content of the blob with the given hash, as text to show to a
    person, or Nothing if there is no such blob. If the blob's media_type
    starts with "text/" or is "application/json", decode its content
    leniently as UTF-8. Otherwise return a one-line note saying it is
    binary, with its media type and size in bytes.""" + SCHEMA,
)

cell(
    "mimeType",
    "haskell-value",
    "FilePath -> Data.ByteString.ByteString",
    """The Content-Type header value for a file, chosen by its extension:
    .html, .js, .css, .json, .svg and .png get their usual types (with
    charset=utf-8 for the text ones) and anything else gets
    application/octet-stream.""",
)

cell(
    "staticResponse",
    "haskell-value",
    "FilePath -> [Data.Text.Text] -> IO Network.Wai.Response",
    """Serve a file from a directory, for a wai application. The arguments
    are the directory and the request's path segments. No segments means
    index.html. Answer 404 with a short plain text body if any segment is
    empty, starts with a dot or contains a slash or backslash, or if the
    file does not exist. Otherwise answer 200 with the file's bytes and the
    Content-Type given by {mimeType}.""",
)

cell(
    "app",
    "haskell-value",
    "{Config.T} -> Network.Wai.Application",
    """The wai application of the graph viewer, for the configuration
    {Config}. GET /api/graph answers with the JSON of {graphJson}
    (Content-Type application/json). GET /api/blob/HASH answers with the
    text of {blobText} as text/plain; charset=utf-8, or 404 if there is no
    such blob. Any other GET is answered by {staticResponse} from the
    configured static directory. Other methods get 405. Open the configured
    database afresh for each request that needs it (withConnection), so
    that changes to the database show on the next request. Send
    Cache-Control: no-store with the API answers.""",
)

cell(
    "main",
    "haskell-value",
    "IO ()",
    """The graph viewer's server program. Parse the program's arguments
    with {parseArgs}; on Left, print the message to stderr and exit with
    failure. Otherwise print "http://HOST:PORT/" to stdout, flush it, and
    serve {app} with warp on the configured host and port (use
    Network.Wai.Handler.Warp.runSettings with setHost and setPort).""",
)

# ----------------------------------------------------------------- frontend

REACT = """
This is a .ts file, not .tsx: do not write JSX, call React.createElement.
Import React with `import * as React from "react";`. Style with inline
style objects only (there is no stylesheet); use a system sans-serif font
for text and a monospace font for hashes, UUIDs and code.
"""

cell(
    "GraphNode",
    "typescript-type",
    "",
    """One blob in the graph the server sends: an object type with hash:
    string, media_type: string, size: number (bytes) and cell, which is
    null or the cell whose output the blob is: { uuid: string; name:
    string; content_type: string; description: string; attributes:
    Record<string, string> }.""",
)

cell(
    "Graph",
    "typescript-type",
    "",
    """What GET api/graph answers with: an object type with roots: Array<{
    name: string; blobs: string[] }> (blobs are the hashes the root holds),
    nodes: an array of {GraphNode} (every blob reachable from a root) and
    edges: Array<{ parent: string; child: string }> (hashes).""",
)

cell(
    "fetchGraph",
    "typescript-value",
    "() => Promise<{Graph.T}>",
    """Fetch the graph ({Graph}) from the relative URL "api/graph" and
    parse it as JSON. Reject with an Error naming the HTTP status if the
    response is not ok.""",
)

cell(
    "shorten",
    "typescript-value",
    "(text: string, length: number) => string",
    """Shorten text to at most `length` characters, ending it with an
    ellipsis character when something was cut off.""",
)

cell(
    "NodeCard",
    "typescript-value",
    "(props: { node: {GraphNode.T}; onViewSource: (hash: string) => void }) => React.ReactElement",
    """A React function component showing one blob ({GraphNode}) as a card
    that fills its parent (width and height 100%, box-sizing border-box,
    overflow hidden), with a white background, a thin border, rounded
    corners and a little padding. From the top: the cell's name in bold
    with its content type as a small coloured badge beside it (a different
    colour for haskell-value, haskell-type, typescript-value,
    typescript-type and css-decl); a line with the cell's UUID shortened
    to 8 characters with {shorten} and the blob's hash shortened to 12
    characters (the full values as title tooltips), where the hash is a
    link-styled button that calls onViewSource(node.hash); the
    description, clamped to three lines, with the full text as its
    tooltip; then the attributes as a list of key and value, which takes
    the remaining height and scrolls if it overflows. If node.cell is
    null, show the media type in place of the name and "no cell" in place
    of the UUID. """ + REACT,
)

cell(
    "SourceViewer",
    "typescript-value",
    "(props: { hash: string; onClose: () => void }) => React.ReactElement",
    """A React function component: a modal dialog showing the plain text
    source of a blob. It fetches the relative URL "api/blob/" + hash as
    text when it appears or the hash changes, and shows "Loading…" until
    then, or the error. It covers the window with a dimmed backdrop; the
    dialog is centred, at most 900px wide and 80% of the window high, with
    a header holding the full hash and a Close button, and the source in a
    scrolling <pre> in a monospace font, not wrapped. Clicking the
    backdrop or pressing Escape calls onClose; clicking inside the dialog
    does not. """ + REACT,
)

cell(
    "GraphView",
    "typescript-value",
    "(props: { graph: {Graph.T}; onViewSource: (hash: string) => void }) => React.ReactElement",
    """A React function component drawing a graph ({Graph}) with React
    Flow: the npm package "@xyflow/react" (version 13; import { ReactFlow,
    Background, Controls, Handle, Position, MarkerType, ... } from it),
    whose stylesheet must be imported for its side effect with `import
    "@xyflow/react/dist/style.css";`. Do not write a layout algorithm:
    compute the node positions with the npm package "@dagrejs/dagre"
    (`import dagre from "@dagrejs/dagre";`, a dagre.graphlib.Graph with
    rankdir "TB", nodesep 40 and ranksep 70; dagre gives node centres,
    React Flow wants top left corners). There is one node per root, with
    id "root:" + its name, 300 wide and 36 high, and one node per blob,
    with its hash as id, 300 wide and 210 high. There is an edge from each
    root to each blob it holds and from each parent blob to each child,
    drawn in grey with a closed arrowhead at the child; skip edges whose
    ends are not nodes. Use two custom node types, declared once at module
    level so their identity is stable: "root" shows the root's name centred
    in bold white text on a dark rounded pill, with a source Handle at the
    bottom; "blob" is a div of the node's size holding a {NodeCard} for
    that blob (pass the GraphNode and onViewSource to it through the
    node's data), with a target Handle at the top and a source Handle at
    the bottom, and the class names "nodrag nowheel" so that its button
    and scrolling work. Make the handles invisible. The component returns
    a div with width and height 100% containing the ReactFlow, with
    fitView, minZoom 0.1, nodes draggable but not connectable, a
    Background and Controls. Recompute the nodes and edges when the graph
    prop changes. """ + REACT,
)

cell(
    "App",
    "typescript-value",
    "() => React.ReactElement",
    """The React function component for the whole graph viewer page. It
    loads the graph with {fetchGraph} when it mounts. A header bar across
    the top shows the title "djabba graph", how many roots and blobs there
    are, and a Reload button that fetches again. Below it is an area filling the
    rest of the window (flex: 1, min-height 0, position relative, overflow
    hidden) on a light grey background; the {GraphView} fills that area
    exactly (it sizes itself to 100% of its parent, and pans and zooms by
    itself, so do not pad or scroll it); while loading it shows "Loading…"
    there, on failure the error message, and if there are no roots a note
    saying the database has no roots. Clicking a hash opens a
    {SourceViewer} for that blob, which closes again via its onClose.
    """ + REACT,
)

cell(
    "mainTs",
    "typescript-value",
    "() => void",
    """Start the graph viewer page: set the document title to "djabba
    graph", remove the body's margin, append a new div to document.body,
    and render {App} into it with createRoot from "react-dom/client"
    (using React.createElement, no JSX; import React with `import * as
    React from "react";`).""",
)

with open(os.path.join(HERE, "cells.json"), "w") as f:
    json.dump(uuids, f, indent=2)
    f.write("\n")
print("wrote cells.json")
