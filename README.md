# miniKanren Semantics and Tree Stepper

![Stepping through appendo with the µKanren semantics](docs/appendo.gif)

A PLT Redex model of miniKanren's search, with a browser front end that steps
through a program's search tree one reduction at a time.

## Features

| Feature | How |
|---|---|
| Step forward and back | `→` / `←`, the timeline slider, or `Space` to play with the delay set next to the controls |
| Jump between answers | `]` / `[` |
| First or last computed step | `Home` / `End` |
| Choose the semantics | The menu next to Run: µKanren, DFS, or Dmitry et al. |
| Inspect a state | Click a node to see its current answer, bindings, disequalities and unification trail |
| Trace goals to the program | Selecting a node highlights its goal in the editor, and clicking the editor highlights the nodes it produced |
| Step over a relation call | `Shift+→` runs the selected call until it finishes or pauses at a delay, and `Shift+←` returns to where it started |
| Collapse subtrees | `C` folds the selected node, `Shift+C` folds everything off its path, `X` expands everything |
| Focus mode | The Focus checkbox folds branches the search is not working on |
| Walk goals | The Walk checkbox shows goals with their variables replaced by what the state binds them to |
| Follow | The Follow checkbox keeps the part of the tree that changed in view |
| Fit, pan and zoom | `F` fits the tree, drag to pan, scroll to zoom |
| Toggle the inspector | `I` |
| Errors as you type | Problems in the program are underlined in the editor before you run it |

## Running with Docker

Requires [Docker](https://docs.docker.com/get-docker/) and
[Docker Compose](https://docs.docker.com/compose/install/).

```sh
git clone https://github.com/brysenPfingsten/mk-redex-viz.git
cd mk-redex-viz
docker login
docker compose -f docker-compose.dev.yml up --build
```

Then visit [localhost:5173](http://localhost:5173). The frontend reloads as you
edit it. After changing the server, restart it to pick up the change:

```sh
docker compose -f docker-compose.dev.yml restart racket-server
```

For the production build (nginx on [localhost:8080](http://localhost:8080)):

```sh
docker compose up --build
```

## Local Development

Requires Racket 9.x and Node 20+.

```sh
raco pkg install --auto redex-lib web-server-lib hosted-minikanren
racket racket-server/src/app.rkt            # API on :5000

cd frontend
npm install
API_URL=http://localhost:5000 npm run dev   # UI on :5173
```

### Tests

```sh
raco test racket-server/tests/test-all.rkt  # semantics, reification, API
cd frontend && npm test                     # printer, patching, tree helpers
npm run lint && npx tsc                     # lint and type-check
```

## Adding a Reduction Relation

1. Write the relation in `racket-server/src/reduction-relations/` over the
   language `L` in `definitions.rkt`, and export
   `step-once : p -> (listof (list rule-name p))`
   (`apply-reduction-relation/tag-with-names`).
2. Register it in the `models` list in `racket-server/src/app.rkt`.

It then appears in the semantics menu. If it introduces new tree forms, add a
case to `make-encoder` in `encode.rkt` and a node type in
`frontend/src/types.ts` and `frontend/src/lib/drawNode.ts`.

## Apple Silicon

The Docker images expect an amd64 platform, so arm64 machines run them under
emulation. The build is known to work under QEMU but not Rosetta, which fails
with:

```
Error: error reading from ~a
("petite")
Aborted
```

You can reproduce it with:

```sh
docker run -it --platform linux/amd64 racket/racket:latest sh -c "uname -m; racket"
```

To fix it, open Docker.app and under Settings > General > Virtual Machine
Options, uncheck `Use Rosetta for x86_64/amd64 emulation on Apple Silicon` and
select QEMU as the VMM.
