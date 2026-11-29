# miniKanren Semantics and Tree Stepper

![Stepping through appendo with the µKanren semantics](docs/appendo.gif)

## **Docker Setup**

Follow the steps below to clone this repository, set up Docker, and run the application.

### **Prerequisites**
Before you begin, ensure you have the following installed:

- **[Docker](https://docs.docker.com/get-docker/)** – to run containers
- **[Docker Compose](https://docs.docker.com/compose/install/)** – to manage multi-container applications

---

## **Installation and Setup**

Open a terminal and run:
```sh
git clone https://github.com/brysenPfingsten/mk-redex-viz.git
cd mk-redex-viz
docker login
docker compose -f docker-compose.dev.yml up --build
```
Finally, visit [localhost:5173](http://localhost:5173).

For the production build (nginx on [localhost:8080](http://localhost:8080)):
```sh
docker compose up --build
```

## **Local Development**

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

## **How It Works**

The Racket server is stateless. `POST /init` parses and checks a program and
returns its initial tree plus a *token*: the serialized program term. `POST /step`
takes a token, a model id and a step count and returns, for each step, the rule
that fired and a list of `{path, node}` patches against the previous tree, plus
the token for the new frontier. The client keeps the history, prefetches ahead
of the cursor, and applies patches so unchanged subtrees are shared between
steps (which is also what lets nodes animate between steps).

Patches come from diffing consecutive encoded trees, so they only cover the
parts of the tree a rule rewrote. Redex builds a fresh term on every step, so
the client works out which nodes merely moved (identical subtrees, the same goal
with a new state, rebuilt disjunction/conjunction/delay nodes) and keeps their
identity, which is what the animations follow (`frontend/src/lib/tree.ts`).
The same matching records which relation call each node came from: a call's
expanded body belongs to that call, and nodes keep their owner as they move.
That is what "step over" uses to run a call until it finishes or pauses at a
delay, and what "back to call start" uses to find where it began.
Each goal-state carries its reified "current answer", computed natively in
`reification.rkt`.

| Endpoint | Body | Response |
|---|---|---|
| `GET /models` | | `[{id, label}]` |
| `POST /check` | `{text}` | `{ok: true}` or `{ok: false, error, start?, end?}` |
| `POST /init` | `{text}` | `{html, queryVars, tree, token}` |
| `POST /step` | `{token, model, count}` | `{steps: [{rule, patches}], token, done}` |

### Adding a reduction relation

1. Write the relation in `racket-server/src/reduction-relations/` over the
   language `L` in `definitions.rkt`, and export
   `step-once : p -> (listof (list rule-name p))`
   (`apply-reduction-relation/tag-with-names`).
2. Register it in the `models` list in `racket-server/src/app.rkt`.

It then appears in the UI's semantics menu. If it introduces new tree forms,
add a case to `encode*` in `encode.rkt` and a node type in `frontend/src/types.ts`
and `frontend/src/lib/drawNode.ts`.

## **Configuration**

The Docker images expect an amd64 platform. Users on Apple Silicon or other arm64 based architectures,
will need to rely on emulation. This build is known to build and works under QEMU.

## **Issues**

### `Error reading from ~a`

When building with Docker on an Apple Silicon machine, some users encounter an error like the following:

```
Error: error reading from ~a
("petite")
Aborted
```


Here is a minimal test that should produce the same error:

```
$ docker run -it --platform linux/amd64 racket/racket:latest sh -c "uname -m; racket"
x86_64
Error: error reading from ~a
("petite")
Aborted
```

To resolve this, open Docker.app and under Settings > General >
Virtual Machine Options, make sure you have un-checked `Use Rosetta
for x86_64/amd64 emulation on Apple Silicon`, and have selected QEMU as the VMM.

