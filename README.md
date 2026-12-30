# CbC todo demo

A small todo list: add, toggle, rename, delete, and a filter. What makes it
different is how its decisions are made. *Is this title valid? Does this todo
exist? What does a toggle do? Which todos does a filter show?* Nobody wrote the
functions that answer these questions. They are generated from a specification,
and a small proof checker, the *kernel*, accepted a proof that each one does
what the specification says.

This way of working is called *correct by construction* (CbC): you state the
rules first and derive the code from them. If a rule and the code stop
agreeing, the program does not compile.

A copy runs at <https://todo-cbc.hive-mcp.com>, where each visitor has their own
list.

It is written in Clojure, with
[hive-domain](https://github.com/hive-agi/hive-domain) for the specification and
the generated code, and [Ansatz](https://github.com/replikativ/ansatz) as the
proof checker.

## Run it

You need Java 21 or later and the
[Clojure CLI](https://clojure.org/guides/install_clojure). Every library comes
from Clojars or Maven Central; you need no account.

    clojure -M -m todo.server 8790

Open <http://127.0.0.1:8790/>. The port is optional (default 8790). The list is
kept in memory: it is gone when you stop the server.

A second page, `/public/app.html`, runs the same decisions in your browser.
Build its script once:

    clojure -M:cljs -m cljs.main -d target/cljs/out -o target/cljs/app.js -O simple -c todo.app

Each command then runs in the browser first and on the server after that, and
the page counts how often the two agree.

## Check the proofs

    clojure -J-Xmx2g -M:kernel:test -m todo.checks

This needs a 2 GB heap. It gives every stored proof to the kernel again, runs
the tests, and prints a report that names, for each requirement, what
establishes it. The last line is `CHECKS: GREEN`, and the exit code is 0, only
when all of this holds:

- every certificate states exactly today's theorem, and the kernel accepts its
  proof;
- no proof is used for two different statements;
- certificates that were tampered with are refused: four for the decisions
  (another statement, another proof, one changed byte, and a forged proof that
  brings its own axiom) and three for the state machine. These are the forgeries
  tried, not a claim that no other could pass;
- every decision compiles at the level `proven`;
- the model check of the state machine is valid;
- every test passes.

To make the proofs again instead of checking the stored ones:

    clojure -J-Xmx2g -M:kernel -m todo.prove            # the decisions
    clojure -J-Xmx2g -M:kernel -m todo.prove-machine    # the state machine; proves what has no certificate yet

## See the build refuse wrong code

1. In `resources/todo/requirements.edn`, change `:max-title 200` to `120` and
   start the server. It does not compile:
   `Obligation :refine/s.3.assign does not hold on the bounded domain;
   counterexample {:len 121}`. The program still accepts a title of 121
   characters. Put 200 back.
2. In `src/todo/trees.clj`, in the tree `:toggled`, change
   `[:= (v :k) :open]` in `:stmt` to `[:not [:= (v :k) :open]]`. Refused again:
   `Obligation :refine/s.coverage ... counterexample {:k :open}`. No branch
   handles an open todo any more. Undo it.
3. Change a tree in a way that is correct, and it is still refused: its proof is
   stale. Run `todo.prove` to prove the new tree.

`test/todo/refusal_test.clj` keeps these refusals as tests.

## What is proven, and what is not

Three words, from strong to weak:

- **proven**: the kernel checked a mathematical proof, for every value.
- **model-checked**: a program visited every state of a small model.
- **tested**: it was tried on many cases.

| part | where | evidence |
|---|---|---|
| the requirements R1 to R11 | `resources/todo/requirements.edn` | data |
| the decisions: title class, rename, unknown id, toggle, toggle twice, filter | trees in `src/todo/trees.clj`, generated into `src/todo/core.cljc` | **proven**: 28 side conditions, for titles of any length |
| the state machine of the list: an id is never used twice, a live todo has a valid title, a deleted one has none | `src/todo/model.clj` | **proven** for a list with three ids and any number of steps: 13 invariants, 364 proofs |
| an open todo can always be finished (R11) | `src/todo/model.clj` | **model-checked** with three ids, 40 states |
| the rest of the core: map updates, trimming, counting, sorting | `src/todo/core.cljc`, below "shell" | **tested** against an oracle written without the core |
| the server against the state machine | `test/todo/model_conformance_test.clj` | **tested**: every state of the model and every command, over HTTP |
| HTTP, the pages, one list per visitor | `src/todo/server.clj`, `wire.cljc`, `hosting.clj`, `visitors.clj` | **tested** |

### Not proven

- **More than three ids.** The state machine has three id slots. Its proofs
  cover runs of any length, but not a list with more ids.
- **That an open todo can always be finished**, beyond the model check with
  three ids.
- **That delete removes exactly one todo (R9)** and that **the open count is
  right (R10)**. No invariant states them. They are tested.
- **The handwritten code**: the shell of the core, the server, the pages. Length
  is counted in UTF-16 units, and trimming differs a little between Clojure and
  ClojureScript.
- **The browser.** It runs the same generated functions, except that they call
  one helper from `src/todo/kleene.cljc` in place of hive-domain's. A test
  compares the two helpers. No test drives a browser.
- **The step from the specification to the theorem.** hive-domain translates
  each rule into a statement for the kernel. The kernel proves that statement;
  nothing proves the translation.
- **The step from the tree to the Clojure code** is hive-domain's generator. It
  is not proven either.
- **The three standard axioms** `propext`, `Quot.sound` and `Classical.choice`
  are assumed, as in Lean. A proof that needs any other axiom is refused.

Compiling reads the stored evidence and does not run the kernel. It refuses
evidence that is missing or stale, but only `todo.checks` finds a certificate
that was forged.

## How it works

1. `resources/todo/requirements.edn` holds the requirements, each with an id.
2. `src/todo/trees.clj` holds one *refinement tree* for each decision: what may
   be assumed, what must hold after, and the program in between.
3. hive-domain computes the *side conditions* of a tree. If they all hold, the
   program meets its specification. `todo.prove` proves them and stores the
   proofs in `resources/evidence`.
4. `defdecision` in `src/todo/refined.clj` turns the tree into a function when
   `todo.core` compiles, for the server and for the browser. It refuses when a
   condition fails or has no current proof.
5. `src/todo/model.clj` describes the whole list as a state machine, and
   `todo.prove-machine` proves its invariants.

## HTTP API

The bodies are EDN.

| route | body or query | answer |
|---|---|---|
| `POST /api/step` | a command, e.g. `{:op :add :title "milk"}` | `{:result <result> :todos <all todos>}` |
| `GET /api/todos` | `?filter=all\|open\|done` | `{:filter f :todos <the todos it shows>}` |
| `GET /api/state` | | the stored state |
| `GET /` | `?filter=...` | the page |
| `POST /cmd` | form fields `op id title filter` | 303 back to the page |

    curl -s -X POST -H 'Content-Type: application/edn' \
      --data '{:op :toggle :id 999}' http://127.0.0.1:8790/api/step

A malformed request is a 400 and never reaches the core. A command that the core
refuses is a 200 with `{:refused reason}`; the reason is `:blank`, `:too-long`
or `:unknown-id`.

## Host it

`todo.server` keeps one list and listens on 127.0.0.1. `todo.hosting` is for a
public address:

- A cookie names the visitor. A visitor gets a list with their first todo. The
  cookie is marked `Secure`, so a browser needs HTTPS in front of the app.
- It keeps 2000 lists of at most 50 todos, each for a day after the last
  request. When there is no room, the list used longest ago goes. One todo too
  many is a 409, and a body over 8192 bytes is a 413.
- `PORT` is the port (default 8080). `GET /healthz` answers `ok` and the value
  of `SOURCE_REF`.

Build the browser's script (see "Run it"), then:

    clojure -T:build uber
    docker build -t cbc-todo-demo .

## Licence

MIT + No Capture License 1.1 ([`LICENSE`](LICENSE)), as one licence, the same as
hive-domain. The source is available; it is not an OSI open source licence.
Commercial use is free. The licence excludes the parties its section 2(a)
describes. [`THIRD_PARTY.md`](THIRD_PARTY.md) names the libraries the build
downloads and their licences.
