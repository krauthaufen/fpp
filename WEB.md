# F++ in the browser

```
fpp new site        # a project that builds to a page and runs
cd site
fpp dev             # build, serve, watch, reload — http://localhost:8080
fpp bundle          # dist/, for any static host
```

That is the whole workflow. What follows is what each part does and why it
is shaped the way it is.

## What a project is

```
site/
  app.fppproj       name / out / src / js — the ordinary project file
  src/Main.fpp      your code
  web/index.html    the page: one <script type="module" src="app.mjs">
  web/glue.mjs      the project's JavaScript (a `js` line in app.fppproj)
```

`fpp build` (and `dev`, `bundle`) writes `web/app.wasm` and ONE `web/app.mjs`
beside it: the F++ runtime, every JavaScript module the project and its
packages contributed, and the code that starts the program. The page loads
`app.mjs` and nothing else.

## The two directions across the boundary

**F++ → JS** is a typed extern, implemented by a `js` module:

```fsharp
[<JsImport>]
extern let setText : string -> string -> int
```

```js
// web/glue.mjs — declared in app.fppproj as `js web/glue.mjs`
export const fppJsx = {
  setText: (id, text) => { document.getElementById(id).textContent = text; return 0; },
};
```

`[<JsImport>]` is what makes it a JavaScript import (module `jsxl`, with the
argument kinds mangled into the name). Without it the extern is the plain C
one (module `env`, raw ABI) and the browser refuses to instantiate the module
at all: *"env: module is not an object or function"*. An extern always
answers something — return `0` when there is nothing to say.

**JS → F++** is an export, reached once the program is running:

```fsharp
[<Export>]
let onClick () : int = ...
```

```js
export function fppReady(app) {
  document.getElementById("go").addEventListener("click", () => app.onClick());
}
```

Without `[<Export>]` a top-level function is not in the module's exports,
and the glue gets *"app.onClick is not a function"* — after the program has
already run, which reads like a runtime bug rather than a missing attribute.

## Libraries own their JavaScript

A library whose externs are implemented in JavaScript ships that JavaScript
itself, so its users never write a line of it:

```
# shout.fppproj
name    shout
version 1.0.0
src     src/Shout.fpp
js      js/shout.mjs           implements Shout's [<JsImport>] externs
asset   assets/suffix.txt      a file that JS reads at runtime
```

A `js` line names an ENTRY module; the modules it imports with a relative
specifier (`./util/upper.mjs`) come along. An `asset` (a file or a directory)
is copied next to `app.mjs`. `fpp pack` carries both in the package, under
`web/`, and an app with `package shout ^1.0` gets them with no mention of
either — `tests/tooling/jsbundle-gate.sh` is exactly that.

For a file-list build with no project, the same comes from flags:
`fpp build -o app.wasm a.fpp b.fpp --js glue.mjs --asset data.bin`
(`--web` writes `app.mjs` even when nothing contributed JavaScript).

### The module protocol

A contributed module may export any of:

| export | when | what |
|---|---|---|
| `fppJsx` | — | `{ name: fn }`, implementations of `[<JsImport>]` externs |
| `fppVm(internals)` | before instantiation | a plugin sharing the handle table and memory (`stdlib/webgpu-vm.mjs` is one) |
| `async fppInit(ctx)` | before instantiation | `ctx.asset(name)` is the URL of a shipped asset; `ctx.runtime` is fpp-js.mjs, for starting a side module of its own |
| `async fppReady(app, ctx)` | after the top level ran | wire events to `[<Export>]`ed functions |
| `fppEnv` | before instantiation | `{ NAME: value }` the program's `getenv` sees (e.g. `FPPRT_HEAP_MB`) |

Two modules implementing the same extern is an ERROR at start, naming both —
never a silent last-wins, which would make the program call whichever module
happened to load later.

A page that wants the exports imports them: `import { app } from
"./app.mjs"; const exports = await app;`. Options go in
`globalThis.FPP_OPTIONS` before `app.mjs` loads: `sink` (where printfn
goes; console by default), `jsx` (extra extern implementations), `env`
(environment, over any module's `fppEnv`), `start: false` (skip the top
level).

## How app.mjs is made

With **esbuild** it is one file, and `fpp bundle` minifies it. esbuild is a
single native program shipped beside the compiler in the editor package
(`tools/`, next to wasm-merge); the CLI looks at `FPP_ESBUILD`, then there,
then PATH. No Node.

Without esbuild the program still works: the modules are copied under
`app.mjs.d/` (one folder per group of related modules, no build-machine
paths) and `app.mjs` imports them — more files, the same program, and the
build says so. An npm import (a bare specifier) is the one thing that needs
esbuild; the build says that too. `FPP_ESBUILD=none` forces the copy.

## npm

```
fpp npm install ms          # npm, run in the project directory
```

An npm package is imported by a `js` module of the project, and esbuild
bundles it into `app.mjs`:

```js
import ms from "ms";
export const fppJsx = { setDuration: (id, v) => { ...ms(v, {long:true})...; return 0; } };
```

Nothing in the compiler knows npm exists, which is the point — the boundary
that already worked is the one npm arrives through.

## `fpp dev`

Builds once, serves `web/`, watches `src/` and `web/`, rebuilds on change,
and reloads every open page over server-sent events. A failed build is
reported and the old page keeps being served, so a syntax error does not take
the site down while you fix it.

It is a reload, not hot module replacement: a wasm module has no meaningful
partial update, and pretending otherwise would be a lie about what happened.

The watcher ignores the build's own output (`app.wasm`, `app.mjs`,
`app.mjs.d/`), which lands under `web/` and would otherwise retrigger it
forever.

## `fpp bundle`

Writes `dist/`: the page, `app.wasm`, a minified `app.mjs`, the assets and
whatever else is in `web/` — except the project's own `js` modules, which
are inside `app.mjs`. Everything is relative, so it works from a
subdirectory of a domain as readily as from its root.

## What this is not

No HMR, no CSS pipeline, no dev-server proxy, no SSR, no code splitting. If a
project needs those it needs a real bundler, and `fpp bundle` output drops
into one as a plain directory.

Later: drop contributed modules whose externs the program never reaches (the
compiler knows which `jsxl` imports survive), content hashes.
