# F++ for VS Code

Everything for F++ in one install: the language server, the compiler and
the wasm toolchain are bundled in the platform package, so nothing else
needs to be installed.

* diagnostics as you type, hover types (with class constraints),
  completion, go-to-definition, find references, rename, quick fixes
  (`open M` / qualify for an unbound name), semantic highlighting,
  code folding (declarations, bodies, `open` runs, comments), document
  symbols;
* **F++: New Project** — a console program or a browser page;
* **F++: Build Project** and **F++: Run** (the ▷ in the editor title):
  build, then run the module with the bundled wasmtime; errors land in the
  Problems panel;
* tasks `fpp: build` / `fpp: run` for keybindings and `tasks.json`;
* **F++: Clear Caches** when the editor's view looks stale.

Open a folder containing a `*.fppproj` manifest (or create one with
F++: New Project). The server finds the manifest by walking up from
whichever file you open, and every file is checked in the project's
declared compile order. See `editors/README.md` in the repository for the
manifest format and for the Rider and Visual Studio paths.

## Installing

```
code --install-extension fpp-<platform>-0.4.1.vsix --force
```

(`code` is not on PATH in a stock macOS install; it lives at
`/Applications/Visual Studio Code.app/Contents/Resources/app/bin/code`.)
COPYING the extension folder into `~/.vscode/extensions/` does NOT install
it — VS Code's index is `extensions.json`, and an unregistered folder gets
neither the server nor highlighting.

## Settings

All optional — each overrides the bundled tool:

* `fpp.server.path` — a language server binary;
* `fpp.cli.path` — the `fpp` CLI;
* `fpp.wasmtime.path` — the wasmtime that runs programs;
* `fpp.trace.server` — log the LSP traffic.

Without a bundled server (the platform-neutral package, or a compiler
checkout open as the workspace), the extension runs the server with
`dotnet run --project src/Fpp.Lsp/Fpp.Lsp.fsproj`, which needs the .NET SDK.
