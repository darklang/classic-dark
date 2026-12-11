# Wasm

Some of Dark's "backend" F# source code is compiled to WebAssemby to be usable by our ReScript/JS client. Currently, this is only used to expose one "EvalWorker" for use by "analysis" in the editor.

## Analysis

"Analysis" is the evaluation of Dark code from within the Editor itself, rather
than evaluating code against a backend server. This provides more immediate
feedback to Dark's users, while also reducing some demand from Dark's backend
servers.

There are two components to this project:

- an exposed `EvalWorker.OnMessage` function callable from JS
- the `BlazorWorker.js` script that loads and calls `EvalWorker.OnMessage`.

### EvalWorker

`Wasm.fsproj` is a `Microsoft.NET.Sdk.WebAssembly` (browser-wasm) project, AOT-compiled
to WebAssembly and loaded in a web worker by BlazorWorker.js through .NET's `dotnet.js`.
The JS bindings (`[JSExport]`/`[JSImport]`) are in `src/WasmInterop`, a small C#
project, because they need the C# source generator; its entry points call into
`Analysis.fs`, which wires them up in its `main`.

`LibExecution` is referenced/used by this project to support basic types and
evaluation of Dark code. `LibExecutionStdLib` is referenced to provide all
functions that may be run on the client (such as math, cryptography, etc.).
`BackendOnlyStdLib` is intentionally excluded, as it contains functions (such
as DB calls) that need to be run on the backend.

`Analysis.fs` exposes one function callable by the JS world: `EvalWorker.OnMessage`.

`EvalWorker.OnMessage`:

- takes a serialized request for analysis, from `BlazorWorker.js`
- deserializes the request
- evaluates the result of the request
- serializes the result
- uses a `self.postMessage` to send the results back to BlazorWorker.

### BlazorWorker.js

`BlazorWorker.js` (bundled into the editor's app.js) starts a module web worker that:

- imports `dotnet.js` from the static host (`/blazor/`, the publish output's
  `_framework/`), mapping every file it loads through `hashReplacements` so the
  CDN's content-hashed names work
- runs `Wasm`'s entry point, then calls `WasmInterop.EvalWorker.OnMessage` for each
  request from the Editor
- posts the results (from `EvalWorker.PostMessage`) back to the Editor

The name is historical: up to .NET 6 it was a port of Blazor's own loader.
