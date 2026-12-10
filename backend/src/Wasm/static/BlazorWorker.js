// Loads the Dark analysis code (backend/src/Wasm, compiled to WebAssembly by
// .NET) in a web worker, and passes messages to and from it.
//
// The worker loads `dotnet.js` from the static host (backend/static/blazor/,
// copied from the Wasm publish output's _framework/ directory), starts the .NET
// runtime, runs Wasm's entry point (which wires up the handlers), and then calls
// the [JSExport]ed functions in WasmInterop.EvalWorker.
//
// `staticUrl` and `hashReplacements` are globals set by ui.html.
//
// The name is historical: this used to be a copy of Blazor's .NET 6 loader.

window.BlazorWorker = (function () {
  // The worker's code. It is kept as a string so the bundler (browserify) doesn't
  // need to understand `import()`, and so it can be started from a blob URL.
  const workerSource = `
    let toUri = null;
    let messageHandler = null;
    const pending = [];

    const reportError = err => {
      self.postMessage({ type: "blazorError", err: String(err && err.stack || err) });
    };

    async function start(appRoot, hashReplacements) {
      // Map a file in the publish output's _framework/ directory to the URL it is
      // served at (possibly with a content hash in its name).
      toUri = file => {
        file = "/blazor/" + file.replace(/^.*_framework\\//, "").replace(/^\\.\\//, "");
        const hashed = hashReplacements[file] || file;
        return appRoot + hashed;
      };

      const { dotnet } = await import(toUri("dotnet.js"));
      const runtime = await dotnet
        .withResourceLoader((_type, name, _defaultUri, _integrity, _behavior) =>
          toUri(name),
        )
        .create();

      // Wasm's entry point sets up the handlers that the exports call
      await runtime.runMain();
      const exports = await runtime.getAssemblyExports("WasmInterop.dll");
      const evalWorker = exports.WasmInterop.EvalWorker;
      evalWorker.InitializeDarkRuntime();

      messageHandler = data => {
        evalWorker.OnMessage(data).catch(reportError);
      };
      pending.splice(0).forEach(messageHandler);

      // Send a message to indicate initialization complete
      self.postMessage("darkWebWorkerInitializedMessage");
    }

    // Use addEventListener, not self.onmessage: the .NET runtime doesn't finish
    // starting if self.onmessage is set.
    self.addEventListener("message", msg => {
      const data = msg.data;
      if (data && data.type === "darkWebWorkerInit") {
        start(data.appRoot, data.hashReplacements).catch(reportError);
      } else if (messageHandler) {
        messageHandler(data);
      } else {
        pending.push(data);
      }
    });
    self.addEventListener("error", reportError);
  `;

  let worker = null;

  const initWorker = function (
    initCallback,
    onMessageCallback,
    onErrorCallback,
  ) {
    const blob = new Blob([workerSource], {
      type: "application/javascript",
    });
    // A module worker, as dotnet.js is an ES module
    worker = new Worker(URL.createObjectURL(blob), { type: "module" });
    // The old loader leaked the worker as the global `worker`, and the editor's
    // warm-up (initializeBlazorWorker in client/src/appsupport.js) uses it.
    window.worker = worker;

    worker.onmessage = function (ev) {
      if (ev.data.type === "blazorError") {
        onErrorCallback(ev.data.err);
      } else if (ev.data === "darkWebWorkerInitializedMessage") {
        initCallback();
      } else {
        onMessageCallback(ev);
      }
    };
    worker.onerror = function (ev) {
      onErrorCallback(ev.message || ev);
    };

    worker.postMessage({
      type: "darkWebWorkerInit",
      appRoot: `${window.location.protocol}//${staticUrl}`,
      hashReplacements: hashReplacements,
    });
  };

  const postMessage = function (message) {
    worker.postMessage(message);
  };

  return {
    initWorker,
    postMessage,
  };
})();
