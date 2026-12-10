using System;
using System.Runtime.InteropServices.JavaScript;
using System.Runtime.Versioning;
using System.Threading.Tasks;

namespace WasmInterop;

/// Called from BlazorWorker.js, which loads this assembly in a web worker.
[SupportedOSPlatform("browser")]
public static partial class EvalWorker
{
  /// Set by Wasm's entry point.
  public static Action InitializeHandler;
  public static Func<string, Task> OnMessageHandler;

  [JSExport]
  public static void InitializeDarkRuntime() => InitializeHandler();

  [JSExport]
  public static Task OnMessage(string input) => OnMessageHandler(input);

  /// `self.postMessage` in the worker
  [JSImport("globalThis.postMessage")]
  public static partial void PostMessage(string message);
}
