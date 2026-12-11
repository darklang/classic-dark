// Handles requests for evaluating expressions
namespace Wasm.Analysis

open System
open System.Threading.Tasks

open Prelude
open Tablecloth

/// Responsible for interacting with the JS world
///
/// Exposes fns to be called to evaluate expressions,
/// and results back to JS. The JS bindings live in WasmInterop (C#).
type EvalWorker =
  static member InitializeDarkRuntime() : unit =
    Environment.SetEnvironmentVariable("TZ", "UTC")
    LibAnalysis.initSerializers ()

  /// Call `self.postMessage` in JS land
  ///
  /// Used in order to send the results of an expression back to the JS host
  static member postMessage(message : string) : unit =
    WasmInterop.EvalWorker.PostMessage message

  /// Receive request from JS host to be evaluated
  ///
  /// Once evaluated, an async call to `self.postMessage` will be made
  static member OnMessage(input : string) : Task<unit> =
    // Just here to ensure type-safety (serializers require known/allowed types)
    let postResponse (response : ClientTypes.Analysis.AnalysisResult) : unit =
      EvalWorker.postMessage (Json.Vanilla.serialize (response))

    let reportException (preamble : string) (e : exn) : unit =
      let metadata = Exception.nestedMetadata e
      let errorMessage = Exception.getMessages e |> String.concat " "

      System.Console.WriteLine($"Blazor failure: {preamble}")
      System.Console.WriteLine($"called with message: {input}")
      System.Console.WriteLine(
        $"caught exception: \"{errorMessage}\" \"{metadata}\""
      )
      let message = ($"exception: {errorMessage}, metadata: {metadata}")
      postResponse (Error(message))

    try
      // parse an analysis request, in JSON, from the JS world (BlazorWorker)
      let args =
        Json.Vanilla.deserialize<ClientTypes.Analysis.PerformAnalysisParams> input
      task {
        try
          let! result = LibAnalysis.performAnalysis args
          try
            // post the result back to the JS world
            return postResponse (Ok result)
          with
          | e -> return reportException "Error returning results" e
        with
        | e -> return reportException "Error running analysis" e
      }
    with
    | e -> Task.FromResult(reportException "Error parsing analysis request" e)


module Main =
  /// Run by BlazorWorker.js (`runMain`) before it calls into WasmInterop
  [<EntryPoint>]
  let main (_ : string []) : int =
    WasmInterop.EvalWorker.InitializeHandler <-
      System.Action(EvalWorker.InitializeDarkRuntime)
    WasmInterop.EvalWorker.OnMessageHandler <-
      System.Func<string, Task>(fun input -> EvalWorker.OnMessage input :> Task)
    0
