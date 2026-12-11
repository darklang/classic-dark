module BackendOnlyStdLib.HttpErrorMessages

// User code sees the text of .NET's HTTP exceptions as error values, so it must not
// change when .NET does. This maps messages that newer .NET versions word
// differently back to the wording users got under .NET 6.

open System.Net.Http

open Prelude

/// .NET 6 -> .NET 10 wording changes, keyed by the newer message.
let private dotnet6Wording : Map<string, string> =
  Map [ // A request through the egress proxy whose CONNECT fails (e.g. the
        // proxy refuses a blocked or unknown host).
        "An error occurred while establishing a connection to the proxy tunnel.",
        "The request was aborted." ]

/// The messages of [e] and its inner exceptions, joined with spaces, in .NET 6's
/// wording.
let ofHttpRequestException (e : HttpRequestException) : string =
  e
  |> Exception.getMessages
  |> List.map (fun m -> Map.tryFind m dotnet6Wording |> Option.defaultValue m)
  |> String.concat " "
