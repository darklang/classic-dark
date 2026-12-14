/// The editor's live updates, sent to a self-hosted Pusher-compatible server (Soketi)
module LibBackend.Pusher

open System.Threading.Tasks
open FSharp.Control.Tasks

open Prelude
open Tablecloth

module AT = LibExecution.AnalysisTypes
module FireAndForget = LibService.FireAndForget

let private makeClient (hostAndPort : string) : PusherServer.Pusher =
  let settings = Config.pusherSettings.Force()
  let host, port =
    match hostAndPort.Split ':' with
    | [| h; p |] -> h, int p
    | _ -> hostAndPort, 80
  let options = PusherServer.PusherOptions()
  options.HostName <- host
  options.Port <- port
  options.Encrypted <- false // plain HTTP on the private network
  // Use the raw serializer and expect everywhere to serialize appropriately
  options.set_JsonSerializer (PusherServer.RawBodySerializer())
  PusherServer.Pusher(settings.appID, settings.key, settings.secret, options)

/// None when no server is configured (live updates off)
let pusherClient : Lazy<Option<PusherServer.Pusher>> =
  lazy
    (match Config.pusherServerHost with
     | Some hostAndPort -> Some(makeClient hostAndPort)
     | None -> None)

type Event =
  | NewTrace of trace : AT.TraceID.T * tlids : List<tlid>
  | NewStaticDeploy of asset : StaticAssets.StaticDeploy
  | New404 of TraceInputs.F404
  | AddOpV1 of Op.AddOpParamsV1 * Op.AddOpResultV1
  //| AddOpPayloadTooBig of List<tlid> // this is so-far unused.
  | UpdateWorkerStates of QueueSchedulingRules.WorkerStates.T
  | CustomEvent of eventName : string * payload : string

type EventNameAndPayload = { EventName : string; Payload : string }

// We sometimes need _only_ the event name, and serialization of the payload
// may be expensive, so include a function that _just_ gets the event name.
type PusherEventSerializer =
  { EventName : Event -> string
    Serialize : Event -> EventNameAndPayload }


/// <summary>Send an event to the editor (no-op when live updates are off).</summary>
///
/// <remarks>
/// This is fired in the background, and does not take any time from the current thread.
/// You cannot wait for it, by design.
///
/// Payloads over 10240 bytes will not be sent. If there's a risk of a payload being
/// over this size, include a 'fallback' event to process in such a case. This will
/// probably result in some data being manually fetched/refreshed, rather than
/// "pushing" the data.
/// </remarks>
let push
  (eventSerializer : PusherEventSerializer)
  (canvasID : CanvasID)
  (event : Event)
  (_fallback : Option<Event>)
  : unit =
  FireAndForget.fireAndForgetTask
    $"pusher: {eventSerializer.EventName event}"
    (fun () ->
      let handleEvent (event : EventNameAndPayload) =
        task {
          // TODO: make channels private and end-to-end encrypted in order to add public canvases
          match Lazy.force pusherClient with
          | None -> return ()
          | Some client ->
            let channel = $"canvas_{canvasID}"

            let! (_ : PusherServer.ITriggerResult) =
              client.TriggerAsync(channel, event.EventName, event.Payload)

            return ()
        }

      let serialized = eventSerializer.Serialize event

      if String.length serialized.Payload > 10240 then
        // TODO: this sort of functionality was outlined before, but never actually
        // used. We need to test this and update the client to handle the payloads.
        // (note: make sure you remove the payload from the 'ignores' list of TestJsonEncoding.res)

        // match fallback with
        // | None -> printfn "Uh oh!"
        // | Some fallback -> eventSerializer fallback |> handleEvent
        Task.FromResult()
      else
        handleEvent serialized)

let jsConfigString =
  // CLEANUP use JSON serialization
  // The editor's bundled pusher-js always dials ws-<cluster>.pusher.com; ui.html rewrites
  // that to browserUrl, so the cluster name is only a placeholder.
  match Config.pusherServerHost, Config.pusherBrowserUrl with
  | Some _, Some url ->
    let key = Config.pusherSettings.Force().key
    $"{{enabled: true, key: '{key}', cluster: 'us2', browserUrl: '{url}'}}"
  | _ -> "{enabled: false}"
