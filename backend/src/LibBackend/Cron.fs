/// Supports "crons" - toplevels that are triggered on a set schedule
module LibBackend.Cron

open System.Threading.Tasks
open FSharp.Control.Tasks

open Npgsql.FSharp
open Npgsql
open Db

open Prelude
open Prelude.Tablecloth
open Tablecloth

module Telemetry = LibService.Telemetry
module PT = LibExecution.ProgramTypes
module PTParser = LibExecution.ProgramTypesParser
module RT = LibExecution.RuntimeTypes


/// folds over the list [l] with function [f], summing the
/// values of the returned (int * int) tuple from each call
let sumPairs (l : (int * int) list) : int * int =
  List.fold (0, 0) (fun (a', b') (a, b) -> (a + a', b + b')) l


type CronScheduleData = Serialize.CronScheduleData

let lastRanAt (cron : CronScheduleData) : Task<Option<NodaTime.Instant>> =
  Sql.query
    "SELECT ran_at
       FROM cron_records
       WHERE tlid = @tlid
       AND canvas_id = @canvasID
       ORDER BY id DESC
       LIMIT 1"
  |> Sql.parameters [ "tlid", Sql.tlid cron.tlid
                      "canvasID", Sql.uuid cron.canvasID ]
  |> Sql.executeRowOptionAsync (fun read -> read.instantWithoutTimeZone "ran_at")

/// `lastRanAt` for many crons in one query (the same per-cron lookup, done
/// server-side through the (tlid, canvas_id, id DESC) index). Crons that never
/// ran are absent from the result.
let lastRanAtMany
  (crons : List<CronScheduleData>)
  : Task<Map<CanvasID * tlid, NodaTime.Instant>> =
  task {
    if List.isEmpty crons then
      return Map.empty
    else
      let! rows =
        Sql.query
          "SELECT c.canvas_id, c.tlid, r.ran_at
             FROM unnest(@canvasIDs::uuid[], @tlids::bigint[]) AS c(canvas_id, tlid)
             CROSS JOIN LATERAL
               (SELECT ran_at
                  FROM cron_records
                 WHERE tlid = c.tlid
                   AND canvas_id = c.canvas_id
                 ORDER BY id DESC
                 LIMIT 1) r"
        |> Sql.parameters [ "canvasIDs",
                            Sql.uuidArray (
                              crons |> List.map (fun c -> c.canvasID) |> Array.ofList
                            )
                            "tlids",
                            Sql.idArray (crons |> List.map (fun c -> c.tlid)) ]
        |> Sql.executeAsync (fun read ->
          ((read.uuid "canvas_id", read.id "tlid"),
           read.instantWithoutTimeZone "ran_at"))
      return Map.ofList rows
  }


let convertInterval (interval : PT.Handler.CronInterval) : NodaTime.Period =
  match interval with
  | PT.Handler.EveryDay -> NodaTime.Period.FromDays 1
  | PT.Handler.EveryWeek -> NodaTime.Period.FromWeeks 1
  | PT.Handler.EveryFortnight -> NodaTime.Period.FromWeeks 2
  | PT.Handler.EveryHour -> NodaTime.Period.FromHours 1
  | PT.Handler.Every12Hours -> NodaTime.Period.FromHours 12
  | PT.Handler.EveryMinute -> NodaTime.Period.FromMinutes 1


type NextExecution =
  { scheduledRunAt : Option<NodaTime.Instant>
    /// The interval is copied to this record for logging only
    interval : Option<NodaTime.Period> }

/// Whether the cron should run now, given when it last ran
let executionCheckFromLastRun
  (cron : CronScheduleData)
  (lastRan : Option<NodaTime.Instant>)
  : Option<NextExecution> =
  let now = NodaTime.Instant.now ()

  match lastRan with
  | None ->
    // we should always run if we've never run before
    Some { scheduledRunAt = Some now; interval = None }
  | Some lrt ->
    // Example:
    //   last_ran_at = 16:00
    //   interval: 1 hour
    //   now: 16:30
    //   therefore:
    //     shouldRunAfter is 17:01
    //     and we should run once now >= shouldRunAfter
    let period = convertInterval cron.interval
    let shouldRunAfter = lrt + period.ToDuration()

    if now >= shouldRunAfter then
      Some { scheduledRunAt = Some shouldRunAfter; interval = Some period }
    else
      None

let executionCheck (cron : CronScheduleData) : Task<Option<NextExecution>> =
  task {
    let! lastRan = lastRanAt cron
    return executionCheckFromLastRun cron lastRan
  }


let recordExecution (cron : CronScheduleData) : Task<unit> =
  Sql.query
    "INSERT INTO cron_records
    (tlid, canvas_id)
    VALUES (@tlid, @canvasID)"
  |> Sql.parameters [ "tlid", Sql.tlid cron.tlid
                      "canvasID", Sql.uuid cron.canvasID ]
  |> Sql.executeStatementAsync


/// Check if a given cron spec should execute now, and if so, enqueue it.
///
/// Returns true/false whether the cron was enqueued, so we can count it later
let checkAndScheduleWorkForCron
  (lastRan : Option<NodaTime.Instant>)
  (cron : CronScheduleData)
  : Task<bool> =
  task {
    match executionCheckFromLastRun cron lastRan with
    | Some check ->
      use span = Telemetry.child "cron.enqueue" []

      // trigger execution
      if Config.triggerCrons then
        do!
          EventQueueV2.enqueue
            cron.canvasID
            "CRON"
            cron.cronName
            (PTParser.Handler.CronInterval.toString cron.interval)
            RT.DNull
        do! recordExecution cron

      // record the execution

      // It's a little silly to recalculate now when we just did
      // it in executionCheck, but maybe EventQueue.enqueue was
      // slow or something
      let now = NodaTime.Instant.now ()
      let delayMs =
        check.scheduledRunAt
        |> Option.map (fun scheduled -> (now - scheduled).TotalMilliseconds)
      let delayLog = delayMs |> Option.map (fun delay -> ("delay", delay :> obj))
      let intervalLog =
        // Floats are IEEE-754, which has a max at 2**31-1;
        // that's 24.85 days worth of milliseconds. Since our
        // longest allowed cron interval is two weeks, this is
        // fine
        check.interval
        |> Option.map (fun interval -> ("interval", interval.Milliseconds :> obj))
      let delayRatioLog =
        Option.map2
          (fun delayMs (interval : NodaTime.Period) ->
            delayMs / interval.ToDuration().TotalMilliseconds)
          delayMs
          check.interval
        |> Option.map (fun delayRatio -> ("delay_ratio", delayRatio :> obj))
      if System.Random().Next(5) = 0 then
        let attrs =
          [ ("canvas_name", cron.canvasName :> obj)
            ("tlid", cron.tlid)
            ("handler_name", cron.cronName)
            // method here to use the spec-handler name for
            // consistency with http/worker logs
            ("method", string cron.interval) ]
          @ ([ delayLog; intervalLog; delayRatioLog ] |> List.filterMap (fun a -> a))
        Telemetry.addTags attrs
      return true
    | None -> return false
  }

/// Iterates through every (non-deleted) cron `toplevel_oplist`
/// and checks to see if it should be executed, enqueuing
/// work to execute it if necessary.
let checkAndScheduleWorkForAllCrons () : Task<unit> =
  task {
    use (_span : Telemetry.Span.T) =
      Telemetry.child "checkAndScheduleWorkForAllCrons" []
    let! crons = Serialize.fetchActiveCrons ()
    // One query for every cron's last run, rather than one query per cron
    let! lastRuns = lastRanAtMany crons

    let concurrencyCount = LibService.Config.pgPoolSize
    let! enqueuedCrons =
      Task.mapWithConcurrency
        concurrencyCount
        (fun (cron : CronScheduleData) ->
          checkAndScheduleWorkForCron
            (Map.tryFind (cron.canvasID, cron.tlid) lastRuns)
            cron)
        crons
    let enqueuedCronCount = List.count Fun.identity enqueuedCrons
    Telemetry.addTags [ ("crons.checked", List.length crons)
                        ("crons.scheduled", enqueuedCronCount) ]
    return ()
  }
