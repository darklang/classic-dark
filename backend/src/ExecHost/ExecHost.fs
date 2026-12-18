/// A command to run common tasks in production. Note that most tasks could/should
/// be run by creating new functions in LibDarkInternal instead. This should be
/// used for cases where that is not appropriate.
///
/// Based on https://andrewlock.net/deploying-asp-net-core-applications-to-kubernetes-part-10-creating-an-exec-host-deployment-for-running-one-off-commands/
///
/// Run with `ExecHost --help` for usage
module ExecHost

open FSharp.Control.Tasks
open System.Threading.Tasks

open Prelude
open Tablecloth

module Telemetry = LibService.Telemetry
module Rollbar = LibService.Rollbar
module CTPusher = ClientTypes.Pusher

let runMigrations () : unit =
  print $"Running migrations"
  LibBackend.Migrations.run ()

let listMigrations () : unit =
  print "Migrations needed:\n"
  LibBackend.Migrations.migrationsToRun ()
  |> List.iter (fun name -> print $" - {name}")

/// Given a username, returns a cookie to use to access Canvases
///
/// Mostly available for when Auth0 is down
let emergencyLogin (username : string) : Task<unit> =
  task {
    print $"Generating a cookie for {LibBackend.Config.cookieDomain}"
    // validate the user exists
    let username = UserName.create username
    let! _user = LibBackend.Account.getUser username
    let! authData = LibBackend.Session.insert username
    print
      $"See docs/emergency-login.md for instructions. Your values are
  Name = __session
  Value = {authData.sessionKey}
  Domain = {LibBackend.Config.cookieDomain}
  (note: initial dot is _important_)"
    return ()
  }

// ----------------------
// Password users (for installs that don't use login.darklang.com)
// ----------------------

/// Where a new password comes from. Never the command line: that ends up in shell
/// history and `ps`.
type PasswordSource =
  /// Ask twice without echoing (needs a terminal)
  | Prompt
  /// One line on stdin, for scripts
  | Stdin
  /// A random one, printed once
  | Generate

let minPasswordLength = 8

let readHidden (prompt : string) : string =
  System.Console.Error.Write(prompt : string)
  let sb = System.Text.StringBuilder()
  let mutable finished = false
  while not finished do
    let key = System.Console.ReadKey(true)
    match key.Key with
    | System.ConsoleKey.Enter -> finished <- true
    | System.ConsoleKey.Backspace -> if sb.Length > 0 then sb.Length <- sb.Length - 1
    | _ ->
      if not (System.Char.IsControl key.KeyChar) then
        sb.Append key.KeyChar |> ignore<System.Text.StringBuilder>
  System.Console.Error.WriteLine()
  sb.ToString()

/// Returns the plaintext password, and whether it was generated (so it must be shown)
let readPassword (source : PasswordSource) : Result<string * bool, string> =
  let check (password : string) =
    if String.length password < minPasswordLength then
      Error $"The password must be at least {minPasswordLength} characters"
    else
      Ok(password, false)
  match source with
  | Generate -> Ok(randomString 24, true)
  | Stdin ->
    System.Console.In.ReadLine() |> Option.ofObj |> Option.defaultValue "" |> check
  | Prompt ->
    if System.Console.IsInputRedirected then
      Error "No terminal to prompt on: use --password-stdin or --generate-password"
    else
      let password = readHidden "Password: "
      if readHidden "Again: " <> password then
        Error "The passwords don't match"
      else
        check password

let yesNo (b : bool) : string = if b then "y" else "n"

let printGenerated (username : string) (password : string) (generated : bool) =
  if generated then
    print $"Password for {username} (shown only this once): {password}"

/// Validates a username of an existing account, as `UserName.create` throws
let existingUser (username : string) : Task<Result<UserName.T, string>> =
  task {
    match UserName.validate username with
    | Error e -> return Error e
    | Ok _ ->
      let username = UserName.create username
      match! LibBackend.Account.getUser username with
      | Some _ -> return Ok username
      | None -> return Error $"No user '{username}'"
  }

/// Creates the account the way signup does (`Account.insertUser`: active, not
/// admin), with a password. Unlike signup it doesn't clone the getting-started
/// canvas, whose source canvas only exists on darklang.com.
let addUser
  (username : string)
  (email : string)
  (admin : bool)
  (source : PasswordSource)
  : Task<Result<unit, string>> =
  task {
    match
      UserName.newUserAllowed username
      |> Result.and_ (LibBackend.Account.validateEmail email)
      with
    | Error e -> return Error e
    | Ok () ->
      let username = UserName.create username
      let! byName = LibBackend.Account.getUser username
      let! byEmail = LibBackend.Account.getUserByEmail email
      match byName, byEmail with
      | Some _, _ -> return Error $"User '{username}' already exists"
      | _, Some other ->
        return Error $"Email '{email}' is already used by user '{other.username}'"
      | None, None ->
        match readPassword source with
        | Error e -> return Error e
        | Ok (password, generated) ->
          match! LibBackend.Account.insertUser username email (string username) None
            with
          | Error e -> return Error e
          | Ok () ->
            let! _ =
              LibBackend.Account.setPassword
                username
                (LibBackend.Password.fromPlaintext password)
            if admin then do! LibBackend.Account.setAdmin true username
            let adminText = if admin then " (admin)" else ""
            print $"Added user {username}{adminText}"
            printGenerated (string username) password generated
            return Ok()
  }

let setPassword
  (username : string)
  (source : PasswordSource)
  : Task<Result<unit, string>> =
  task {
    match! existingUser username with
    | Error e -> return Error e
    | Ok username ->
      match readPassword source with
      | Error e -> return Error e
      | Ok (password, generated) ->
        let! _ =
          LibBackend.Account.setPassword
            username
            (LibBackend.Password.fromPlaintext password)
        print $"Set the password of {username}"
        printGenerated (string username) password generated
        return Ok()
  }

let setAdmin (username : string) (admin : bool) : Task<Result<unit, string>> =
  task {
    match! existingUser username with
    | Error e -> return Error e
    | Ok username ->
      do! LibBackend.Account.setAdmin admin username
      print $"{username}: admin = {yesNo admin}"
      return Ok()
  }

let setActive (username : string) (active : bool) : Task<Result<unit, string>> =
  task {
    match! existingUser username with
    | Error e -> return Error e
    | Ok username ->
      do! LibBackend.Account.setActive active username
      print $"{username} and its canvases: active = {yesNo active}"
      return Ok()
  }

let listUsers () : Task<unit> =
  task {
    let! users = LibBackend.Account.listUsers ()
    let rows =
      [ "USERNAME", "EMAIL", "ADMIN", "ACTIVE", "CREATED" ]
      @ (users
         |> List.map (fun u ->
           (u.username, u.email, yesNo u.admin, yesNo u.active, string u.createdAt)))
    let width (f : string * string * string * string * string -> string) =
      rows |> List.map (f >> String.length) |> List.fold 0 max
    let w1 = width (fun (a, _, _, _, _) -> a)
    let w2 = width (fun (_, b, _, _, _) -> b)
    rows
    |> List.iter (fun (a, b, c, d, e) ->
      print $"{a.PadRight w1}  {b.PadRight w2}  {c.PadRight 5}  {d.PadRight 6}  {e}")
  }

/// Send multiple messages to Rollbar, to ensure our usage is generally OK
let triggerRollbar () : unit =
  let tags = [ "int", 6 :> obj; "string", "string"; "float", -0.6; "bool", true ]
  let prefix = "execHost test: "

  // Send async notification ("info" level in the rollbar UI)
  Rollbar.notify $"{prefix} notify" tags

  // Send async error
  Rollbar.sendError $"{prefix} sendError" tags

  // Send async exception
  let e = new System.Exception($"{prefix} sendException exception")
  Rollbar.sendException None tags e

/// Send a message to Rollbar that should result in a Page (notification)
/// going out
let triggerPagingRollbar () : int =
  // This one pages
  let prefix = "execHost test: "
  // Send sync exception - do this last to wait for the others
  let e = new System.Exception($"{prefix} last ditch blocking exception")
  Rollbar.lastDitchBlockAndPage $"{prefix} last ditch block and page" e

let help () : unit =
  [ "USAGE:"
    "  ExecHost emergency-login <user>"
    "  ExecHost add-user <user> <email> [--admin] [--password-stdin | --generate-password]"
    "  ExecHost set-password <user> [--password-stdin | --generate-password]"
    "  ExecHost set-admin <user> y|n"
    "  ExecHost set-active <user> y|n   (the account and all its canvases)"
    "  ExecHost list-users"
    "  ExecHost migrations list"
    "  ExecHost migrations run"
    "  ExecHost trigger-rollbar"
    "  ExecHost trigger-pageable-rollbar"
    "  ExecHost convert-st-to-rt"
    "  ExecHost help"
    ""
    "Without a password flag, add-user and set-password prompt for one (not echoed)." ]
  |> List.join "\n"
  |> print

type Options =
  | EmergencyLogin of string
  | AddUser of username : string * email : string * admin : bool * PasswordSource
  | SetPassword of username : string * PasswordSource
  | SetAdmin of username : string * bool
  | SetActive of username : string * bool
  | ListUsers
  | MigrationList
  | MigrationsRun
  | TriggerRollbar
  | TriggerPagingRollbar
  | InvalidUsage
  | ConvertST2RT of string
  | ConvertST2RTAll
  | Help

/// The flags of add-user / set-password: whether `--admin` was given, and the
/// password source
let parsePasswordFlags (flags : List<string>) : Option<bool * PasswordSource> =
  let given = Set.ofList flags
  let known = Set.ofList [ "--admin"; "--password-stdin"; "--generate-password" ]
  let has flag = Set.contains flag given
  if List.length flags <> Set.count given
     || not (Set.isSubset given known)
     || (has "--password-stdin" && has "--generate-password") then
    None
  else
    let source =
      if has "--password-stdin" then Stdin
      elif has "--generate-password" then Generate
      else Prompt
    Some(has "--admin", source)

let parseYesNo (arg : string) : Option<bool> =
  match arg with
  | "y" -> Some true
  | "n" -> Some false
  | _ -> None

let parse (args : string []) : Options =
  let orInvalid (option : Option<Options>) = Option.defaultValue InvalidUsage option
  match List.ofArray args with
  | [ "emergency-login"; username ] -> EmergencyLogin username
  | "add-user" :: username :: email :: flags ->
    parsePasswordFlags flags
    |> Option.map (fun (admin, source) -> AddUser(username, email, admin, source))
    |> orInvalid
  | "set-password" :: username :: flags ->
    // --admin is only for add-user
    parsePasswordFlags flags
    |> Option.bind (fun (admin, source) ->
      if admin then None else Some(SetPassword(username, source)))
    |> orInvalid
  | [ "set-admin"; username; yn ] ->
    parseYesNo yn
    |> Option.map (fun admin -> SetAdmin(username, admin))
    |> orInvalid
  | [ "set-active"; username; yn ] ->
    parseYesNo yn
    |> Option.map (fun active -> SetActive(username, active))
    |> orInvalid
  | [ "list-users" ] -> ListUsers
  | [ "migrations"; "list" ] -> MigrationList
  | [ "migrations"; "run" ] -> MigrationsRun
  | [ "trigger-rollbar" ] -> TriggerRollbar
  | [ "trigger-paging-rollbar" ] -> TriggerPagingRollbar
  | [ "convert-st-to-rt"; "all" ] -> ConvertST2RTAll
  | [ "convert-st-to-rt"; canvasName ] -> ConvertST2RT canvasName
  | [ "help" ] -> Help
  | _ -> InvalidUsage

let usesDB (options : Options) =
  match options with
  | EmergencyLogin _
  | AddUser _
  | SetPassword _
  | SetAdmin _
  | SetActive _
  | ListUsers
  | MigrationList
  | MigrationsRun -> true
  | TriggerRollbar
  | TriggerPagingRollbar
  | InvalidUsage
  | ConvertST2RT _
  | ConvertST2RTAll
  | Help -> false

let convertToRT (canvasName : string) : Task<unit> =
  task {
    let canvasName = CanvasName.createExn canvasName
    let! canvasInfo = LibBackend.Canvas.getMetaExn canvasName
    let! canvas = LibBackend.Canvas.loadAll canvasInfo
    let _program = LibBackend.Canvas.toProgram canvas
    let _handlers =
      canvas.handlers
      |> Map.values
      |> List.map (fun h -> LibExecution.ProgramTypesToRuntimeTypes.Handler.toRT h)
    return ()
  }





let exitCode (result : Result<unit, string>) : int =
  match result with
  | Ok () -> 0
  | Error e ->
    print $"Error: {e}"
    1

let run (options : Options) : Task<int> =
  task {
    // Track calls to this
    use _ = Telemetry.createRoot "ExecHost run"
    Telemetry.addTags [ "options", options ]
    Rollbar.notify "execHost called" [ "options", string options ]

    match options with

    | EmergencyLogin username ->
      Rollbar.notify "emergencyLogin called" [ "username", username ]
      do! emergencyLogin username
      return 0

    | AddUser (username, email, admin, source) ->
      return! addUser username email admin source |> Task.map exitCode

    | SetPassword (username, source) ->
      return! setPassword username source |> Task.map exitCode

    | SetAdmin (username, admin) ->
      return! setAdmin username admin |> Task.map exitCode

    | SetActive (username, active) ->
      return! setActive username active |> Task.map exitCode

    | ListUsers ->
      do! listUsers ()
      return 0

    | MigrationList ->
      listMigrations ()
      return 0

    | MigrationsRun ->
      runMigrations ()
      return 0

    | TriggerRollbar ->
      triggerRollbar ()
      // The async operations go in a queue, and I don't know how to block until
      // the queue is empty.
      do! Task.Delay 5000
      return 0

    | TriggerPagingRollbar -> return triggerPagingRollbar ()

    | ConvertST2RT canvasName ->
      do! convertToRT canvasName
      return 0

    | ConvertST2RTAll ->
      let! allCanvases = LibBackend.Serialize.currentHosts ()
      do! Task.iterWithConcurrency 25 convertToRT allCanvases
      return 0


    | Help ->
      help ()
      return 0

    | InvalidUsage ->
      print "Invalid usage!!\n"
      help ()
      return 1
  }

let initSerializers () =
  // allow universally-serializable types
  Json.Vanilla.allow<pos> "Prelude"

  // one-off types used internally
  // we probably don't need most of these, but it's key that ExecHost doesn't ever
  // fail, so we're extra-cautious, and include _everything_.
  Json.Vanilla.allow<LibExecution.ProgramTypes.Oplist> "Canvas.loadJsonFromDisk"
  Json.Vanilla.allow<LibExecution.ProgramTypes.Position> "Canvas.saveTLIDs"
  Json.Vanilla.allow<LibExecution.DvalReprInternalNew.RoundtrippableSerializationFormatV0.Dval>
    "RoundtrippableSerializationFormatV0.Dval"
  Json.Vanilla.allow<LibBackend.Analytics.HeapIOMetadata> "heap.io metadata"
  Json.Vanilla.allow<LibBackend.EventQueueV2.NotificationData> "eventqueue storage"
  Json.Vanilla.allow<LibBackend.PackageManager.ParametersDBFormat> "PackageManager"
  Json.Vanilla.allow<LibBackend.Session.JsonData> "LibBackend session db storage"
  Json.Vanilla.allow<LibService.Rollbar.HoneycombJson> "Rollbar"

  // for Pusher.com payloads
  Json.Vanilla.allow<CTPusher.Payload.NewTrace> "Pusher"
  Json.Vanilla.allow<CTPusher.Payload.NewStaticDeploy> "Pusher"
  Json.Vanilla.allow<CTPusher.Payload.New404> "Pusher"
  Json.Vanilla.allow<CTPusher.Payload.AddOpV1> "Pusher"
  //Json.Vanilla.allow<CTPusher.Payload.AddOpV1PayloadTooBig> "Pusher" // this is so-far unused
  Json.Vanilla.allow<CTPusher.Payload.UpdateWorkerStates> "Pusher"

[<EntryPoint>]
let main (args : string []) : int =
  let name = "ExecHost"
  try
    initSerializers ()
    LibService.Init.init name
    Telemetry.Console.loadTelemetry name Telemetry.TraceDBQueries
    let options = parse args
    if usesDB options then
      (LibBackend.Init.init LibBackend.Init.WaitForDB name).Result
    let result = (run options).Result
    LibService.Init.shutdown name
    result
  with
  | e ->
    // Don't reraise or report as ExecHost is only run interactively
    printException "" [] e
    LibService.Init.shutdown name
    1
