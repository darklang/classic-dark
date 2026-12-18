///
module ApiServer.Login

open Microsoft.AspNetCore
open Microsoft.AspNetCore.Http
open Microsoft.AspNetCore.Http.Extensions

open System.Threading.Tasks
open FSharp.Control.Tasks

open Prelude
open Tablecloth

open Http


module Config = LibBackend.Config
module Session = LibBackend.Session
module Account = LibBackend.Account

// --------------------
// Cookie stuff
// --------------------

// get the domain of a request
let domain (ctx : HttpContext) : string =
  // For why we use 'darklang.com' and not '.darklang.com', see
  // https://www.mxsasha.eu/blog/2014/03/04/definitive-guide-to-cookie-domains/
  // tl;dr: with a leading-dot was the specified behavior prior to
  // RFC6265 (2011), and in theory is still okay because the leading
  // dot is ignored, but .darklang.localhost doesn't work and
  // darklang.localhost does, so ... no leading dot works better for
  // us.
  ctx.GetHeader "host"
  |> Option.unwrap "darklang.com"
  // Host: darklang.localhost:9000 is properly set in-cookie as
  // "darklang.localhost", the cookie domain doesn't want the
  // port
  |> FsRegEx.replace ":[0-9]+$" ""

let cookieOptionsFor (ctx : HttpContext) =
  let options = CookieOptions()
  // With login.darklang.com (production), the cookie is set there for the whole of
  // darklang.com, and logout clears it the same way. Otherwise it's only this host's, not its
  // subdomains', which could be anyone's canvas (a custom domain).
  if Config.useLoginDarklangComForLogin then options.Domain <- domain ctx
  options.HttpOnly <- true
  options.Secure <- Config.useHttps
  options.SameSite <- SameSiteMode.Lax
  options.Path <- "/"
  options.MaxAge <- System.TimeSpan(0, 0, 604800)
  options


// --------------------
// Logout
// --------------------

/// API endpoint to log out of a User's session
let logout : HttpHandler =
  (fun (ctx : HttpContext) ->
    // TODO move these into config urls
    task {
      try
        // if no session data, continue without deleting it
        let sessionData = loadSessionData ctx
        do! Session.clear sessionData.key
      with
      | _ -> ()

      ctx.Response.Cookies.Delete(Session.cookieKey, cookieOptionsFor ctx)
      let url =
        if Config.useLoginDarklangComForLogin then
          "https://login.darklang.com/logout"
        else
          "/login"
      ctx.Response.Redirect(url, false)
      return ()
    })



// --------------------
// Login
// --------------------
let loginUiTemplate : string = LibBackend.File.readfile Config.Templates "login.html"

/// API endpoint that returns the HTML login page
let loginPage (ctx : HttpContext) : Task =
  task {
    print "loginPage"
    // CLEANUP move these into config urls
    if Config.useLoginDarklangComForLogin then
      ctx.Response.Redirect("https://login.darklang.com", false)
      return ()
    else
      // logged out login page
      return!
        Middleware.htmlMiddleware
          (htmlHandler (fun _ctx -> Task.FromResult loginUiTemplate))
          ctx

  }


/// Brute-force protection for POST /login (only installs without login.darklang.com have
/// it): failed attempts are counted per client address and per username in a sliding window,
/// in memory. Past the limit, the password isn't even checked until older failures expire.
/// The per-username limit doesn't apply to an address that has logged in to that account
/// before, so a flood of failures can't lock its owner out.
module LoginLimits =
  type private Failures = System.Collections.Generic.Queue<System.DateTime>

  let window = System.TimeSpan.FromMinutes 15.0
  let maxPerClient = 10
  let maxPerAccount = 20

  let private failures =
    System.Collections.Concurrent.ConcurrentDictionary<string, Failures>()

  let private recent (key : string) (now : System.DateTime) : int =
    match failures.TryGetValue key with
    | true, q ->
      lock q (fun () ->
        while q.Count > 0 && q.Peek() < now - window do
          q.Dequeue() |> ignore<System.DateTime>
        q.Count)
    | _ -> 0

  let private keys (client : string) (account : string) =
    [ ("client:" + client, maxPerClient)
      ("account:" + String.toLowercase account, maxPerAccount) ]

  // client + account pairs that logged in, and when (kept a month)
  let private known =
    System.Collections.Concurrent.ConcurrentDictionary<string, System.DateTime>()

  let private pair (client : string) (account : string) =
    client + " " + String.toLowercase account

  let isLimited (client : string) (account : string) : bool =
    let now = System.DateTime.UtcNow
    let knownHere =
      match known.TryGetValue(pair client account) with
      | true, at -> at > now.AddDays -30.0
      | _ -> false
    keys client account
    |> List.exists (fun (k, max) ->
      not (knownHere && k.StartsWith "account:") && recent k now >= max)

  let recordSuccess (client : string) (account : string) : unit =
    if known.Count > 100000 then known.Clear()
    known[pair client account] <- System.DateTime.UtcNow

  let recordFailure (client : string) (account : string) : unit =
    let now = System.DateTime.UtcNow
    // Don't let a flood of made-up usernames grow this without bound
    if failures.Count > 100000 then
      for KeyValue (k, _) in failures do
        if recent k now = 0 then failures.TryRemove k |> ignore<bool * Failures>
    for (k, _) in keys client account do
      let q = failures.GetOrAdd(k, (fun _ -> Failures()))
      lock q (fun () -> q.Enqueue now)

/// The client's address: the last X-Forwarded-For entry, which Caddy adds (any earlier ones
/// came from the client and could be anything), else the connection's.
let clientAddress (ctx : HttpContext) : string =
  match ctx.GetHeader "x-forwarded-for" with
  | Some xff when xff.Trim() <> "" ->
    let entries = xff.Split ','
    entries[ entries.Length - 1 ].Trim()
  | _ -> string ctx.Connection.RemoteIpAddress

/// Only paths on this site: "/a/foo", not "https://elsewhere" or "//elsewhere".
let safeRedirect (redirect : string) : string =
  if
    redirect.StartsWith "/"
    && not (redirect.StartsWith "//")
    && not (redirect.StartsWith "/\\")
    && not (Seq.exists System.Char.IsControl redirect) // browsers drop tabs: "/\t/x" = "//x"
  then
    redirect
  else
    ""

/// Is the form from another site? (Login CSRF.) Browsers send Origin on form POSTs.
let fromOtherSite (ctx : HttpContext) : bool =
  match ctx.GetHeader "origin" with
  | Some origin when origin <> "" && origin <> "null" ->
    let host = ctx.GetHeader "host" |> Option.unwrap ""
    match System.Uri.TryCreate(origin, System.UriKind.Absolute) with
    | true, uri -> uri.Authority <> host && uri.Host <> host
    | _ -> true
  | _ -> false

/// API endpoint to handle a Login request, given credentials
let loginHandler (ctx : HttpContext) : Task =
  task {
    let usernameOrEmail = ctx.GetFormValue "username" |> Option.unwrap ""
    let password = ctx.GetFormValue "password" |> Option.unwrap ""

    let redirect =
      ctx.GetFormValue "redirect"
      |> Option.unwrap ""
      |> System.Web.HttpUtility.UrlDecode
      |> safeRedirect

    let client = clientAddress ctx

    let fail (message : string) =
      let redirect = if redirect = "" then [] else [ "redirect", redirect ]
      let error = [ "error", message ]
      let qs = Http.queryString (redirect @ error)
      ctx.Response.Redirect($"/login?{qs}", false)

    if fromOtherSite ctx then
      ctx.Response.StatusCode <- 403
      return ()
    else if usernameOrEmail.Length > 256 || password.Length > 1024 then
      fail "Invalid username or password"
      return ()
    else if LoginLimits.isLimited client usernameOrEmail then
      fail "Too many failed attempts. Try again in a few minutes."
      return ()
    else
      match! Account.authenticate usernameOrEmail password with
      | None ->
        LoginLimits.recordFailure client usernameOrEmail
        fail "Invalid username or password"
        return ()
      | Some username ->
        LoginLimits.recordSuccess client usernameOrEmail
        let! sessionData = Session.insert (UserName.create username)

        ctx.Response.Cookies.Append(
          Session.cookieKey,
          sessionData.sessionKey,
          cookieOptionsFor ctx
        )

        let location = if redirect = "" then $"/a/{username}" else redirect
        ctx.Response.Redirect(location, false)
        return ()
  }
