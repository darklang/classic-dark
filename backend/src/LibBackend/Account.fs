/// Functions related to Accounts/Users
module LibBackend.Account

open System.Threading.Tasks
open FSharp.Control.Tasks
open Npgsql.FSharp
open Npgsql

open Prelude
open Tablecloth
open Db

module RT = LibExecution.RuntimeTypes
module DvalReprInternalDeprecated = LibExecution.DvalReprInternalDeprecated

// **********************
// Types
// **********************

type Account =
  { username : UserName.T
    password : Password.T
    email : string
    name : string }

type UserInfo =
  { username : UserName.T
    name : string
    admin : bool
    email : string
    id : UserID }

type UserInfoAndCreatedAt =
  { username : UserName.T
    name : string
    admin : bool
    email : string
    id : UserID
    createdAt : NodaTime.Instant }

let userInfoToPerson (ui : UserInfo) : LibService.Rollbar.Person =
  Some { id = ui.id; username = Some ui.username }


// **********************
// Adding
// **********************

let validateEmail (email : string) : Result<unit, string> =
  // just checking it's roughly the shape of an email
  let reString = "^.+@.+\\..+$"

  if FsRegEx.isMatch reString email then
    Ok()
  else
    Error($"Invalid email '{email}'")


let validateAccount (account : Account) : Result<unit, string> =
  UserName.newUserAllowed (string account.username)
  |> Result.and_ (validateEmail account.email)

// Passwords set here are only valid locally;
// production uses Auth0 to check access
let upsertAccount (admin : bool) (account : Account) : Task<Result<unit, string>> =
  task {
    match validateAccount account with
    | Ok () ->
      return!
        Sql.query
          "INSERT INTO accounts
             (id, username, name, email, admin, password, keep_active)
             VALUES
             (@id, @username, @name, @email, @admin, @password, @keep_active)
             ON CONFLICT (username)
             DO UPDATE SET name = EXCLUDED.name,
                           email = EXCLUDED.email,
                           password = EXCLUDED.password"
        |> Sql.parameters [ "id", Sql.uuid (System.Guid.NewGuid())
                            "username", Sql.string (string account.username)
                            "admin", Sql.bool admin
                            "name", Sql.string account.name
                            "email", Sql.string account.email
                            ("password", account.password |> string |> Sql.string)
                            "keep_active", Sql.bool true ]
        |> Sql.executeStatementAsync
        |> Task.map Ok
    | Error _ as result -> return result
  }

let upsertAdmin = upsertAccount true
let upsertNonAdmin = upsertAccount false

// Any external calls to this should also call Analytics.identifyUser;
// we can't do it here because that sets up a module dependency cycle
// CLEANUP remove the separate user creation functions
let insertUser
  (username : UserName.T)
  (email : string)
  (name : string)
  (analyticsMetadata : Option<RT.DvalMap>)
  : Task<Result<unit, string>> =
  task {
    let account =
      // As of the move to auth0, we  no longer store passwords in postgres. We do
      // still use postgres locally, which is why we're not removing the field
      // entirely. Local account creation is done in
      // upsertAccount/upsertAdmin, so using Password.invalid here does
      // not affect that
      { username = username
        password = Password.invalid
        email = email
        name = name }

    match validateAccount account with
    | Ok () ->
      let analyticsMetadata = analyticsMetadata |> Option.unwrap Map.empty

      try
        // insert
        do!
          Sql.query
            "INSERT INTO accounts
              (id, username, name, email, admin, password, segment_metadata, keep_active)
              VALUES
              (@id, @username, @name, @email, false, @password, @metadata, @keepActive)
              ON CONFLICT DO NOTHING"
          |> Sql.parameters [ "id", Sql.uuid (System.Guid.NewGuid())
                              "username", Sql.string (string username)
                              "name", Sql.string name
                              "email", Sql.string email
                              ("password", Sql.string (string Password.invalid))
                              ("metadata",
                               Sql.jsonb (
                                 DvalReprInternalDeprecated.toInternalQueryableV1
                                   analyticsMetadata
                               ))
                              "keepActive", Sql.bool true ]
          |> Sql.executeStatementAsync

        // verify insert worked
        let! accountExists =
          // CLEANUP: if this was added with a different email/name/etc this won't pick it up
          Sql.query
            "SELECT TRUE from ACCOUNTS
              WHERE username = @username
                AND name = @name
                AND email = @email
                AND password = @password"
          |> Sql.parameters [ "username", Sql.string (string username)
                              "name", Sql.string name
                              "email", Sql.string email
                              ("password", Sql.string (string Password.invalid)) ]
          |> Sql.executeExistsAsync

        if accountExists then
          return Ok()
        else
          return
            Error "Insert failed, probably because the username is already taken."
      with
      | e ->
        // CLEANUP this is a bad error message
        return Error e.Message
    // return Error "Insert failed, probably because the username is already taken."
    | Error e -> return Error e
  }






// **********************
// Querying
// **********************

let userIDForUserName (username : UserName.T) : Task<UserID> =
  Sql.query
    "SELECT id
       FROM accounts
       WHERE accounts.username = @username"
  |> Sql.parameters [ "username", Sql.string (string username) ]
  |> Sql.executeRowOptionAsync (fun read -> read.uuid "id")
  |> Task.map (fun user ->
    match user with
    | Some v -> v
    | None -> Exception.raiseGrandUser "User not found")

let usernameForUserID (userID : UserID) : Task<Option<UserName.T>> =
  Sql.query
    "SELECT username
     FROM accounts
     WHERE accounts.id = @userid"
  |> Sql.parameters [ "userid", Sql.uuid userID ]
  |> Sql.executeRowOptionAsync (fun read -> read.string "username" |> UserName.create)

let getUser (username : UserName.T) : Task<Option<UserInfo>> =
  Sql.query
    "SELECT name, email, admin, id
     FROM accounts
     WHERE accounts.username = @username"
  |> Sql.parameters [ "username", Sql.string (string username) ]
  |> Sql.executeRowOptionAsync (fun read ->
    { username = username
      name = read.string "name"
      email = read.string "email"
      admin = read.bool "admin"
      id = read.uuid "id" })

let getUserCreatedAt (username : UserName.T) : Task<NodaTime.Instant> =
  Sql.query
    "SELECT created_at
     FROM accounts
     WHERE accounts.username = @username"
  |> Sql.parameters [ "username", Sql.string (string username) ]
  |> Sql.executeRowAsync (fun read -> read.instantWithoutTimeZone "created_at")

/// We're winding down Darklang-Classic;
/// should this account be kept alive during brownouts, and beyond?
let shouldAccountBeKeptActive (id : UserID) : Task<bool> =
  Sql.query "SELECT keep_active FROM accounts WHERE id = @id"
  |> Sql.parameters [ "id", Sql.uuid id ]
  |> Sql.executeRowAsync (fun read -> read.bool "keep_active")

let getUserAndCreatedAtAndAnalyticsMetadata
  (username : UserName.T)
  : Task<Option<UserInfoAndCreatedAt * Option<string>>> =
  Sql.query
    "SELECT name, email, admin, created_at, id, segment_metadata
     FROM accounts
     WHERE accounts.username = @username"
  |> Sql.parameters [ "username", Sql.string (string username) ]
  |> Sql.executeRowOptionAsync (fun read ->
    { username = username
      name = read.string "name"
      email = read.string "email"
      admin = read.bool "admin"
      id = read.uuid "id"
      createdAt = read.instantWithoutTimeZone "created_at" },
    read.stringOrNone "segment_metadata")

let getUserByEmail (email : string) : Task<Option<UserInfo>> =
  Sql.query
    "SELECT name, username, admin, id
     FROM accounts
     WHERE accounts.email = @email"
  |> Sql.parameters [ "email", Sql.string email ]
  |> Sql.executeRowOptionAsync (fun read ->
    { username = UserName.create (read.string "username")
      name = read.string "name"
      email = email
      admin = read.bool "admin"
      id = read.uuid "id" })

let getUsers () : Task<List<UserName.T>> =
  Sql.query
    "SELECT username
     FROM accounts"
  |> Sql.executeAsync (fun read -> UserName.create (read.string "username"))

let isAdmin (username : UserName.T) : Task<bool> =
  Sql.query
    "SELECT TRUE
     FROM accounts
     WHERE accounts.username = @username
       AND admin = true"
  |> Sql.parameters [ "username", Sql.string (string username) ]
  |> Sql.executeExistsAsync

let setAdmin (admin : bool) (username : UserName.T) : Task<unit> =
  Sql.query
    "UPDATE accounts
        SET admin = @admin where username = @username"
  |> Sql.parameters [ "admin", Sql.bool admin
                      "username", Sql.string (string username) ]
  |> Sql.executeStatementAsync

/// Changes only the password hash (`upsertAccount` also overwrites name and email).
/// Returns false if there is no such user.
let setPassword (username : UserName.T) (password : Password.T) : Task<bool> =
  Sql.query
    "UPDATE accounts
        SET password = @password where username = @username"
  |> Sql.parameters [ "password", Sql.string (string password)
                      "username", Sql.string (string username) ]
  |> Sql.executeNonQueryAsync
  |> Task.map (fun count -> count > 0)

/// Sets `keep_active` on the account and on every canvas it owns. Inactive accounts
/// can't use the editor, and inactive canvases aren't served or run.
let setActive (active : bool) (username : UserName.T) : Task<unit> =
  Sql.query
    "WITH account AS (
       UPDATE accounts SET keep_active = @active
        WHERE username = @username
       RETURNING id)
     UPDATE canvases SET keep_active = @active
      WHERE account_id IN (SELECT id FROM account)"
  |> Sql.parameters [ "active", Sql.bool active
                      "username", Sql.string (string username) ]
  |> Sql.executeStatementAsync

type UserSummary =
  { username : string
    email : string
    admin : bool
    active : bool
    createdAt : NodaTime.Instant }

/// All accounts, oldest first. No password hashes.
let listUsers () : Task<List<UserSummary>> =
  Sql.query
    "SELECT username, email, admin, keep_active, created_at
       FROM accounts
      ORDER BY created_at, username"
  |> Sql.executeAsync (fun read ->
    { username = read.string "username"
      email = read.string "email"
      admin = read.bool "admin"
      active = read.boolOrNone "keep_active" |> Option.defaultValue false
      createdAt = read.instantWithoutTimeZone "created_at" })

// Returns None if no valid user, or Some username _from the db_ if valid.
// Note: the input username may also be an email address. We do this because
// users input data this way and it seems silly not to allow it.
//
// No need to detect which and SQL differently; no valid username contains a
// '@', and every valid email address does. [If you say 'uucp bang path', I
// will laugh and then tell you to give me a real email address.]
//
// This function was converted from OCaml. The OCaml Libsodium
// (https://github.com/ahrefs/ocaml-sodium/blob/master/lib/sodium.ml), the F#
// version is libsodium-net
// (https://github.com/tabrath/libsodium-core/blob/master/src/Sodium.Core/PasswordHash.cs).
// The OCaml version used the argon2i versions under the hood, which we use explicitly in F#.
let authenticate
  (usernameOrEmail : string)
  (givenPassword : string)
  : Task<Option<string>> =
  Sql.query
    "SELECT username, password from accounts
      WHERE accounts.username = @usernameOrEmail OR accounts.email = @usernameOrEmail"
  |> Sql.parameters [ "usernameOrEmail", Sql.string usernameOrEmail ]
  |> Sql.executeRowOptionAsync (fun read ->
    (read.string "username", read.string "password"))
  |> Task.map (
    Option.andThen (fun (username, password) ->
      let dbHash = password |> Base64.decodeFromString |> UTF8.ofBytesWithReplacement

      if Sodium.PasswordHash.ArgonHashStringVerify(dbHash, givenPassword) then
        Some(username)
      else
        None)
  )

let canAccessOperations (username : UserName.T) : Task<bool> = isAdmin username

// formerly called auth_domain_for
let ownerNameFromCanvasName (canvasName : CanvasName.T) : OwnerName.T =
  match String.split "-" (string canvasName) with
  | owner :: _ -> OwnerName.create owner
  | _ -> OwnerName.create (string canvasName)

// **********************
// What user has access to
// **********************

let ownedCanvases (userID : UserID) : Task<List<CanvasName.T>> =
  Sql.query
    "SELECT name
     FROM canvases
     WHERE account_id = @userID"
  |> Sql.parameters [ "userID", Sql.uuid userID ]
  |> Sql.executeAsync (fun read -> read.string "name" |> CanvasName.createExn)
  |> Task.map List.sort


// NB: this returns canvases an account has access to via an organization, not
// the organization(s) themselves
let accessibleCanvases (userID : UserID) : Task<List<CanvasName.T>> =
  Sql.query
    "SELECT c.name
       FROM access
      INNER JOIN accounts as org on access.organization_account = org.id
      INNER JOIN canvases as c on org.id = account_id
      WHERE access.access_account = @userID"
  |> Sql.parameters [ "userID", Sql.uuid userID ]
  |> Sql.executeAsync (fun read -> read.string "name" |> CanvasName.createExn)
  |> Task.map List.sort

let orgs (userID : UserID) : Task<List<OrgName.T>> =
  Sql.query
    "SELECT org.username
     FROM access
     INNER JOIN accounts as org on access.organization_account = org.id
     WHERE access.access_account = @userID"
  |> Sql.parameters [ "userID", Sql.uuid userID ]
  |> Sql.executeAsync (fun read -> read.string "username" |> OrgName.create)
  |> Task.map List.sort

// **********************
// Tunnels
// We allow users to run their own JS/CSS assets, so they can help develop the
// client. For security, uses must register the tunnel first (allowing a tunnel to be
// set from just a url would allow an attacker to trick users into loading assets
// from the attacker's machine)
// **********************

let tunnelHostFor (userID : UserID) : Task<Option<string>> =
  Sql.query
    "SELECT tunnel_host
     FROM registered_tunnelhosts
     WHERE user_id = @userID"
  |> Sql.parameters [ "userID", Sql.uuid userID ]
  |> Sql.executeRowOptionAsync (fun read -> read.string "tunnel_host")

let setTunnelHostFor (userID : UserID) (tunnelHost : Option<string>) : Task<unit> =
  match tunnelHost with
  | None ->
    Sql.query "DELETE FROM registered_tunnelhosts WHERE user_id = @userID"
    |> Sql.parameters [ "userID", Sql.uuid userID ]
    |> Sql.executeStatementAsync

  | Some tunnelHost ->
    Sql.query
      "INSERT INTO registered_tunnelhosts
         (user_id, tunnel_host)
       VALUES (@userID, @tunnelHost)
         ON CONFLICT (user_id)
         DO UPDATE SET tunnel_host = @tunnelHost"
    |> Sql.parameters [ "userId", Sql.uuid userID
                        "tunnelHost", Sql.string tunnelHost ]
    |> Sql.executeStatementAsync

let validateTunnelHost (host : string) : bool = matches "[-\\.0-9a-z]*" host

// **********************
// Local/test developement
// **********************

let initTestAccounts () : Task<unit> =
  task {
    do!
      upsertNonAdmin
        { username = UserName.create "test_unhashed"
          password = Password.fromHash "fVm2CUePzGKCwoEQQdNJktUQ"
          email = "test+unhashed@darklang.com"
          name = "Dark Backend Tests with Unhashed Password" }
      |> Task.map (Exception.unwrapResultInternal [])

    do!
      upsertNonAdmin
        { username = UserName.create "test"
          password = Password.fromPlaintext "fVm2CUePzGKCwoEQQdNJktUQ"
          email = "test@darklang.com"
          name = "Dark Backend Tests" }
      |> Task.map (Exception.unwrapResultInternal [])

    do!
      upsertAdmin
        { username = UserName.create "test_admin"
          password = Password.fromPlaintext "fVm2CUePzGKCwoEQQdNJktUQ"
          email = "test+admin@darklang.com"
          name = "Dark Backend Test Admin" }
      |> Task.map (Exception.unwrapResultInternal [])

    do!
      upsertNonAdmin
        { username = UserName.create "sample"
          password = Password.invalid
          email = "test+sample@darklang.com"
          name = "Dark Backend Sample owner" }
      |> Task.map (Exception.unwrapResultInternal [])

    return ()
  }

let initAdmins () : Task<unit> =
  task {
    let password =
      // "what"
      Password.fromHash
        "JGFyZ29uMmkkdj0xOSRtPTMyNzY4LHQ9NCxwPTEkcEQxWXBLOG1aVStnUUJUYXdKZytkQSR3TWFXb1hHOER1UzVGd2NDYzRXQVc3RlZGN0VYdVpnMndvZEJ0QnY1bkdJAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="

    do!
      upsertAdmin
        { username = UserName.create "dark"
          password = password
          email = "ops+darkuser@darklang.com"
          name = "Dark Local Admin user" }
      |> Task.map (Exception.unwrapResultInternal [])

    do!
      upsertAdmin
        { username = UserName.create "paul"
          password = password
          email = "paul@darklang.com"
          name = "Paul Biggar" }
      |> Task.map (Exception.unwrapResultInternal [])

    return ()
  }

/// Initialize accounts needed for development and testing
let initializeDevelopmentAccounts (serviceName : string) : Task<unit> =
  task {
    print $"Initing LibBackend.Account in {serviceName}"
    do! initTestAccounts ()
    do! initAdmins ()
    print $"Inited  LibBackend.Account in {serviceName}"
    return ()
  }
