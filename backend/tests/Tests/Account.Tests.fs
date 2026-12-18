module Tests.Account

// Tests for LibBackend.Account

open Expecto
open Prelude
open TestUtils.TestUtils

module Account = LibBackend.Account

let testAuthentication =
  testTask "authenticated users" {
    let! username = Account.authenticate "test" "fVm2CUePzGKCwoEQQdNJktUQ"
    Expect.equal username (Some "test") "valid authentication"

    let! username = Account.authenticate "test_unhashed" "fVm2CUePzGKCwoEQQdNJktUQ"
    Expect.equal username None "invalid authentication"

    let! username = Account.authenticate "test" "no"
    Expect.equal username None "incorrect hash"

    let! username = Account.authenticate "test_unhashed" "no"
    Expect.equal username None "invalid authentication for unhashed"
  }


let testEmailValidationWorks =
  testMany
    "validateEmail"
    Account.validateEmail
    [ "novalidemail", (Error "Invalid email 'novalidemail'") ]


let testUsernameValidationWorks =
  testMany
    "validateUsername"
    UserName.validate
    [ "Upper",
      (Error
        "Invalid username 'Upper', can only contain lowercase roman letters and digits")
      "uPPer",
      (Error
        "Invalid username 'uPPer', can only contain lowercase roman letters and digits")
      "a",
      (Error
        "Invalid username 'a', can only contain lowercase roman letters and digits")
      "aaa❤️",
      (Error
        "Invalid username 'aaa❤️', can only contain lowercase roman letters and digits")
      "aaa-aaa",
      (Error
        "Invalid username 'aaa-aaa', can only contain lowercase roman letters and digits")
      "aaa aaa",
      (Error
        "Invalid username 'aaa aaa', can only contain lowercase roman letters and digits")
      "aaa_aaa", Ok "aaa_aaa"
      "myusername09", Ok "myusername09"
      "paul", Ok "paul" ]

let testCannotCreateReservedUser =
  let reservedAccount () : Account.Account =
    { username = UserName.create "admin"
      password = LibBackend.Password.invalid
      email = $"test+cannot-create-reserved@darklang.com"
      name = "test account" }
  let okAccount (suffix : string) : Account.Account =
    { username = UserName.create $"notreserved_{suffix}"
      password = LibBackend.Password.invalid
      email = $"test+notreserved_{suffix}@darklang.com"
      name = "test account" }
  testList
    "reservedUser"
    [ testTask "upsert reserved" {
        let a = reservedAccount ()
        let! upserted = Account.upsertAccount false a
        Expect.equal upserted (Error "Username is not allowed") "reserved"
      }
      testTask "upsert not reserved" {
        let a = okAccount "a"
        let! upserted = Account.upsertAccount false a
        Expect.equal upserted (Ok()) "not reserved"
      }
      testTask "insert reserved" {
        let a = reservedAccount ()
        let! inserted = Account.insertUser a.username a.email a.name None
        Expect.equal inserted (Error "Username is not allowed") "reserved"
      }
      testTask "insert not reserved" {
        let a = okAccount "b"
        let! inserted = Account.insertUser a.username a.email a.name None
        Expect.equal inserted (Ok()) "not reserved"
      } ]


let testPasswordUserCommands =
  testTask "setPassword, setActive and listUsers" {
    let username = UserName.create "pwuser"
    let! inserted =
      Account.insertUser username "test+pwuser@darklang.com" "pw user" None
    Expect.equal inserted (Ok()) "inserted"

    // signup's accounts can't log in with a password
    let! auth = Account.authenticate "pwuser" ""
    Expect.equal auth None "no password yet"

    let! updated =
      Account.setPassword
        username
        (LibBackend.Password.fromPlaintext "correct horse")
    Expect.isTrue updated "password set"
    let! auth = Account.authenticate "pwuser" "correct horse"
    Expect.equal auth (Some "pwuser") "logs in with the new password"
    let! auth = Account.authenticate "test+pwuser@darklang.com" "correct horse"
    Expect.equal auth (Some "pwuser") "logs in with the email"
    let! auth = Account.authenticate "pwuser" "wrong horse"
    Expect.equal auth None "wrong password"

    let! (info : Option<Account.UserInfo>) = Account.getUser username
    Expect.equal (info |> Option.map (fun u -> u.name)) (Some "pw user") "name kept"

    let! updated =
      Account.setPassword
        (UserName.create "nosuchpwuser")
        (LibBackend.Password.fromPlaintext "correct horse")
    Expect.isFalse updated "no such user"

    let! (meta : LibBackend.Canvas.Meta) =
      LibBackend.Canvas.getMetaAndCreate (CanvasName.createExn "pwuser-one")
    let! userID = Account.userIDForUserName username
    let isActive () =
      task {
        let! accountActive = Account.shouldAccountBeKeptActive userID
        let! canvasActive = LibBackend.Canvas.shouldCanvasBeKeptActive meta.id
        return (accountActive, canvasActive)
      }

    do! Account.setActive false username
    let! active = isActive ()
    Expect.equal active (false, false) "account and canvas inactive"
    do! Account.setActive true username
    let! active = isActive ()
    Expect.equal active (true, true) "account and canvas active"

    let! (users : List<Account.UserSummary>) = Account.listUsers ()
    let user = users |> List.find (fun u -> u.username = "pwuser")
    Expect.equal
      (user.email, user.admin, user.active)
      ("test+pwuser@darklang.com", false, true)
      "listed"
  }


let tests =
  testList
    "Account"
    [ testEmailValidationWorks
      testUsernameValidationWorks
      testAuthentication
      testCannotCreateReservedUser
      testPasswordUserCommands ]
