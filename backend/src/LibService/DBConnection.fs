module LibService.DBConnection

open Npgsql
open Npgsql.FSharp

let connectionString =

  let maxPoolSize = int (float Config.pgPoolSize * 1.5)
  // Npgsql closes connections idle for 5 minutes, down to this many. Each one is a
  // Postgres process holding a few MB; at 10 per server (half the pool size), any busy
  // moment left dozens of them open for good on our one machine.
  let minPoolSize = 1

  Sql.host Config.pgHost
  |> Sql.port 5432
  |> Sql.username Config.pgUser
  |> Sql.password Config.pgPassword
  |> Sql.database Config.pgDBName
  // |> Sql.sslMode SslMode.Require

  // Our DB in GCP supports 800 connections at once. We plan to have 2 ApiServers, 2
  // BwdServers, 2 QueueWorkers, and 1 CronChecker, in addition to 1 garbage
  // collector.

  |> Sql.config
       $"Pooling=true;Minimum Pool Size={minPoolSize};Maximum Pool Size={maxPoolSize};Include Error Detail=true"
  |> Sql.formatConnectionString

let connect () : Sql.SqlProps = Sql.connect connectionString
