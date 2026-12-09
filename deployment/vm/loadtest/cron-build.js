// Cron + queue stress setup for the LOCAL one-VM stack: each VU builds one canvas ltNNN-cron with
// K every-minute crons. Each cron run writes a row and emits a worker event stamped with the send time;
// the worker writes a row too. Then measure (cron-measure.sql):
//   - did every cron fire every minute (gaps in cron_records)?
//   - queue lag: worker row created_at minus the event's send time.
// Env: VUS (canvases), CRONS (per canvas), FANOUT (events emitted per cron run, default 1).
import http from "k6/http";
import { check } from "k6";

const API = __ENV.API || "https://darklang.localhost:18443";
const CRONS = parseInt(__ENV.CRONS || "10");
const FANOUT = parseInt(__ENV.FANOUT || "1");
export const options = {
  insecureSkipTLSVerify: true,
  noCookiesReset: true,
  hosts: { "darklang.localhost": "127.0.0.1" },
  scenarios: {
    build: {
      executor: "per-vu-iterations",
      vus: parseInt(__ENV.VUS || "20"),
      iterations: 1,
      maxDuration: "20m",
    },
  },
};
const rid = () => Math.floor(Math.random() * 2 ** 31);
const str = s => ["EString", rid(), s];
const int = n => ["EInteger", rid(), n];
const v = n => ["EVariable", rid(), n];
const let_ = (n, rhs, body) => ["ELet", rid(), n, rhs, body];
const rec = fields => ["ERecord", rid(), fields];
const field = (e, f) => ["EFieldAccess", rid(), e, f];
const fn = (mod, name, ver, args) => [
  "EFnCall",
  rid(),
  ["Stdlib", { module_: mod, function_: name, version: ver }],
  args,
  ["NoRail"],
];
const ids = () => ({ moduleID: rid(), nameID: rid(), modifierID: rid() });
const pad = n => String(n).padStart(3, "0");
const nowStr = () => fn("Date", "toString", 0, [fn("Date", "now", 0, [])]);
const dbSet = (label, sent) =>
  fn("DB", "set", 1, [
    rec([
      ["name", str(label)],
      ["e", sent],
    ]),
    fn("DB", "generateKey", 0, []),
    v("Lag"),
  ]);

export default function () {
  const user = `lt${pad(__VU)}`,
    canvas = `${user}-cron`,
    base = 500000 + __VU * 1000;
  http.post(
    `${API}/login`,
    { username: user, password: "what" },
    { redirects: 0 },
  );
  const page = http.get(`${API}/a/${canvas}`);
  const csrf = page.body.match(/const csrfToken = "([A-Z]+)"/)[1];
  const il = http.get(`${API}/api/${canvas}/v1/initial_load`, {
    headers: { "X-CSRF-Token": csrf },
  });
  let ctr = 0;
  const cid = `${"44444444"}-${pad(__VU)}4-4444-8444-444444444444`.slice(0, 36);
  const add = (tlid, ops) => {
    ctr += 1;
    const r = http.post(
      `${API}/api/${canvas}/v1/add_op`,
      JSON.stringify({
        ops: [["TLSavepoint", tlid], ...ops],
        opCtr: ctr,
        clientOpCtrID: "55555555-5555-4555-8555-" + String(100000000000 + __VU),
      }),
      {
        headers: { "Content-Type": "application/json", "X-CSRF-Token": csrf },
        timeout: "60s",
      },
    );
    check(r, { "add_op 200": x => x.status === 200 }) ||
      console.log(`add_op ${r.status} ${String(r.body).slice(0, 200)}`);
  };
  const hasDB = (JSON.parse(il.body).dbs || []).some(d => d.name === "Lag");
  if (!hasDB) {
    const n1 = rid(),
      t1 = rid(),
      n2 = rid(),
      t2 = rid();
    add(base, [["CreateDBWithBlankOr", base, { x: 0, y: 0 }, rid(), "Lag"]]);
    add(base, [
      ["AddDBCol", base, n1, t1],
      ["SetDBColName", base, n1, "name"],
      ["SetDBColType", base, t1, "String"],
    ]);
    add(base, [
      ["AddDBCol", base, n2, t2],
      ["SetDBColName", base, n2, "e"],
      ["SetDBColType", base, t2, "String"],
    ]);
  }
  // worker: record when it ran (row created_at) next to when the event was sent (e)
  const pos = { x: 0, y: 0 };
  const w = base + 1;
  add(w, [
    [
      "SetHandler",
      w,
      pos,
      {
        tlid: w,
        pos,
        ast: dbSet("worker", field(v("event"), "sent")),
        spec: ["Worker", "lagworker", ids()],
      },
    ],
  ]);
  for (let k = 1; k <= CRONS; k++) {
    const t = base + 10 + k;
    // cron: write a row, then emit FANOUT worker events stamped with the send time
    let body = int(0);
    for (let f = 0; f < FANOUT; f++)
      body = let_(
        `x${f}`,
        fn("", "emit", 1, [rec([["sent", nowStr()]]), str("lagworker")]),
        body,
      );
    const ast = let_("_r", dbSet(`cron${k}`, nowStr()), body);
    add(t, [
      [
        "SetHandler",
        t,
        pos,
        { tlid: t, pos, ast, spec: ["Cron", `c${k}`, ["EveryMinute"], ids()] },
      ],
    ]);
  }
}
