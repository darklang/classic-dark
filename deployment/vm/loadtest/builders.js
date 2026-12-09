// k6 load test for the LOCAL one-VM stack: N concurrent fake users each building a real app in
// the Dark editor (same API calls the editor makes), plus background traffic to their apps.
//
// Each virtual user (VU) = one builder (fake user ltNNN, canvas ltNNN-app):
//   1. log in, open the editor (HTML, initial_load, traces, 404s, packages, DB stats)
//   2. build the app once: datastore Items, GET /hello, POST /items, GET /items, POST /emit,
//      worker "process", cron "tick" (every minute), GET /fetch (outbound call via tunnel2)
//   3. loop: "type" (an add_op per keystroke, like the editor), try the app (curl its endpoints),
//      look at traces, think. Reload the editor now and then.
//
// Run via run-step.sh. Env: VUS, DURATION, APP_RPS, API (https://darklang.localhost:18443),
// BWD (http://{canvas}.builtwithdark.localhost:18080).
import http from "k6/http";
import { check, sleep } from "k6";
import { Trend, Counter } from "k6/metrics";

const API = __ENV.API || "https://darklang.localhost:18443";
const BWD_PORT = __ENV.BWD_PORT || "18080";
const VUS = parseInt(__ENV.VUS || "10");
const DURATION = __ENV.DURATION || "3m";
const APP_RPS = parseInt(__ENV.APP_RPS || "2");
const SUFFIX = __ENV.CANVAS_SUFFIX || "app"; // a new suffix = fresh canvases with no edit history
const OUTBOUND = (__ENV.OUTBOUND || "y") === "y";

export const options = {
  insecureSkipTLSVerify: true,
  noCookiesReset: true, // a builder stays logged in across iterations
  hosts: {
    "darklang.localhost": "127.0.0.1",
    "*.builtwithdark.localhost": "127.0.0.1",
  },
  discardResponseBodies: false,
  scenarios: {
    builders: {
      executor: "constant-vus",
      vus: VUS,
      duration: DURATION,
      exec: "builder",
      gracefulStop: "20s",
    },
    apptraffic: {
      executor: "constant-arrival-rate",
      rate: APP_RPS,
      timeUnit: "1s",
      duration: DURATION,
      preAllocatedVUs: 20,
      maxVUs: 200,
      exec: "appTraffic",
      startTime: "30s",
    },
  },
  // dummy thresholds so the summary includes per-request-type breakdowns
  thresholds: {
    "editor_api_ms{name:add_op}": ["max>=0"],
    "editor_api_ms{name:initial_load}": ["max>=0"],
    "editor_api_ms{name:all_traces}": ["max>=0"],
    "editor_api_ms{name:get_404s}": ["max>=0"],
    "editor_api_ms{name:packages}": ["max>=0"],
    "editor_api_ms{name:get_unlocked_dbs}": ["max>=0"],
    "editor_api_ms{name:get_db_stats}": ["max>=0"],
    "editor_api_ms{name:get_worker_stats}": ["max>=0"],
    "editor_api_ms{name:get_trace_data}": ["max>=0"],
    "editor_api_ms{name:editor_html}": ["max>=0"],
    "editor_api_ms{name:login}": ["max>=0"],
    "app_ms{name:app_hello}": ["max>=0"],
    "app_ms{name:app_post_items}": ["max>=0"],
    "app_ms{name:app_get_items}": ["max>=0"],
    "app_ms{name:app_emit}": ["max>=0"],
    "app_ms{name:app_fetch_outbound}": ["max>=0"],
    "app_ms{name:public_hello}": ["max>=0"],
    "app_ms{name:public_get_items}": ["max>=0"],
    "app_ms{name:public_post_items}": ["max>=0"],
  },
  summaryTrendStats: ["avg", "med", "p(95)", "p(99)", "max", "count"],
};

const editorLatency = new Trend("editor_api_ms", true);
const appLatency = new Trend("app_ms", true);
const loadLatency = new Trend("editor_open_ms", true);
const failures = new Counter("failures");
// PROFILE=y: break add_op server time into the phases the apiserver reports in its Server-Timing header
const PROFILE = (__ENV.PROFILE || "n") === "y";
const phase = {};
for (const n of [
  "read_vanilla_json_async",
  "deserialize_json",
  "read_api",
  "load_saved_ops",
  "to_frontend",
  "save_to_disk",
  "send_ops_to_pusher",
  "send_event_to_heapio",
  "serialize_json",
])
  phase[n] = new Trend(`addop_phase_${n}`, true);
function recordServerTiming(res) {
  const h = res.headers["Server-Timing"] || res.headers["server-timing"];
  if (!h) return;
  let inHandler = 0;
  for (const part of h.split(",")) {
    const m = part.match(/^\s*\d+-([^;]+);dur=([\d.]+)/);
    if (!m) continue;
    const name = m[1].replace(/[^a-z0-9]/gi, "_");
    if (phase[name]) phase[name].add(parseFloat(m[2]));
    inHandler += parseFloat(m[2]);
  }
  addopOutside.add(res.timings.waiting - inHandler);
}
const addopOutside = new Trend("addop_outside_handler_ms", true);

// ---------------------------------------------------------------- AST helpers (ClientTypes JSON)
const rid = () => Math.floor(Math.random() * 2 ** 31);
const str = s => ["EString", rid(), s];
const int = n => ["EInteger", rid(), n];
const v = n => ["EVariable", rid(), n];
const let_ = (n, rhs, body) => ["ELet", rid(), n, rhs, body];
const rec = fields => ["ERecord", rid(), fields];
const fn = (mod, name, ver, args) => [
  "EFnCall",
  rid(),
  ["Stdlib", { module_: mod, function_: name, version: ver }],
  args,
  ["NoRail"],
];
const ids = () => ({ moduleID: rid(), nameID: rid(), modifierID: rid() });
const pad = n => String(n).padStart(3, "0");
const uuid = () =>
  "xxxxxxxx-xxxx-4xxx-yxxx-xxxxxxxxxxxx".replace(/[xy]/g, c => {
    const r = (Math.random() * 16) | 0;
    return (c === "x" ? r : (r & 0x3) | 0x8).toString(16);
  });

const newItem = label =>
  rec([
    ["name", str(label)],
    ["n", fn("Int", "random", 1, [int(1), int(1000)])],
  ]);
const dbSet = label =>
  fn("DB", "set", 1, [
    newItem(label),
    fn("DB", "generateKey", 0, []),
    v("Items"),
  ]);

// Per-VU state (k6 keeps module globals per VU across iterations)
let S = null;

function tlidsFor(vu) {
  const b = 100000 + vu * 100; // deterministic: re-runs overwrite the same toplevels
  return {
    db: b + 1,
    hello: b + 2,
    postItems: b + 3,
    getItems: b + 4,
    emit: b + 5,
    worker: b + 6,
    cron: b + 7,
    fetch: b + 8,
  };
}

function apiPost(name, body, tag) {
  const res = http.post(
    `${API}/api/${S.canvas}/${name}`,
    JSON.stringify(body),
    {
      headers: {
        "Content-Type": "application/json",
        "X-CSRF-Token": S.csrf,
        "x-darklang-client-version": "10beef6f6",
      },
      tags: { name: tag || name },
      timeout: "60s",
    },
  );
  editorLatency.add(res.timings.duration, { name: tag || name });
  if (
    !check(res, {
      [`${tag || name} 2xx`]: r => r.status >= 200 && r.status < 300,
    })
  ) {
    failures.add(1, { name: tag || name });
    if (__ENV.DEBUG)
      console.log(
        `FAIL vu=${__VU} jar=${JSON.stringify(
          http.cookieJar().cookiesForURL(API),
        )} ${tag || name} ${res.status} ${res.error} ${String(res.body).slice(
          0,
          300,
        )} REQ ${JSON.stringify(body).slice(0, 300)}`,
      );
  }
  return res;
}
function apiGet(name, tag) {
  const res = http.get(`${API}/api/${S.canvas}/${name}`, {
    headers: { "X-CSRF-Token": S.csrf },
    tags: { name: tag || name },
    timeout: "60s",
  });
  editorLatency.add(res.timings.duration, { name: tag || name });
  if (
    !check(res, {
      [`${tag || name} 2xx`]: r => r.status >= 200 && r.status < 300,
    })
  )
    failures.add(1, { name: tag || name });
  return res;
}
function addOps(ops, tlid) {
  S.opCtr += 1;
  const res = apiPost(
    "v1/add_op",
    {
      ops: [["TLSavepoint", tlid], ...ops],
      opCtr: S.opCtr,
      clientOpCtrID: S.clientID,
    },
    "add_op",
  );
  if (PROFILE) recordServerTiming(res);
  return res;
}
function setHandler(tlid, ast, spec) {
  const pos = { x: 100 + (tlid % 100) * 50, y: 100 };
  return addOps([["SetHandler", tlid, pos, { tlid, pos, ast, spec }]], tlid);
}

function login() {
  const res = http.post(
    `${API}/login`,
    { username: S.user, password: "what" },
    { redirects: 0, tags: { name: "login" } },
  );
  if (!check(res, { "login 302": r => r.status === 302 }))
    failures.add(1, { name: "login" });
}

function openEditor() {
  const t0 = Date.now();
  const page = http.get(`${API}/a/${S.canvas}`, {
    tags: { name: "editor_html" },
    timeout: "60s",
  });
  const m = page.body && page.body.match(/const csrfToken = "([A-Z]+)"/);
  if (!m) {
    failures.add(1, { name: "editor_html" });
    return false;
  }
  S.csrf = m[1];
  const il = apiGet("v1/initial_load", "initial_load");
  apiPost("all_traces", {}, "all_traces");
  apiPost("get_404s", {}, "get_404s");
  apiGet("v1/packages", "packages");
  apiPost("get_unlocked_dbs", {}, "get_unlocked_dbs");
  apiPost("v1/get_db_stats", { tlids: [S.t.db] }, "get_db_stats");
  apiPost("get_worker_stats", { tlid: S.t.worker }, "get_worker_stats");
  loadLatency.add(Date.now() - t0);
  try {
    S.hasDB = (JSON.parse(il.body).dbs || []).some(d => d.name === "Items");
  } catch (e) {
    S.hasDB = false;
  }
  return true;
}

function buildApp() {
  const t = S.t;
  if (!S.hasDB) {
    const n1 = rid(),
      ty1 = rid(),
      n2 = rid(),
      ty2 = rid();
    addOps(
      [["CreateDBWithBlankOr", t.db, { x: 50, y: 400 }, rid(), "Items"]],
      t.db,
    );
    addOps(
      [
        ["AddDBCol", t.db, n1, ty1],
        ["SetDBColName", t.db, n1, "name"],
        ["SetDBColType", t.db, ty1, "String"],
      ],
      t.db,
    );
    addOps(
      [
        ["AddDBCol", t.db, n2, ty2],
        ["SetDBColName", t.db, n2, "n"],
        ["SetDBColType", t.db, ty2, "Int"],
      ],
      t.db,
    );
  }
  setHandler(t.hello, str(`hello from ${S.user}`), [
    "HTTP",
    "/hello",
    "GET",
    ids(),
  ]);
  setHandler(t.postItems, dbSet("from-http"), [
    "HTTP",
    "/items",
    "POST",
    ids(),
  ]);
  setHandler(t.getItems, fn("DB", "count", 0, [v("Items")]), [
    "HTTP",
    "/items",
    "GET",
    ids(),
  ]);
  setHandler(
    t.emit,
    fn("", "emit", 1, [rec([["n", int(1)]]), str("process")]),
    ["HTTP", "/emit", "POST", ids()],
  );
  setHandler(t.worker, dbSet("from-worker"), ["Worker", "process", ids()]);
  setHandler(t.cron, dbSet("from-cron"), [
    "Cron",
    "tick",
    ["EveryMinute"],
    ids(),
  ]);
  setHandler(
    t.fetch,
    let_(
      "r",
      fn("HttpClient", "get", 5, [
        str("https://example.com/"),
        rec([]),
        rec([]),
      ]),
      str("fetched"),
    ),
    ["HTTP", "/fetch", "GET", ids()],
  );
}

function appReq(canvas, method, path, tag, allow404) {
  const url = `http://${canvas}.builtwithdark.localhost:${BWD_PORT}${path}`;
  // public traffic may hit an app whose builder hasn't created it yet: 404 is fine there
  const params = {
    tags: { name: tag },
    timeout: "60s",
    responseCallback: allow404
      ? http.expectedStatuses({ min: 200, max: 299 }, 404)
      : undefined,
  };
  const res =
    method === "POST"
      ? http.post(
          url,
          JSON.stringify({ hi: 1 }),
          Object.assign(params, {
            headers: { "Content-Type": "application/json" },
          }),
        )
      : http.get(url, params);
  appLatency.add(res.timings.duration, { name: tag });
  if (
    !check(res, {
      [`${tag} ok`]: r =>
        (r.status >= 200 && r.status < 300) || (allow404 && r.status === 404),
    })
  )
    failures.add(1, { name: tag });
  return res;
}

// ---------------------------------------------------------------- scenarios
export function builder() {
  if (S === null) {
    S = {
      user: `lt${pad(__VU)}`,
      canvas: `lt${pad(__VU)}-${SUFFIX}`,
      opCtr: 0,
      clientID: uuid(),
      cycles: 0,
    };
    S.t = tlidsFor(__VU);
    sleep(Math.random() * 20); // stagger arrivals over the first 20 s
    login();
    if (!openEditor()) {
      sleep(5);
      S = null;
      return;
    }
    buildApp();
    if (OUTBOUND) appReq(S.canvas, "GET", "/fetch", "app_fetch_outbound");
  }
  S.cycles += 1;

  // "Typing": the editor sends one add_op per keystroke. Type a new greeting, ~3-8 keystrokes/s bursts.
  const word = `hi ${S.cycles} from ${S.user}`;
  const keys = 6 + Math.floor(Math.random() * 10);
  for (let i = 1; i <= keys; i++) {
    setHandler(S.t.hello, str(word.slice(0, Math.min(i, word.length))), [
      "HTTP",
      "/hello",
      "GET",
      ids(),
    ]);
    sleep(0.15 + Math.random() * 0.35);
  }

  // Try the app, like curl in another tab
  appReq(S.canvas, "GET", "/hello", "app_hello");
  appReq(S.canvas, "POST", "/items", "app_post_items");
  appReq(S.canvas, "GET", "/items", "app_get_items");
  if (S.cycles % 3 === 0) appReq(S.canvas, "POST", "/emit", "app_emit");

  // Look at traces in the editor
  const tr = apiPost("all_traces", {}, "all_traces");
  try {
    const traces = JSON.parse(tr.body).traces || [];
    if (traces.length) {
      const [tlid, traceID] =
        traces[Math.floor(Math.random() * Math.min(traces.length, 10))];
      apiPost("v1/get_trace_data", { tlid, traceID }, "get_trace_data");
    }
  } catch (e) {
    /* counted via status */
  }
  if (S.cycles % 4 === 0)
    apiPost("get_worker_stats", { tlid: S.t.worker }, "get_worker_stats");

  // Every ~10 cycles, reload the editor (new tab, refresh)
  if (S.cycles % 10 === 0) openEditor();

  sleep(5 + Math.random() * 15); // read, think
}

// Background: the public hitting users' apps (prod today averages <1 req/s across all of Classic)
export function appTraffic() {
  const canvas = `lt${pad(1 + Math.floor(Math.random() * VUS))}-${SUFFIX}`;
  const r = Math.random();
  if (r < 0.6) appReq(canvas, "GET", "/hello", "public_hello", true);
  else if (r < 0.9) appReq(canvas, "GET", "/items", "public_get_items", true);
  else appReq(canvas, "POST", "/items", "public_post_items", true);
}

export function handleSummary(data) {
  return {
    stdout: "",
    [__ENV.SUMMARY || "/out/summary.json"]: JSON.stringify(data),
  };
}
