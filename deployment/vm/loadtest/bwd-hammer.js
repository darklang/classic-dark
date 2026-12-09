// Hammer ONE user's app on the LOCAL one-VM stack at a fixed request rate (open model: requests
// keep arriving even if the server slows down, like real public traffic).
// Mix: 60% GET /hello (static), 25% GET /items (DB count), 15% POST /items (DB write).
// Every request also stores a trace, as in production.
// Env: RPS, DURATION, CANVAS (default lt001-app; built by builders.js).
import http from "k6/http";
import { check } from "k6";
import { Trend } from "k6/metrics";

const RPS = parseInt(__ENV.RPS || "100");
const CANVAS = __ENV.CANVAS || "lt001-app";
const BASE = `http://${CANVAS}.builtwithdark.localhost:${
  __ENV.BWD_PORT || "18080"
}`;
export const options = {
  hosts: { "*.builtwithdark.localhost": "127.0.0.1" },
  scenarios: {
    hammer: {
      executor: "constant-arrival-rate",
      rate: RPS,
      timeUnit: "1s",
      duration: __ENV.DURATION || "60s",
      preAllocatedVUs: Math.min(RPS, 400),
      maxVUs: 2000,
    },
  },
  summaryTrendStats: ["avg", "med", "p(95)", "p(99)", "max", "count"],
};
const hammer = new Trend("hammer_ms", true);

export default function () {
  const r = Math.random();
  let res;
  if (r < 0.6)
    res = http.get(`${BASE}/hello`, {
      tags: { name: "hello" },
      timeout: "30s",
    });
  else if (r < 0.85)
    res = http.get(`${BASE}/items`, {
      tags: { name: "get_items" },
      timeout: "30s",
    });
  else
    res = http.post(`${BASE}/items`, '{"x":1}', {
      headers: { "Content-Type": "application/json" },
      tags: { name: "post_items" },
      timeout: "30s",
    });
  hammer.add(res.timings.duration);
  check(res, { "2xx": x => x.status >= 200 && x.status < 300 });
}

export function handleSummary(data) {
  return {
    stdout: "",
    [__ENV.SUMMARY || "/out/hammer.json"]: JSON.stringify(data),
  };
}
