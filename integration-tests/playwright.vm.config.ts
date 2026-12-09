// Run the integration tests against the local one-VM stack (deployment/vm, standalone/compose.itest.yml).
// Same as playwright.config.ts, plus: Caddy's local CA isn't trusted, so ignore TLS errors;
// no 10-minute global cap (that's for CircleCI), and a longer per-test timeout on a laptop.
import base from "./playwright.config";
export default {
  ...base,
  globalTimeout: 0,
  timeout: 60000,
  use: { ...base.use, ignoreHTTPSErrors: true, video: "off" },
};
