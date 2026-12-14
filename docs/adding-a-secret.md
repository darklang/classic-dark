# Add a secret or setting

Production runs on one VM; its configuration is described in
[deployment/vm/CONFIG.md](../deployment/vm/CONFIG.md).

- **A secret** (an API key, a password): add it to `deployment/vm/env/secrets.env.example`
  (name and a comment saying where it comes from, no value), and its value to the
  `classic-secrets-env` secret in Google Secret Manager, which the VM fetches into
  `env/secrets.env` at boot. CONFIG.md's "Secrets" section has the commands.
- **A non-secret setting**: add it to `deployment/vm/env/app.env`, and to `config/dev` and
  `config/circleci` for dev and CI.
- **In the app**: settings are read in `Config.fs` (`LibService`, `LibBackend`); values the
  editor needs reach it through `ui.html`, filled in by `Ui.fs`.

If a secret can't be recovered from the vendor's console, keep a copy in the team's password
manager too.
