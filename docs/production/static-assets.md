# Darklang.com Static Assets Notes

_Note: this is about how we store assets for darklang.com, not how customers use assets (though we should move to using the customer solution)_

They live in the `darklang-static-assets` bucket. Caddy on the VM serves them at
static.darklang.com (`deployment/vm/caddy/Caddyfile`); there's no CDN in front any more (the
Google load balancers were deleted on 2026-12-15).

Of note:

- The bucket must send appropriate Access-Control-Allow-Origin headers, or the
  browser won't be able to load some things. (We've seen this with
  `vendor/fontawesome-*/css/all.css`, and with `*.{woff,ttf}`.) - To fix: create a file
  cors.json:

```json
[
  {
    "origin": ["https://*.darklang.com", "https://darklang.com"],
    "responseHeader": ["Content-Type"],
    "method": ["GET"],
    "maxAgeSeconds": 3600
  }
]
```

and attach it to the bucket: `gcloud storage buckets update --set-cors-file cors.json gs://<bucket_name>`.

- If we add more origins, obviously this document (and the CORS policy) will
  need to be updated.
