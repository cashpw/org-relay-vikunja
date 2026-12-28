# org-relay-vikunja

Vikunja `/api/v2/` backend plugin for [`org-relay`](https://github.com/cashpw/org-relay).
It syncs Org-mode TODO headings with Vikunja tasks using only `org-relay`'s
public backend protocol and `plz` for HTTP transport.

## Requirements

- GNU Emacs 29.1 or newer
- Vikunja `>= 2.4.0` with `/api/v2/` enabled (verified against `v2.8.0`)
- `org-relay` `>= 0.1.0`
- `plz` `>= 0.9`

## Configuration

Load `org-relay-vikunja` after `org-relay` and register a source with
`org-relay-vikunja-create`:

```elisp
(use-package org-relay-vikunja
  :after org-relay
  :config
  (add-to-list
   'org-relay-sources
   (org-relay-source-create
    :name 'vikunja
    :backend (org-relay-vikunja-create
              :url "https://todo.cashpw.com"
              :token (lambda () (getenv "VIKUNJA_TOKEN"))
              :filter "done = false"
              :date-timezone "America/Los_Angeles")
    :target (lambda (item ctx)
              (list :file "~/org/vikunja.org"
                    :outline-path (org-relay-container-path
                                   (org-relay-item-container-id item) ctx)
                    :create-missing t))
    :default-container "Inbox"
    :map '(:priority ((5 . 0) (4 . 1) (3 . 2) (2 . 3) (1 . 4))
           :todo-read (("TODO" . :open) ("INPROGRESS" . :in-progress)
                       ("DONE" . :done) ("CANCELLED" . :cancelled))
           :todo-write ((:open . "TODO") (:done . "DONE"))))))
```

Pass `:token` as a zero-argument function (for example reading `getenv`,
`auth-source`, or `secret.el`) so the API token stays out of your Emacs init
file and printed struct representations.

### Mapping priorities

Vikunja stores priority as integers `1` through `5` (higher is more urgent) and
uses `0` for unset tasks (`org-relay-vikunja` maps `0` to `nil`). Org numeric
priorities run in the opposite direction (`0` highest through `4` lowest), so
invert them with `:map '(:priority ((5 . 0) (4 . 1) (3 . 2) (2 . 3) (1 . 4)))`,
or map `5`/`4`/`3` to `?A`/`?B`/`?C` if you use letter priorities.

### Backend options

`org-relay-vikunja-create` accepts:

| Option | Default | Behavior |
| --- | --- | --- |
| `:url` | required | Base URL of your Vikunja instance (trailing slash stripped) |
| `:token` | required | Bearer API token string or zero-argument function returning one |
| `:filter` | `"done = false"` | Vikunja filter query; non-empty uses `:partial` pull, `nil` uses `:full` pull |
| `:date-timezone` | `"UTC"` | Timezone where `00:00:00` maps to Org date-only timestamps |

### Vikunja v2 notes

- Partial updates use `PATCH /api/v2/tasks/{id}` with
  `Content-Type: application/merge-patch+json; charset=utf-8` and `If-Match`
  optimistic locking when an `ETag` is present.
- `X-Vikunja-Format: markdown` is sent on `PATCH` only when `body` changed,
  leaving untouched HTML descriptions intact on the server.
- Dates are cleared by sending Go zero-time `0001-01-01T00:00:00Z`.
- Labels synchronize via `PUT /api/v2/tasks/{id}/labels/bulk`, automatically
  creating missing Vikunja labels and caching label IDs across a sync run.

## Development

Run lint and offline ERT tests (no `plz` required on `load-path`):

```sh
make check ORG_RELAY_DIR=../org-relay
```

Run the full check including `package-lint` and the real-`plz` adapter tests:

```sh
make check \
  ORG_RELAY_DIR=../org-relay \
  PLZ_DIR=/path/to/plz \
  PACKAGE_LINT_DIR=/path/to/package-lint
```

## License

GPL-3.0-or-later. See [LICENSE](LICENSE).
