# org-relay-vikunja

`org-relay-vikunja` connects Vikunja to Org-mode through
[`org-relay`](https://github.com/cashpw/org-relay) for two-way task sync.

- View, edit, complete, and create Vikunja tasks inside your normal Org files
  and Org Agenda while keeping mobile and shared project access
- Mirror nested Vikunja projects as nested Org headings, and push new Org
  headings back into the matching project by outline path
- Sync Vikunja labels with Org tags, creating missing labels automatically when
  you tag a task in Org
- Edit task descriptions as Markdown without disturbing untouched HTML
  formatting, and narrow what syncs with Vikunja query filters

## Usage

Install `org-relay` and `org-relay-vikunja`, then register a Vikunja source
after `org-relay` loads. The example below uses Org's default alphabetical
priorities (`A`, `B`, `C`):

```elisp
(use-package org-relay-vikunja
  :after org-relay
  :config
  (add-to-list
   'org-relay-sources
   (org-relay-source-create
    :name 'vikunja
    :backend (org-relay-vikunja-create
              :url "https://todo.example.com"
              :token (lambda () (getenv "VIKUNJA_TOKEN")))
    :target "~/org/vikunja.org"
    :default-container "Inbox"
    :map '(:priority ((5 . ?A) (4 . ?A) (3 . ?B) (2 . ?C) (1 . ?C))))))
```

Pass `:token` as a zero-argument function (reading `getenv`, `auth-source`, or a
local secret file) so your API token stays out of your init file and printed
struct values.

Run `M-x org-relay-dry-run` to preview what would import or update before
changing anything, then run `M-x org-relay-sync-all` to sync. See
[`org-relay`](https://github.com/cashpw/org-relay) for the full command list
and optional `org-trigger-hook` wiring.

### Mirroring nested projects

Replace `:target` and `:default-container` with functions to mirror your
Vikunja project hierarchy as nested headings and push new Org headings into the
matching project by outline path:

```elisp
:target (lambda (item ctx)
          (list :file "~/org/vikunja.org"
                :outline-path (org-relay-container-path
                               (org-relay-item-container-id item) ctx)
                :create-missing t))
:default-container (lambda (entry ctx)
                     (or (org-relay-container-by-path
                          (org-relay-entry-outline-path entry) ctx)
                         (org-relay-container-by-path '("Inbox") ctx)))
```

### Mapping priorities

Vikunja uses priorities `1` (lowest) through `5` (highest) and `0` when unset
(`org-relay-vikunja` maps `0` to `nil`). The example above buckets those five
levels onto Org's default `A`/`B`/`C` priorities without causing sync loops. If
you configure Org for numeric priorities (`0` highest through `4` lowest), invert
them with `:priority ((5 . 0) (4 . 1) (3 . 2) (2 . 3) (1 . 4))`.

### Backend options

| Option | Default | Behavior |
| :--- | :--- | :--- |
| `:url` | required | Base URL of your Vikunja instance (trailing slash stripped) |
| `:token` | required | Bearer API token string or zero-argument function returning one |
| `:filter` | `"done = false"` | Vikunja filter query; non-empty uses `:partial` pull, `nil` uses `:full` pull |
| `:date-timezone` | `"UTC"` | Timezone where `00:00:00` maps to Org date-only timestamps |

## Requirements

- GNU Emacs 29.1 or newer
- Vikunja 2.4.0 or newer with `/api/v2/` enabled (verified against v2.8.0)
- `org-relay` 0.1.0 or newer
- `plz` 0.9 or newer

## Implementation notes

- Partial updates use `PATCH /api/v2/tasks/{id}` with
  `Content-Type: application/merge-patch+json; charset=utf-8` and `If-Match`
  optimistic locking whenever Vikunja returns an `ETag` header
- `PATCH` requests send `X-Vikunja-Format: markdown` only when `body` changed,
  leaving untouched HTML descriptions intact on the server
- Clearing a date sends Go zero-time `0001-01-01T00:00:00Z`
- Labels sync through `PUT /api/v2/tasks/{id}/labels/bulk`, caching label IDs
  for each sync run and creating missing labels automatically
- `org-relay-backend-list-containers` queries non-archived projects and skips
  Vikunja's saved filters, which use negative IDs
- Async read methods (`org-relay-backend-list-containers-async`,
  `org-relay-backend-pull-async`, `org-relay-backend-get-async`) execute via
  non-blocking `plz` with 5s connect / 30s request timeouts and per-run token
  caching outside the backend struct

## Development

Run lint and offline ERT tests without `plz` on `load-path`:

```sh
make check ORG_RELAY_DIR=../org-relay
```

Run the full check with `package-lint` and the `plz` adapter tests:

```sh
make check \
  ORG_RELAY_DIR=../org-relay \
  PLZ_DIR=/path/to/plz \
  PACKAGE_LINT_DIR=/path/to/package-lint
```

## License

GPL-3.0-or-later. See [LICENSE](LICENSE).
