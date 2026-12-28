# org-relay-vikunja

`org-relay-vikunja` connects Vikunja to Org-mode through
[`org-relay`](https://github.com/cashpw/org-relay). View, edit, complete, and
create Vikunja tasks in your Org files and Org Agenda with two-way sync.

## Why use `org-relay-vikunja`

- Keep Vikunja tasks alongside the rest of your Org Agenda while sharing
  projects and mobile access through Vikunja
- Mirror nested Vikunja projects as nested Org headings, and push new headings
  into the matching project by outline path
- Sync Vikunja labels with Org tags, creating missing labels automatically when
  you tag a task in Org
- Read and edit task descriptions as Markdown without disturbing HTML
  formatting on untouched descriptions
- Limit what syncs with Vikunja query filters, such as syncing only open tasks
  or excluding noisy projects

## Usage

Install `org-relay` and `org-relay-vikunja`, then register a Vikunja source
after `org-relay` loads. The example below uses Org's default alphabetical
priorities (`A`, `B`, `C`) and mirrors your Vikunja project tree under
`~/org/vikunja.org`:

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
              :token (lambda () (getenv "VIKUNJA_TOKEN"))
              :filter "done = false"
              :date-timezone "America/Los_Angeles")
    :target (lambda (item ctx)
              (list :file "~/org/vikunja.org"
                    :outline-path (org-relay-container-path
                                   (org-relay-item-container-id item) ctx)
                    :create-missing t))
    :default-container (lambda (entry ctx)
                         (or (org-relay-container-by-path
                              (org-relay-entry-outline-path entry) ctx)
                             (org-relay-container-by-path '("Inbox") ctx)))
    :map '(:priority ((5 . ?A) (4 . ?A) (3 . ?B) (2 . ?C) (1 . ?C))
           :todo-read (("TODO" . :open) ("DONE" . :done))
           :todo-write ((:open . "TODO") (:done . "DONE"))))))
```

Pass `:token` as a zero-argument function (reading `getenv`, `auth-source`, or a
local secret file) so your API token stays out of your init file and printed
struct values.

Run `M-x org-relay-dry-run` to preview what would import or update before
changing anything, then run `M-x org-relay-sync-all` to sync. See
[`org-relay`](https://github.com/cashpw/org-relay) for the full command list
and optional `org-trigger-hook` wiring.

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
