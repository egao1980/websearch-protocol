# websearch-protocol

Lispy **CLOS** web search for [cl-stack](https://github.com/egao1980/cl-stack). Generic functions over a backend; default colocated backend talks to a [SearXNG](https://docs.searxng.org/) JSON API (self-hostable, no API key).

| System | Role | Repo |
|--------|------|------|
| `websearch-protocol` (`stack-websearch`) | Protocol + SearXNG backend + mock | this repo |
| `websearch-protocol/capability` | `:world` `web-search` adapter | this repo |

Depends on `http-protocol`, `json-protocol`, `encoding-protocol`, `html-protocol` + `html-backend-plump`, `mime-protocol` and `quri` (0.2.0; before that they were found at run time). SearXNG methods need `http-protocol:*http-backend*` bound (`*http-client*` optional) and `json-protocol:*json-backend*` for decode. `search-web` / `fetch-page` pass `*search-web-timeout*` (45s) and `*fetch-page-timeout*` (20s) on the HTTP request. Bodies decode as UTF-8, Latin-1 when they are not UTF-8. `fetch-page` skips archives and media: a compressed suffix or a type `mime-protocol:guess-type` knows that is neither text nor PDF, and non-text `Content-Type`s (PDFs go through `doc-extract-protocol` when that package is loaded — they are **not** run through HTML extraction). HTML extraction prefers `doc-extract-protocol` when loaded (optional: a heavy system), else `strip-html-tags`: parse with `html-protocol`, drop script/style/noscript/template and comments, block elements break words, whitespace collapsed. `parse-searxng-results` accepts jzon vectors for `results`.


```lisp
(asdf:load-system "websearch-protocol")

(let ((b (stack-websearch:make-mock-websearch-backend
          :hits (list (stack-websearch:make-search-hit
                       :url "https://example.test"
                       :title "Example"
                       :snippet "A hit"
                       :rank 1
                       :source "mock")))))
  (stack-websearch:search-web b "example"))

;; Live SearXNG (needs http-protocol + json-protocol backends bound):
(stack-websearch:search-web
 (stack-websearch:make-searxng-backend :base-url "http://localhost:8080")
 "common lisp" :count 5 :freshness :month :site "lisp.org")
```

| Role | GF | In-tree |
|------|----|---------|
| search | `search-web` → list of `search-hit` | `searxng-backend`, `mock-websearch-backend` |
| fetch | `fetch-page` → extracted text | same |
| capability | `web-search` on `web-search-adapter` | `websearch-protocol/capability` |

`search-hit` slots: `url`, `title`, `snippet`, `rank`, `source`.

HTTP 401/403/451 → `websearch-denied`. Other non-2xx → `websearch-http-error` (`:status`). Operations establish `use-value` and `retry`.

`:world` catalogue already defines `:web-search`. Load the capability subsystem and register an adapter:

```lisp
(asdf:load-system "websearch-protocol/capability")
(let* ((b (stack-websearch:make-mock-websearch-backend
           :hits (list (stack-websearch:make-search-hit :url "https://ex.test"))))
       (cat (stack-websearch:make-websearch-catalogue b)))
  (capability-protocol:web-search
   (capability-protocol:get-capability cat :web-search)
   "ex"))
```

## License

MIT — see [LICENSE](LICENSE).
