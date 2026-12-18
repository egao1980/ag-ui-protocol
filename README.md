# ag-ui-protocol

CLOS [AG-UI](https://docs.ag-ui.com/concepts/events) protocol for cl-stack.

Typed events — **not JSON-RPC**. Official HTTP is `POST RunAgentInput` → SSE of
`RUN_*` / `TEXT_MESSAGE_*` / `TOOL_CALL_*` / `REASONING_*` / `STATE_*` /
`ACTIVITY_*` / `SUBAGENT_*` / `MESSAGES_SNAPSHOT`. All 36 upstream event types
decode; `every-upstream-event-type-is-modelled` in the test suite pins that.

`*_CHUNK` events are a producer convenience — `expand-ag-ui-chunks` (or a
`chunk-expander` for incremental use) rewrites them into the explicit
START/CONTENT/END triads so reducers only ever see one shape.

```lisp
(asdf:load-system "ag-ui-protocol")

(let ((agent (ag-ui-protocol:make-ag-ui-agent)))
  (ag-ui-protocol:run-agent
   agent (ag-ui-protocol:make-run-agent-input
          :thread-id "t" :run-id "r"
          :messages (list (ag-ui-protocol:make-ag-ui-message
                           :role "user" :content "hi")))))
```

Incremental handlers call `ag-ui-emit` while `*ag-ui-emit*` is bound by `run-agent`.
If the handler never emits, a returned event list is `mapc`'d onto `:on-event` (`echo-handler`).
`make-ag-ui-app` answers a run with a Clack response function (`(lambda (responder) …)`),
so any Clack server streams it: each event goes out as UTF-8 octets when it is emitted (0.6.1, #25).
A client that hangs up makes the next write fail, which unwinds the run.
`invoke-ag-ui-app` drains the answer in process: `(200 headers ("<sse text>"))`.

Clack app (no HTTP server required to test):

```lisp
(ag-ui-protocol:make-ag-ui-app agent :path "/")
;; POST /  Content-Type: application/json  →  text/event-stream
```

Refused before the agent runs (0.6.0):

- a Host or Origin that does not name the server: **403** (`middleware-cors:wrap-origin-guard`; loopback names by default, `:allowed-hosts` / `:allowed-origins` as there). GET too.
- a POST that is not `application/json`: **415**.
- a body over `:max-body-bytes` octets: **413** (default `http-server-protocol:*max-request-body-bytes*`, 8 MiB, read when the request comes; `nil` = no limit). A body that does not decode: 400 / 415.

In-process callers (tests, a mounted app) send `Host` and `Content-Type`. A server bound to a non-loopback name needs `:allowed-hosts`.

`event-field` takes a keyword from outside the package (`(event-field message :content)`).

`decode-ag-ui-event` tolerates event types this build does not model — they
decode to `unknown-ag-ui-event`, which keeps the source table and re-encodes
verbatim, so one new event from a newer producer cannot abort a run. Pass
`:strict t` to signal instead. `validate-ag-ui-json` stays strict.

Models are [`schema-protocol`](https://github.com/egao1980/schema-protocol) (`defschema`, `:tag type`).
`ag-ui-event` lists its variants explicitly; a new wire event is registered there.
JSON Schema emit/validate (tool `parameters`, incoming events) is
[`schema-protocol-json`](https://github.com/egao1980/schema-protocol-json).

Bindings: [`ag-ui-backend-sse`](https://github.com/egao1980/ag-ui-backend-sse)
(default), [`ag-ui-backend-protobuf`](https://github.com/egao1980/ag-ui-backend-protobuf).

`:format :protobuf` is JSON-as-WKT (`google.protobuf.Value` via serdes `:wkt`),
length-prefixed under `application/vnd.ag-ui.event+proto`. That is **not** the
official `Event` oneof — unknown event types survive as tables.

Official `@ag-ui/proto` Event oneof is `ag-ui-protocol/proto`:
`encode-ag-ui-event-oneof` / `decode-ag-ui-event-oneof` (21 oneof fields; the
other 15 tagged classes signal). HTTP uses a **distinct** media type
`application/vnd.ag-ui.event+oneof` so Accept `+proto` still means WKT.
`make-ag-ui-app` streams length-prefixed frames via a Clack response function
(octet writer, not `princ`). GET on the agent path returns `AgentCapabilities`.
A body that is not JSON or not a RunAgentInput object answers 400 with a plain
message; Accept q-values are parsed strictly (`0`–`1`, three decimals).

Client reducer (`ag-ui-protocol/client`): STATE_DELTA / ACTIVITY_DELTA patches are
bounded by `*max-patch-operations*` (1000) and `*max-patch-nodes*` (100 000 nodes
added per patch). Over a limit, or a failing RFC 6902 operation, signals
`state-patch-error` (an `ag-ui-error`) and leaves the state as it was.

Part of [cl-stack](https://github.com/egao1980/cl-stack) agent-wire
([brief](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ag-ui.md)).
Tracks [#187](https://github.com/egao1980/cl-stack/issues/187).

CI: canned [`cl-repository`](https://github.com/egao1980/cl-repository)
(`test-system.yml`). Deps from `ghcr.io/egao1980/cl-systems`.

## License

MIT
