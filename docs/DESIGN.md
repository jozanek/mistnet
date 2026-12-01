# mistnet design

This file describes the core: the DAP client and the one-shot `snapshot`.
The CLI and the MCP server do not exist yet. Both will call the same core
and print the same text. All text output is in `Mistnet.Render`.

## Modules

| Module | Job |
|---|---|
| `Mistnet.Dap.Framing` | Write and read the `Content-Length` header of each DAP message. Pure functions. |
| `Mistnet.Dap.Message` | The DAP messages that mistnet uses. Only the fields that it reads. |
| `Mistnet.Dap.Client` | The TCP connection, a reader thread, requests, events, output and the trace file. |
| `Mistnet.Hdb` | Find, start and stop `hdb server`. |
| `Mistnet.Snapshot` | One snapshot session: `runSnapshot :: SnapshotRequest -> IO SnapshotResult`. |
| `Mistnet.Render` | The text for both interfaces: `renderSnapshot :: SnapshotResult -> Text`. |

## A snapshot, step by step

1. Find hdb: the given path, or `hdb` on PATH.
2. Start `hdb server --port N -v 0` in the project folder, with
   `DAP_HOST=127.0.0.1` and without `DAP_PORT`. hdb's stdout and stderr go
   to a log file in a temporary folder.
3. Connect to 127.0.0.1. Retry, because hdb prints its "Running DAP
   server" line before it opens the port.
4. `initialize` without `runInTerminal` support. `launch` with the entry
   file, `main`, the program arguments and `-fdiagnostics-color=never`.
   Wait for the `initialized` event.
5. `setExceptionBreakpoints` with `break-on-error`, `break-on-exception`
   or no filter. hdb answers only when it has loaded the project, so this
   request gets the load timeout.
6. `setBreakpoints`, one request for each file. A condition is the DAP
   `condition`. "Skip N hits" is the DAP `hitCondition` "N".
7. `configurationDone`.
8. Wait for `stopped`, `exited` or `terminated` within the stop timeout.
   Other events do not extend it. At each stop:
   - `exceptionInfo`, at an exception stop
   - `stackTrace` of the thread from the `stopped` event
   - `scopes` of the top frame, and `variables` of each cheap scope, one
     level deep
   - `evaluate` of each expression in the top frame

   Then `continue`, until the stop limit.
9. `disconnect`, with a wait of 2 seconds. After a stop timeout, skip it:
   the program still runs, and hdb cannot answer then.
10. Stop hdb: SIGTERM, and SIGKILL after 2 seconds.

## Timeouts

Every wait has a timeout. When the connection closes, every wait ends at
once. When hdb sends `terminated`, a wait for a reply ends at once.

| Wait | Time |
|---|---|
| Connect | 30 s |
| `launch`, and the first request after it (the project load) | 300 s, `requestLoadTimeout` |
| A stop or the end of the program | 60 s, `requestStopTimeout` |
| Other requests | 30 s |
| `disconnect` | 2 s |
| hdb exit after SIGTERM | 2 s, then SIGKILL |

## Decisions

- **Own DAP types.** mistnet does not depend on the `dap` package. It
  decodes only the messages and the fields that it uses.
- **No expansion of lazy variables.** A `variables` request on a lazy
  variable forces it. If the value throws, the hdb session ends (hdb issue
  #405). So the locals show `_` for a value that is not evaluated yet, and
  values come from `evaluate` only. `evaluate` returns an exception as
  text, and the session continues.
- **Program output.** Output events with the category `stdout` or
  `stderr` are program output. Other output events are hdb's messages.
  mistnet shows them only when the project does not load, and it leaves
  out hdb's long list of GHC flags.
- **Relative paths.** The text shows paths inside the project folder
  relative to it, everywhere, also in the program output.
- **Test programs.** The integration tests run real hdb on the small
  programs in `test/integration/programs/`. Their line numbers matter,
  because the golden files contain them.

## The text

The golden files show the exact text:

- `test/integration/golden/*.txt`: snapshots of the test programs, from
  real hdb sessions
- `test/unit/golden/render.txt`: all parts of the text, from a hand-made
  result

## Not done yet

- The CLI command `mistnet snapshot` and the MCP server. The core
  already accepts a trace file (`requestTraceFile`) for the planned
  `--trace` flag.
- A session with state (start, continue, step, stop).
