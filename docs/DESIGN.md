# mistnet design

This file describes the core (the DAP client, the one-shot `snapshot` and
the debug session with state) and its two interfaces, the CLI and the MCP
server. Both interfaces call the same core and print the same text. All
text output is in `Mistnet.Render`.

## Modules

| Module | Job |
|---|---|
| `Mistnet.Dap.Framing` | Write and read the `Content-Length` header of each DAP message. Pure functions. |
| `Mistnet.Dap.Message` | The DAP messages that mistnet uses. Only the fields that it reads. |
| `Mistnet.Dap.Client` | The TCP connection, a reader thread, requests, events, output and the trace file. Its errors are values: `ClientError` and `ConnectError`. |
| `Mistnet.Hdb` | Find, start and stop `hdb server`. |
| `Mistnet.Hdb.Dialect` | How hdb talks: the requests of a run, their order and arguments, and what hdb's answers mean (steps 4, 5, 7 and 8 below). `setUp` loads the project and sets the breakpoints with `Mistnet.Breakpoints`. `startProgram` starts the program (`configurationDone`). `waitForStop` and `goOn` give a `Wait`: a stop with its `StopPoint`, no stop within the time, or the `Failure` that ends the wait. `lookAt` and `evaluateAt` take the `StopPoint`. `endBeforeStart` decides how a run ended when it failed after the load and before `startProgram`. `endDebugSession` sends `disconnect` when a run that started is over, and decides how it ended. `programOutput` gives the output of the program, and `conditionErrors` reads hdb's messages about failed breakpoint conditions. The library does not export this module: only `Mistnet.Run` uses it. |
| `Mistnet.Signals` | Stop hdb when SIGTERM or SIGINT stops mistnet. |
| `Mistnet.Breakpoints` | The breakpoints of a run. Its interface has two jobs: the syntax `FILE:LINE [skip N] [if CONDITION]` (`parseBreakpointSpec`, `renderBreakpointSpec`), and the setting (`newBreakpoints`, `replaceBreakpoints`). A `Breakpoints` value belongs to one connection: it holds the client, and it keeps the files where hdb has breakpoints. The rest is implementation: the paths of a file, the grouping of the breakpoints by real path, the `setBreakpoints` requests, and the rules for the replies. When hdb verifies no breakpoint of a file outside the project folder, its breakpoints get a `PathHint`, and `Mistnet.Render` writes its sentence. When hdb compares real paths (hdb pull request #424), the extra requests can go from this module alone, with the tests in `ScriptedTests` that expect a second path. The hint can go too, but its type is in `Mistnet.Run.Types` and its sentence is in `Mistnet.Render`. |
| `Mistnet.Run` | A debug run, for the snapshot and the session. `withRun` connects to the DAP server of a `Connector`, loads the project and sets the breakpoints. When the request has breakpoints, hdb verifies none of them, and no stop at exceptions is set, the run waits before `startProgram` (`OutcomeNotStarted`). Otherwise it starts the program and waits for the first stop. It has only the rules of a run: `Mistnet.Hdb.Dialect` and `Mistnet.Breakpoints` send the requests. Only the `disconnect` of a run that is still at a stop comes from here (`finishRun`). `hdbConnector` is the real connector (steps 1, 2 and 10 below). After that, the caller uses `stepRun`, `evaluateInRun`, `setRunBreakpoints`, `newOutput` and `finishRun`. A run keeps its state: where the program is, the stop count, and the output that it gave so far. It also keeps the expressions for each stop. Before the start, at a stop, and while the program runs, the state also holds the client and its `Breakpoints` in one value, because they begin and end together. |
| `Mistnet.Run.Types` | The types of a run: what it takes (`RunRequest`), what it gives, and how it fails (`Failure`). |
| `Mistnet.Snapshot` | One snapshot: `runSnapshot :: SnapshotRequest -> IO SnapshotResult`. A `SnapshotRequest` is a `RunRequest` and the stop limit. `runSnapshot` calls `stepRun` until the stop limit. When `withRun` gives `OutcomeNotStarted`, `runSnapshot` still starts the program with `stepRun`, because a snapshot has no later call to change the breakpoints. A `SnapshotEnd` is the end of the run, the stop limit, or a stop timeout. A run gives an `End` only when the program ended or the run failed. |
| `Mistnet.Session` | The debug session with state: one thread per session, its mailbox, and the idle time. Its start takes a `RunRequest`: a session has no stop limit. |
| `Mistnet.Render` | The text for both interfaces: `renderSnapshot :: SnapshotResult -> Text`, and `renderSessionReply` for the answers of a session. It writes the text of every failure. It imports no `Mistnet.Dap` module, but it sees the client's errors through `Mistnet.Run.Types`, so a new client error also needs a change here. |
| `Mistnet.Options` | Check the input of both interfaces, and build the request: `buildRunRequest` for a session start, `buildSnapshotRequest` for a snapshot. It reads the breakpoints with `parseBreakpointSpec`. |
| `Mistnet.Cli` | The command line: `mistnet snapshot`, `mistnet mcp` and `mistnet --version`. |
| `Mistnet.Mcp`, `Mistnet.Mcp.Tool` | The MCP server and its tools: `snapshot` and the five session tools. |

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
6. `setBreakpoints`, for each file. A request replaces all breakpoints of
   its source, so mistnet groups the breakpoints by the real path of the
   file. A relative and an absolute path to one file are in the same group.
   mistnet sends each breakpoint of the group alone, and then all of them
   in one request (see "One answer for each breakpoint"). A group with one
   breakpoint needs one request. A condition is the DAP `condition`. "Skip
   N hits" is the DAP `hitCondition` "N". mistnet sends the path as the
   user wrote it. Until hdb shows that it knows the file, mistnet tries
   other forms of the paths of the group. An absolute path has more forms
   than a relative path (see "More paths for a breakpoint"). All of this is
   in `Mistnet.Breakpoints`.
7. `configurationDone`.
8. Wait for `stopped`, `exited` or `terminated` within the stop timeout.
   Other events do not extend it. At each stop:
   - `exceptionInfo`, at an exception stop
   - `stackTrace` of the thread from the `stopped` event
   - `scopes` of the top frame, and `variables` of each cheap scope, one
     level deep
   - `evaluate` of each expression in the top frame

   Then `continue`, until the stop limit. A `stopped` event without a
   thread ID ends the run: mistnet needs the thread to look at the stop
   and to go on. When the connection closes at a stop, or hdb ends the
   debug session there, the run is over, also at the stop limit. It
   keeps the stop with the data that mistnet got (see "A stop needs hdb").
9. `disconnect`, with a wait of 2 seconds. When hdb ended the debug
   session, the reply also shows how the run ended (see "One place decides
   how a run ended"). After a stop timeout, skip it: the program still
   runs, and hdb cannot answer then. Also skip it when a step before 8
   failed: the program did not start. hdb does not answer while it loads
   the project, or after a compile error.
10. Stop hdb: SIGTERM, and SIGKILL after 2 seconds. The SIGKILL goes to hdb
    and to every process that hdb started (found with `ps`), also the
    external interpreter that runs the program. The interpreter has its own
    process group, so a signal to the group of hdb would miss it.

## Timeouts

Every wait has a timeout. When the connection closes, every wait ends at
once. When hdb sends `terminated` or `exited`, a wait for a reply ends at
once, except the wait for the reply to `disconnect`.

| Wait | Time |
|---|---|
| Connect | 30 s |
| `launch`, and the first request after it (the project load) | 300 s, `requestLoadTimeout` |
| A stop or the end of the program | 60 s, `requestStopTimeout` |
| Other requests | 30 s |
| `disconnect` | 2 s |
| hdb exit after SIGTERM | 2 s, then SIGKILL |
| A session without a call | 600 s, then the session ends |

## A session with state

A session uses the same run as a snapshot (`Mistnet.Run`, steps 1 to 8),
and then it waits for calls. When the request has breakpoints, hdb
verifies none of them, and `exceptions` is `none`, it waits after step 6
before `configurationDone`. Each session runs in a thread of its own
(`Mistnet.Session`). That thread holds hdb, and its cleanup code stops hdb
(step 10). The calls reach it through a mailbox, one at a time. There is
one session at a time: a new start ends the open session first. To end a
session from outside, mistnet throws an exception to its thread. This
works in every state of the thread, also while hdb loads the project or
the program runs.

- **Step:** `continue`, `next` or `stepIn` with the thread of the last
  `stopped` event, then a wait as in step 8. Before the program starts, any
  step sends `configurationDone` and waits for the first stop. After a stop
  timeout the program still runs, and hdb does nothing on `pause`. Then a
  step sends no request: it only waits again.
- **Evaluate:** `stackTrace`, then `evaluate` in the top frame. hdb gives
  the frames new IDs at each stop, also at each `stackTrace` request. An
  old ID gives no error, only "not in scope". So the session asks for the
  stack at each call, and the agent never sees a frame ID. Before the
  program starts, there is no stop, and the answer says so. When hdb goes
  away during the call, the answer has the values that mistnet got, and the
  session ends.
- **Breakpoints:** `setBreakpoints` with no breakpoints for each file that
  had breakpoints, then the new ones (as in step 6). When the call also
  gives `expressions`, they replace the expressions for later stops. Works
  at a stop and before the program starts: while the program runs, hdb does
  not answer `setBreakpoints`.
- **End:** on a call, after the idle time, when the run ends or the
  session fails, at the end of stdin (`runMcpServer` ends the open
  session before it returns), and on SIGTERM or SIGINT (the session thread
  is registered with `stopOnSignal`). The end sends `disconnect` as in
  step 9. An answer that ends the session goes out after hdb has stopped.
  A later call says how the last session ended: after the idle time, or
  with a failure and its text.
- **Cancel:** an MCP client can cancel a call. The library then stops the
  thread of the call with an exception. A cancelled `session_start` ends
  its session, because no later call would use it. After another cancelled
  call, the session stays open, and the session thread finishes its work.
- **No step out.** hdb 0.15.0.0 answers `stepOut`, but it does not stop in
  the caller: it runs to a breakpoint further up, or to the end. This
  happened in IO code, with a lazy argument, and after a strict `let`. hdb
  passes the step to GHC, and GHCi's `:stepout` does the same in GHC
  9.14.1, 9.14.2 and 10.1.20261018. The stack showed only the top frame in
  every check. So mistnet offers no step out.

## Interfaces

Both interfaces turn their input into the types of `Mistnet.Options`. A
session start has `RunOptions`, and `buildRunRequest` checks them. A
snapshot has `SnapshotOptions`: `RunOptions` and the stop limit, and
`buildSnapshotRequest` checks both. So the interfaces accept the same input
and give the same error messages. A breakpoint is text in both:
`FILE:LINE [skip N] [if CONDITION]`.

- **CLI:** `mistnet snapshot` prints the text on stdout. Exit codes: 0
  when the snapshot ran (also after a stop timeout, or when the program
  threw an exception), 1 when mistnet could not run the program (for
  example a compile error, or no hdb) or when the connection to hdb closed
  or hdb ended the debug session before the program ended, 2 for wrong
  input, 143 after SIGTERM.
- **MCP:** `mistnet mcp` runs an MCP server on stdio. The tool `snapshot`
  has the CLI options that an agent uses: `project`, `entry`, `args`,
  `breakpoints`, `exceptions` (`none`, `uncaught` or `all`),
  `expressions`, `stops` and `timeout`. The settings for the operator
  (`--hdb`, `--load-timeout`, `--trace`) exist only in the CLI. The MCP
  server takes hdb from PATH and uses the default load timeout. The
  session tools exist only in the MCP server: `session_start` (the fields
  of `snapshot` without `stops`), `session_step` (`action`: `continue`,
  `next` or `step_in`), `session_evaluate` (`expressions`),
  `session_breakpoints` (`breakpoints`, `expressions`) and `session_end`.
  An argument of the wrong type, or a missing argument, gives a tool error
  (`isError: true`), not a JSON-RPC error, as MCP 2025-11-25 asks. Then the agent sees the
  message and can correct the call. The message names the type that the
  input schema expects.
- **Same help:** the description of the `snapshot` tool has the same facts
  as the skill file for the CLI (`skills/mistnet/SKILL.md`). Only the MCP
  texts (the server instructions and the descriptions of `snapshot` and
  `session_start`) also say when to use a session: for more than one look
  at the program. The skill file does not, because the CLI has no session.
- **Same text:** integration tests run the CLI and the MCP server with the
  request of a core test, and compare the text with its golden file.

## Decisions

- **Own DAP types.** mistnet does not depend on the `dap` package. It
  decodes only the messages and the fields that it uses.
- **One run for the snapshot and the session.** The rules of a run are in
  `Mistnet.Run` only: change the breakpoints before the start and at a stop,
  evaluate only at a stop, and send no `disconnect` while the program runs
  or when it did not start. So the snapshot and the session follow the same
  rules.
- **A stop needs hdb.** `Mistnet.Run` has one rule before the start and at
  a stop: when the connection closed, or hdb ended the debug session, the
  run is over.
  The run asks the client (`sessionOver`) each time it reads its phase
  (`phaseOf`). It does not search the failures of the requests. When hdb
  ends the debug session, it sends `terminated` and then an error reply to
  the request, so the request can fail in two ways: with that error, or
  with the end of the session. mistnet can see either one first. An
  `OutcomeLastStop` has the last stop and the end of the run. So
  `OutcomeStop` always means that the run can go on, and the snapshot and
  the session hear the same end.
  A request without a reply in time does not end the run: hdb can still
  answer the next one.
- **One place decides how a run ended.** A run that started ends in
  `endRun` (`Mistnet.Run`), at a stop and also after a step. `endRun` calls
  `endDebugSession` (`Mistnet.Hdb.Dialect`), and keeps the `End` that it
  gives. The order of hdb's events and the codes in them are one piece of
  knowledge about hdb, so they are in one function there. hdb 0.15.0.0
  sends `terminated` when the program ended, but also when its own debugger
  thread died, for example when a `String` threw while hdb read it. So
  `terminated` alone does not say that the program ended. The `exited`
  event does, with its code. In the first case, hdb sends it just after
  `terminated` (`handleEvalResult` in `Development.Debug.Adapter.Evaluation`).
  In the second case, hdb does not send it (`handleErrors` in
  `Development.Debug.Adapter.Interface`).
  hdb sends both events before it reads the next request. So
  `endDebugSession` sends `disconnect` first: after the reply, no `exited`
  event can come. A wait with a time limit would be a guess.
  The codes in the event are hdb's own, not the exit codes of the program:
  0 when `main` returned (`EndFinished`), and 42 for each exception
  (`EndThrew`). `exitWith` throws an exception, so it gives 42 with each
  exit code, also with `ExitSuccess`. For this reason, the text shows no
  exit code. With 43 (hdb could not run the program), with another code and
  without a code, the end is `EndAborted`, with the last message of hdb.
  hdb writes the cause there before it sends `terminated`. The error reply
  has the same text, but after a step no request waits for it.
  The set-up has its own rule: there, `terminated` means that the project
  did not load, and hdb may not answer `disconnect`. A failure after the
  load and before `startProgram` ends in `failBeforeStart` and
  `endBeforeStart`, without `disconnect`.
- **A run takes its DAP server as a parameter.** `withRun`,
  `runSnapshotWith` and `newSessionsWith` take a `Connector`: it gives
  the port of a DAP server, and cleans up after the run. The run itself
  connects to the port and closes the connection. `hdbConnector` does
  what steps 1, 2 and 10 above say, and it registers the thread with
  `Mistnet.Signals`. A test can give the port of a DAP peer in the test
  process, which answers from a script.
- **Exports are for callers.** A module exports a name for a caller, or so
  that a test can run the module without hdb (`runSnapshotWith`,
  `newSessionsWith`, `mcpTools`). It does not export an inner step only for
  a test. A test of that step goes through the interface, with the scripted
  peer or with a `Connector` of its own.
- **hdb's conventions in the core.** `Mistnet.Hdb.Dialect` turns hdb's
  answers into the types of `Mistnet.Run.Types`. Three of them hide a
  convention of hdb: the result of an expression (`Evaluation`), a local
  variable that the program has not evaluated yet (`Local` without a
  value), and the stack frames without the frame ID (`Frame`). So
  `Mistnet.Render` does not read these conventions. The comments in
  `Mistnet.Hdb.Dialect` give hdb's rules. Its interface has no DAP
  message, and it exports no conversion (see "Exports are for callers").
  The text of a GHC error is not a convention of hdb. `Mistnet.Render`
  looks for two GHC messages inside `Untyped`, only to add a note. An
  integration test fails when GHC changes them.
- **Two modules know how hdb talks.** `Mistnet.Hdb.Dialect` knows the load,
  the steps, the stops and the end. `Mistnet.Breakpoints` knows the
  breakpoints: their paths, their requests and the replies. These rules are
  many, and the extra requests can go from one module. `Mistnet.Run` knows
  when it can ask: hdb answers most requests only at a stop. It has one more
  rule of hdb, because the rule must hold before hdb starts: the path of the
  project folder is the real path (see "The real project folder").
  `Mistnet.Dap.Client` knows DAP, and no text of hdb.
- **The set-up decides what a failed load is.** During the set-up, three
  cases mean that hdb could not load the project. The session ended, hdb
  returned a `CradleError`, or hdb wrote messages before it refused a
  request. In the third case (hdb pull request #403), mistnet shows hdb's
  messages. It adds the error text of the reply when hdb has not printed
  that text yet. A failed load can also come in the reply to
  `setBreakpoints`. So `setUp` also sets the breakpoints, and turns each
  `Failure` of the set-up into an `End`. After the start, `endDebugSession`
  does this for the `Failure` that ends the run (see "One place decides how
  a run ended").
- **Only the run keeps its end.** `setUp`, `endBeforeStart` and
  `endDebugSession` say with an `End` how the run ended. `Mistnet.Run`
  alone changes the state of the run.
- **Failures are values.** The core gives each failure as a value, not as
  a sentence: `Failure` in `Mistnet.Run.Types` (for example no hdb, a
  load timeout, or a reply that mistnet cannot read), and `ClientError`
  and `ConnectError` in `Mistnet.Dap.Client` (no reply in time, a closed
  connection, a failed request). A text in a value comes from hdb, from
  an exception or from a decoder (aeson's or mistnet's own).
  `Mistnet.Render` writes their sentences. The input checks of the
  interfaces (`Mistnet.Options`, `Mistnet.Mcp`) still give their
  messages as text.
- **No expansion of lazy variables.** A `variables` request on a lazy
  variable forces it. If the value throws, the hdb session ends (hdb issue
  #405). So the locals show `_` for a value that is not evaluated yet, and
  values come from `evaluate` only. `evaluate` returns an exception as
  text, and the session continues. But when a `String` throws in the
  middle, the hdb session ends here too.
- **Program output.** Output events with the category `stdout` or
  `stderr` are program output. Other output events are hdb's messages.
  mistnet shows them when the project does not load, without hdb's long
  list of GHC flags. When a breakpoint condition fails, hdb sends one
  `output` event without a category for each line: the first starts with
  `Evaluation of conditional breakpoint expression failed with `, then any
  continuation lines, and `Ignoring...` at the end. mistnet reads only
  complete errors (with `Ignoring...`), and prints at most 5 distinct
  errors once in the next answer (at a stop, at the end of the program, or
  after a stop timeout), with a count for any more. When hdb ends the debug
  session before the program ends, mistnet shows only the last message of
  hdb.
- **A failed cabal load.** When cabal cannot load the project, hdb sends
  no output events. It answers the `launch` request with an error. The
  message is the text of a `CradleError` record of hie-bios. mistnet shows
  the entries of its `cradleErrorStderr` list as lines, without the
  entries that repeat the command and its environment. Without output
  events from hdb, another error message stays as it is, after "mistnet
  failed".
- **Relative paths.** The text shows paths inside the project folder
  relative to it, everywhere, also in the program output.
- **The real project folder.** hdb names each module by a path that starts
  with its real current folder. So `withRun` takes the symbolic links
  and the `..` out of the path of the project folder. Without this, hdb
  verifies no breakpoint, for example with a project in `/tmp` on macOS.
- **More paths for a breakpoint.** hdb 0.15.0.0 compares the path of a
  breakpoint with the paths of the modules as text (hdb issue #422). It
  knows a module by the path that the project gives it. For a package that
  `cabal.project` names as `../lib`, this is `PROJECT/../lib/...`. For a
  package that `cabal.project` names by an absolute path, it is the
  absolute path. mistnet cannot ask hdb which form it knows. So for an
  absolute path it tries three forms, until hdb shows that it knows the
  file: the path as the user wrote it, the real path (without symbolic links
  and `..`), and the path through the project folder. A verified reply shows
  this. No reply for a breakpoint also shows it: for a path that it does not
  know, hdb sends one reply that is not verified. When no form shows it for
  a file outside the project folder, `Mistnet.Breakpoints` gives the
  breakpoint a `PathHint`, and the text says that hdb may know the file by
  another path. hdb pull request #424 compares the real paths. When mistnet
  needs an hdb release with this change, the extra requests and the hint can
  go.
- **One answer for each breakpoint.** DAP asks for one reply for each
  breakpoint of a `setBreakpoints` request, in the same order. hdb 0.15.0.0
  sends several verified replies for some `where` bindings, all with one
  start and one end, and none for dead code. The list has no link from a
  reply to its breakpoint. So mistnet sends each breakpoint of a file alone:
  all replies to this request are for this breakpoint. Each request replaces
  the one before, so the last request has all breakpoints of the file.
  mistnet sends it only when hdb verified a breakpoint.
  hdb keeps one breakpoint for each place where it can stop, and the last
  one in a request wins. So mistnet compares the places in the replies. When
  a later breakpoint has the place of an earlier one, the answer for the
  earlier one is `Replaced`. A place is the start and the end of an
  expression: two expressions can start at one column of one line.
  The line in a reply is the line where the expression starts. For a line
  inside an expression over several lines, this is an earlier line.
  Another way is to ask `breakpointLocations` for each breakpoint, and to
  cut the list of one request into groups. It needs rules about the
  replies of hdb, and it can give dead code the answer of another
  expression on the same line.
  When hdb sends one reply for each breakpoint, one request for each file
  is enough again. The integration tests with the program `bindings` check
  the answers. They can pass with such a release too, so look at the
  replies in a trace file when you move to a new hdb release.
- **Skip together with a condition.** hdb 0.15.0.0 ignores a breakpoint with
  a hit count and a condition, at each line, and does not say why. The
  answer is `SkipWithCondition`, and the text gives the reason. The golden
  file `bindings-skip-and-condition` fails when hdb supports both.
- **Signals.** On SIGTERM, a GHC program ends at once, and no cleanup code
  runs. On SIGINT, GHC throws `UserInterrupt` to the main thread only, but
  the MCP server runs each tool call in its own thread. In both cases hdb
  kept running. So `Mistnet.Signals` handles both signals. It throws an
  exception to each thread that holds hdb (for a snapshot or a session),
  waits until they have stopped hdb, and then stops the main thread. `stopHdb` cannot be stopped
  halfway. After SIGKILL, hdb still keeps running.
- **Test programs.** The integration tests run real hdb on the small
  programs in `test/integration/programs/`. Their line numbers matter,
  because the golden files contain them.
- **A scripted DAP peer.** Real hdb does not close the connection during a
  request when a test asks for it. And hdb 0.15.0.0 never takes two other
  paths: it always sends the thread ID in a `stopped` event, and it never
  sends `exited` without `terminated`. mistnet handles both cases, because
  another version of hdb can differ. So the unit tests (`ScriptedTests`)
  run the core against a DAP peer in the test process (`ScriptedPeer`)
  that answers from a script. A `Connector` gives the run the port of the
  peer in place of hdb. The peer also reports each request that the script
  does not expect, so a test can check that mistnet sends no `disconnect`
  while the program runs. These tests need no hdb. The integration tests
  stay, to check that hdb still behaves as the other scripts assume.
- **No build-tool-depends.** The integration tests do not run the mistnet
  executable. With `build-tool-depends: mistnet:mistnet`, hdb cannot load
  this project: hie-bios loads all components in one multi-component
  REPL, and then cabal cannot build the executable. So the test executable
  runs `Mistnet.Cli.main` itself when its first argument is the marker
  `--run-as-mistnet` (see the module `MistnetProcess`). The mistnet
  executable only calls `Mistnet.Cli.main`.
- **Whole values need `show`.** For a value with a constructor, `evaluate`
  returns only the outer constructor: `Just 2` shows as `Just`. mistnet
  does not expand the value (see "No expansion of lazy variables"). The
  skill file and the MCP tool description tell the agent to evaluate
  `show EXPR`.
- **Long values.** `Mistnet.Render` cuts a value in `Locals` or
  `Expressions` after 2,000 characters. One large `String` or `show` result
  then cannot hide the rest of the stop. The next line gives the full
  length and shows `take`, `drop` and `show` to read another part. hdb
  prints a `String` and a `Text` with `show`, so the cut counts quotes and
  escapes. With `show` in the hint, `drop` counts the same text. Compiler
  errors and thrown exceptions stay in full. A compiler error tells the
  reader how to correct the expression. The hint cannot work on an
  expression that throws, and the backtrace is at the end of the text.

## The text

The golden files show the exact text:

- `test/integration/golden/*.txt`: snapshots of the test programs, from
  real hdb sessions
- `test/unit/golden/render.txt`: all parts of the text, from a hand-made
  result

## Not done yet

- A session with state in the CLI. It needs a background process that
  holds hdb between two commands.
