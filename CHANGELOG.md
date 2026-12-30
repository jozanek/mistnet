# Changelog for mistnet

## Unreleased

- Prepare for a later hdb that sends `terminated` and also refuses the
  set-up request after a failed load (hdb pull request #403). mistnet
  still reports a failed load with hdb's output, for `snapshot` and for a
  session. It also keeps hdb's output if the connection closes right after
  `terminated`.
- When `session_start` has breakpoints, hdb verifies none of them, and
  `exceptions` is `none`, mistnet no longer starts the program. The session
  stays open with the loaded project. Use `session_breakpoints` to change
  the breakpoints, and `session_step` to start the program. Before, mistnet
  ran the program to the end and closed the session. `snapshot` still runs
  the program.
- When a breakpoint condition fails, mistnet now prints up to 5 distinct
  errors once under `Breakpoint condition errors:`, with a count for any
  more. The error comes in the next answer: at a stop, at the end of the
  program, or after a stop timeout. This holds for `snapshot` and for a
  session. Before, the breakpoint showed as `verified`, and mistnet gave no
  reason why the program did not stop.
- mistnet now cuts a value in `Locals` or `Expressions` after 2,000
  characters. The next line shows the full length and how to ask for a part
  with `take`, `drop` and `show`. Before, mistnet printed every value in
  full.
- The README, the skill file, and the `snapshot` and `session_evaluate`
  descriptions now warn that `Locals` can show a wrong type for a type
  variable or a `newtype`, and `show` then gives a wrong value with no
  error. They tell the reader to check `Locals` against the signature, or
  against the call when the signature has a type variable. One cause is a
  GHC bug (GHC issue #28198). GHC 9.14.1 can also inline a function in
  bytecode and give a `newtype` parameter its inner type. For that case,
  the texts also give `{-# NOINLINE f #-}`.
- mistnet now adds a note after an expression error with `Cannot resolve
  unknown runtime type` or `is an interactive-debugger skolem`. The note says
  to break in a caller, or to give the source type (not from `Locals`) with
  `Unsafe.Coerce.unsafeCoerce`. This holds for `snapshot` and for a session.
  Before, the result showed only GHC's message, which names `:print` and
  `:force` for the first error.
- The MCP tool `session_breakpoints` now takes an optional `expressions`
  argument. When you give `expressions`, it replaces the expressions that
  mistnet evaluates at each later stop. An empty list removes them. Without
  `expressions`, the current expressions stay. To change only the
  expressions, send the current breakpoints again. Before, a session kept
  the expressions from `session_start` until the end.
- `mistnet --version` prints the version of mistnet. The CLI and the MCP
  server now take the version from `mistnet.cabal`.
- The skill file and the `snapshot` tool description now explain `Cannot
  resolve unknown runtime type` for evaluated values. They also show how to
  give the type with `Unsafe.Coerce.unsafeCoerce`. Before, they said that
  `show` fails only when the program has not evaluated the value yet.
- When the connection to hdb closes at a stop, a debug session now ends at
  once, and the text says `mistnet failed: hdb closed the connection`.
  Before, `session_start` and `session_step` said that the session is open,
  `session_evaluate` kept it open, and only the next step ended it. The
  answer still has the stop, or the values, that mistnet got.
- When hdb ends the debug session before the program ends, the text now says
  `hdb ended the debug session before the program finished`, with the last
  message of hdb, which has the cause. This holds at a stop and also while
  the program runs, for `snapshot` and for a session. The exit code of
  `mistnet snapshot` is 1. Before, the text said that the program finished,
  or that mistnet ended the session after the last stop, and the exit code
  was 0.
- When an uncaught exception ends the program, the text now says `the program
  ended with an uncaught exception`. Before, it said that the program
  finished. `exitWith` also throws an exception, so a program that calls it
  gets this text too. The exit code of `mistnet snapshot` stays 0.
- After an `evaluate` timeout, the text now says that hdb may still evaluate
  this expression, or one before it. Later requests wait for it. If it does
  not finish, the text says to start again without it. For a session, it says
  to evaluate again to wait. A step or breakpoint change without an answer
  ends the session. This holds for `snapshot` and for a session.
- For code that imports the library: `Mistnet.Run.Types` no longer exports
  `fromStackFrame`, `fromVariable` and `fromEvaluateResult`, and
  `Mistnet.Dap.Client` no longer exports `cradleErrorOutput`. They are inner
  steps of a run, and no exported name replaces them.
- For code that imports the library: `newBreakpoints` in
  `Mistnet.Breakpoints` makes a `Breakpoints` value for one client and one
  project folder. `replaceBreakpoints` takes this value and the breakpoints,
  and gives only their states. The value keeps the files where hdb has
  breakpoints. The module no longer exports `BreakpointFiles`,
  `noBreakpointFiles`, `outsideProject`, `breakpointPaths`,
  `pathThroughProject` and `pathHint`.
- For code that imports the library: `Outcome` has the new constructor
  `OutcomeLastStop`, `Answer` has `EvaluatedLast`, and `evaluateInRun` also
  gives the end of the run. `End` has `EndThrew` and `EndAborted`, and
  `EndFinished` has no exit code. `replaceBreakpoints` gives a `Failure`.
  `Mistnet.Dap.Client` exports `sessionOver` and `exitCode`.
- For code that imports the library: `SessionStart` in `Mistnet.Mcp.Tool`
  now holds a `RunInput`, a new record with the same seven fields. Before,
  it had the fields itself.
- For code that imports the library: `Options` in `Mistnet.Options` is now
  `RunOptions`, without the stop limit, and `defaultOptions` is
  `defaultRunOptions`. The new `SnapshotOptions` holds a `RunOptions` and
  the stop limit: the field `optionsStops` is now `snapshotStops`.
  `buildSnapshotRequest` and `SnapshotCommand` take a `SnapshotOptions`, and
  `buildRunRequest` takes a `RunOptions`.
- For code that imports the library: `Outcome` has the new constructor
  `OutcomeNotStarted`, and `Answer` in `Mistnet.Session` has
  `BreakpointsSetBeforeStart` and `ProgramNotStarted`. `evaluateInRun` in
  `Mistnet.Run` now gives an `EvaluateOutcome` (`EvaluatedAtStop`,
  `EvaluateNotStarted` or `EvaluateRunning`).
- For code that imports the library: `SnapshotResult` now has the field
  `resultConditionErrors :: [Text]`. In `Mistnet.Session`, `Started`,
  `Moved` and `EndedOnRequest` now carry `[Text]` for the condition errors
  since the last answer. `Mistnet.Run` exports `newConditionErrors`.
- For code that imports the library: `SessionBreakpoints` in
  `Mistnet.Mcp.Tool` now has the field `expressions :: Maybe [Text]`.
  `setSessionBreakpoints` in `Mistnet.Session` and `setRunBreakpoints` in
  `Mistnet.Run` now take an extra `Maybe [Text]` argument for the new
  expressions.

## 0.3.0.0 (2026-12-20)

It works with hdb 0.15.0.0 and GHC 9.14.1 only.

The flags of the CLI and the arguments of the MCP tools are the same as
before. The library modules changed, so code that imports them must change.
`Mistnet.Run`, `Mistnet.Run.Types` and `Mistnet.Breakpoints` are new, and
`Mistnet.Snapshot` now holds only the snapshot.

- When one run has a relative and an absolute path to the same file,
  mistnet now keeps the breakpoints of both. Before, hdb kept the
  breakpoints of only one path, and the text still showed all of them as
  `verified`. This holds for `snapshot` and for `session_breakpoints`.
- After a compile error, mistnet ends about 2 seconds sooner. After a load
  timeout, it ends up to 2 seconds sooner. mistnet no longer sends
  `disconnect` when the program did not start: hdb does not answer it
  after a compile error or while it loads the project, and mistnet waited
  2 seconds for the reply.
- The result of an expression of type `SomeException` now shows as a
  value, for example
  `_exception :: SomeException = Prelude.head: empty list`. Before, the
  text said that the evaluation threw an exception.
- When hdb dies while mistnet looks at the last stop of a snapshot, the
  text now ends with `mistnet failed: hdb closed the connection`, and the
  exit code is 1. Before, the text said that mistnet ended the session, and
  the exit code was 0.
- The text of the breakpoints of one file is now right when a line has more
  than one place to stop, for example a line with a `where` binding. hdb
  sends several replies for such a line. mistnet gave them to the wrong
  breakpoints. A breakpoint at line 5 could show as `verified, hdb moved it
  to line 12`. A line with code could show as `hdb sent no answer`.
  Now mistnet sends each breakpoint of a file alone, to get its replies, and
  then all of them together. This holds for `snapshot` and for
  `session_breakpoints`.
- A breakpoint with both `skip` and `if` now says that hdb does not support
  them together. Before, the text said that hdb cannot stop at the line.
  hdb 0.15.0.0 ignores such a breakpoint at each line. The help no longer
  shows this form as an example.
- A breakpoint on a line without code no longer gets the advice to try
  another path when hdb verified a breakpoint in the same file under
  another form of the path.
- mistnet now says when a later breakpoint replaces an earlier one. hdb
  keeps one breakpoint for each place where it can stop, for example for two
  conditions on one line, or for two lines of one expression. So only the
  last one stops the program there. Before, the text showed all of them as
  `verified`. Now the earlier one shows as `not active: replaced by` and the
  later breakpoint. This also holds when you give one breakpoint twice.
- A dead-code line in a package outside the project folder no longer gets
  the advice to try another path. With an absolute path, the text now says
  `hdb sent no answer for this breakpoint`, as with a path with `..`.
- `mistnet mcp --help` now names the `snapshot` tool and the tools of a
  debug session. Before, it said that the server has one tool.

## 0.2.0.0 (2026-12-16)

It works with hdb 0.15.0.0 and GHC 9.14.1 only.

- The MCP server has a debug session with state: the tools
  `session_start`, `session_step` (`continue`, `next` or `step_in`),
  `session_evaluate`, `session_breakpoints` and `session_end`. A session
  loads the project once and keeps the program stopped between calls.
  There is one session at a time. It ends after 10 minutes without a call,
  when the program finishes, and at the end of stdin. The CLI has no
  session.
- The MCP server instructions and the descriptions of `snapshot` and
  `session_start` say when to use a session: when the agent expects more
  than one look at the program. The description of `session_start` also
  says how to find the right condition for a breakpoint in a session.
- The MCP tools answer an argument of the wrong type, or a missing
  argument, with a tool error (`isError: true`), not with a JSON-RPC error.
  The message says what the input schema expects, for example
  `the argument stops must be an integer, not [1]`.
- When cabal cannot load the project, mistnet prints the cabal output as
  lines. Before, it printed hdb's `CradleError` record on one line.
- A breakpoint in a package outside the project folder also works with an
  absolute path. Before, only the path with `..` worked. mistnet sends the
  path as written first. If hdb does not verify it, mistnet tries the path
  through the project folder.
- When hdb does not verify a breakpoint in a file outside the project
  folder, the text says that hdb may know the file by another path.
- Breakpoints also work when the path of the project folder or of a
  breakpoint file has a symbolic link or `..`, for example
  `--project /tmp/demo` on macOS. Before, hdb verified no breakpoint
  there.
- The skill file and the MCP tool description list more limits: the load
  time, breakpoints only in project modules, the `..` path for a package
  outside the project folder, `build-tool-depends` on an own executable, and
  `show` for a value of a type variable. They give the same facts.
- The cabal file has the package metadata and the version bounds of the
  dependencies.

## 0.1.0.0 (2026-12-11)

First release. It works with hdb 0.15.0.0 and GHC 9.14.1 only.

- `mistnet snapshot` runs a program once under hdb. It stops at
  breakpoints (`FILE:LINE [skip N] [if CONDITION]`) or at exceptions. At
  each stop, it prints the stack, the local variables and the values of the
  `--eval` expressions.
- `mistnet mcp` runs an MCP server on stdio. It has one tool, `snapshot`,
  with the options that an agent needs and the same text output as the CLI.
- `skills/mistnet/SKILL.md` is a skill file for agents that use the CLI.
- mistnet starts hdb with `DAP_HOST=127.0.0.1`, so hdb listens only on the
  local machine.
- mistnet stops hdb and its external interpreter after each session, and
  also when SIGTERM or SIGINT stops mistnet.
