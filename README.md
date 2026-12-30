# mistnet

mistnet lets an agent debug a Haskell program with
[hdb](https://github.com/well-typed/haskell-debugger), the step-through
debugger for GHC. It has two interfaces: a CLI and an MCP (Model Context
Protocol) server. Both call the same core and print the same text.

Status: proof of concept. Version 0.3.0.0 works with hdb 0.15.0.0 and
GHC 9.14.1 only. [`CHANGELOG.md`](CHANGELOG.md) lists the changes.

## What it does

`mistnet snapshot` runs a program once under hdb. It stops at your
breakpoints or at exceptions. At each stop, it prints the stack, the local
variables and the values of your expressions. Then it ends the session and
stops hdb.

Example, in the root of this repository, with a test program:

```
cabal run mistnet -- snapshot --project test/integration/programs/counter \
  --break app/Main.hs:17 --eval "itemName item" --eval doubled
```

Output:

```
Breakpoints:
  app/Main.hs:17  verified

Stop 1: breakpoint
  Stack:
    Main.report  app/Main.hs:17:3
  Locals:
    _result :: IO () = <fn> :: IO ()
    item :: Item = _
    doubled :: Int = _
  Expressions:
    itemName item :: String = "apple"
    doubled :: Int = 6

Program output:
  start

End: mistnet ended the session after 1 stop. The program did not finish.

Note: _ is a value that the program has not evaluated yet. Ask for an expression to evaluate it.
```

- A breakpoint has the form `FILE:LINE [skip N] [if CONDITION]`. FILE is
  relative to the project folder, or an absolute path. Use `skip` or `if`,
  not both: hdb 0.15.0.0 does not support them together.
- `--break-on-error` stops at an uncaught exception. `--break-on-exception`
  stops at every exception.
- `mistnet snapshot --help` lists all flags.

mistnet never forces a value that the program has not evaluated yet. In
hdb 0.15.0.0, a value that throws when hdb forces it ends the debug session
([hdb issue #405](https://github.com/well-typed/haskell-debugger/issues/405)).
So values come only from `--eval`. If an expression throws, the output shows
the exception, and the session continues. But when a `String` throws in the
middle, hdb 0.15.0.0 ends the debug session. An example is `show xs` for a
list with an element that throws. mistnet then shows the last message of
hdb, which has the cause.

## Requirements

- macOS or Linux.
- GHC 9.14.1 exactly. hdb 0.15.0.0 does not build with GHC 9.14.2
  ([hdb issue #400](https://github.com/well-typed/haskell-debugger/issues/400)).
- hdb 0.15.0.0.

## Install

1. Build hdb. The flags come from the hdb home page:

   ```
   cabal install haskell-debugger-0.15.0.0 -w <path-to-ghc-9.14.1> \
     --allow-newer=base,time,containers,ghc,ghc-bignum,template-haskell \
     --enable-executable-dynamic
   ```

2. Put the GHC 9.14.1 that compiled hdb first on PATH. hdb compares only the
   major and minor version (9.14). So it silently uses any other 9.14 build,
   for example Homebrew's GHC instead of ghcup's GHC.
3. Get the source of the release, and build and install mistnet. mistnet
   is not on Hackage.

   ```
   git clone --branch v0.3.0.0 https://github.com/jozanek/mistnet
   cd mistnet
   cabal install exe:mistnet
   ```

## Use it with an agent

- **CLI:** give the agent the skill file
  [`skills/mistnet/SKILL.md`](skills/mistnet/SKILL.md). It explains the
  flags and how to read the output. Put it where your agent reads skills or
  instructions. mistnet and hdb must be on PATH.
- **MCP:** `mistnet mcp` runs an MCP server on stdio. Its tool `snapshot`
  has the options that an agent needs (not `--load-timeout`, `--hdb` and
  `--trace`), and it prints the same text as the CLI. The server takes hdb
  from PATH. Many MCP clients read a configuration in this form:

  ```json
  {
    "mcpServers": {
      "mistnet": {
        "command": "mistnet",
        "args": ["mcp"]
      }
    }
  }
  ```

The skill file and the description of the `snapshot` tool give the agent
the same facts. Only the MCP texts also say when to use a session (see
below), because the CLI has no session.

The MCP server also has a debug session with state. Only the MCP server
has it, not the CLI. A session loads the project once and keeps the program
stopped between calls, so each later call takes less than a second. hdb
does all the debugging. The session tools are a front end: mistnet speaks
DAP to hdb, as an editor does, and keeps hdb and the stopped program
between the calls of the agent.

- `session_start`: load the project, set the breakpoints, and run the
  program to its first stop. It has the fields of `snapshot`, without
  `stops`. If you give breakpoints, hdb verifies none of them, and
  `exceptions` is `none`, mistnet does not start the program. The session
  stays open for `session_breakpoints` and `session_step`.
- `session_step`: go on from the stop with `continue`, `next` (the next
  line of the same function) or `step_in` (the next place where hdb can
  stop, also inside a called function). It returns the next stop or the
  end of the program. Before the program starts, any action starts it and
  runs it to the first breakpoint or to the end.
- `session_evaluate`: evaluate expressions at the stop.
- `session_breakpoints`: replace all breakpoints, at a stop or before the
  program starts. It can also replace the expressions for later stops.
- `session_end`: end the session, and stop the program and hdb.

There is one session at a time. A session ends after 10 minutes without a
call, when the program or hdb ends it, and when the MCP client closes the
connection.

The server instructions and the tool descriptions tell the agent to use
`snapshot` for one look, and a session when it expects more than one look:
to try another breakpoint or condition, to evaluate more expressions at the
same stop, or to step through the code.

A program that starts from an app, for example an editor, can have a shorter
PATH than your shell. If it cannot find mistnet or hdb, give the full path in
`command`, or set `PATH` in an `env` entry of the server.

## Security

- mistnet runs the program. `--eval` runs any Haskell expression, also IO
  actions such as `readFile`. Use mistnet only on code that you trust, the
  same as `cabal run`.
- An agent with mistnet can run any code through `--eval`. Check what the
  sandbox of your agent covers. Some agents run shell commands in a
  sandbox, but start MCP servers outside it. Then the MCP server, hdb and
  the program can read and change all files that you can.
- hdb speaks DAP (Debug Adapter Protocol) only over TCP. By default, hdb
  0.15.0.0 listens on all network interfaces (0.0.0.0), and a connected
  client can run any code. mistnet starts hdb with `DAP_HOST=127.0.0.1`,
  so hdb listens only on the local machine. Other processes on the same
  machine can still connect while hdb runs. For a snapshot, that is a few
  seconds. A session of the MCP server keeps hdb running until the session
  ends.
- mistnet does not announce `runInTerminal` support. With it, hdb opens
  more ports, on all interfaces.
- mistnet itself listens on no port. The MCP server uses stdio.

To report a security problem, use "Report a vulnerability" on the Security
tab of this repository. Do not open a public issue for it.

## Limits

- Each snapshot runs the program from the start. The CLI has no session
  with state; the MCP server has one (see above).
- In a session, there is no step out of a function: hdb 0.15.0.0 does not
  stop in the caller. Set a breakpoint in the caller, and continue. hdb
  cannot change breakpoints while the program runs, and it cannot pause a
  program that runs. In every check with hdb 0.15.0.0, the stack showed
  only the top frame, not the callers.
- Each snapshot and each session start loads the whole project again. A small program takes 2 to
  4 s. A project with 141 modules took 15 to 18 s. The first load can take
  much longer, for example over a minute: hdb loads all components, with
  the tests and benchmarks, and cabal may have to build their dependencies.
- Breakpoints work only in modules of the project. To stop inside a
  library, the source of the library must be a package of the project (a
  line in `cabal.project`).
- Two breakpoints can mean the same place to hdb, for example two conditions
  on one line, or two lines of one expression. Then hdb keeps only the last
  one, and mistnet shows the other one as `not active`. For two conditions
  on one line, write one breakpoint with `||`.
- For a package outside the project folder, use the absolute path of the
  file, or the path with `..` as `cabal.project` writes it, for example
  `../lib/src/Lib.hs:5`. Another form of the path is not verified, because
  hdb compares paths as text
  ([hdb issue #422](https://github.com/well-typed/haskell-debugger/issues/422)).
- A project cannot load when a test suite or benchmark has
  `build-tool-depends` on an executable of the same project. hdb loads all
  components in one REPL, and cabal cannot build that executable.
- The program cannot read stdin.
- macOS and Linux only. mistnet uses the `unix` package to stop hdb, and the
  `ps` command if hdb ignores SIGTERM.
- `Locals` can show a wrong type for a type variable or a `newtype`. Then
  `show EXPR` gives a wrong value with no error. One cause is
  [GHC issue #28198](https://gitlab.haskell.org/ghc/ghc/-/issues/28198).
  GHC 9.14.1 can also inline a function in bytecode and give a `newtype`
  parameter its inner type. Compare `Locals` with the signature, or with
  the call when the signature has a type variable. When they differ, break
  at the call where the type is known, and evaluate the argument there. Or
  give that type, for example
  `show (Unsafe.Coerce.unsafeCoerce x :: Maybe String)`. A wrong type with
  `unsafeCoerce` can crash the program. For a `newtype` parameter, not a
  type variable, you can also add `{-# NOINLINE f #-}` below the function.
  Then run again, or start a new session. Remove the pragma afterwards.
- mistnet does not show the exit code of the program, because hdb 0.15.0.0
  does not send it. A program that calls `exitWith` ends with "the program
  ended with an uncaught exception", also with `ExitSuccess`: `exitWith`
  throws an exception. The program output shows the exception, for example
  `ExitFailure 3`.

## Repository

| Path | Content |
|---|---|
| `src/Mistnet/` | The core (DAP client, `snapshot`, text output) and both interfaces |
| `app/` | The `mistnet` executable |
| `test/unit/`, `test/integration/` | Tests. The integration tests run real hdb on the programs in `test/integration/programs/`. |
| `skills/mistnet/` | The skill file for the CLI |
| `docs/DESIGN.md` | [The design](docs/DESIGN.md) of the core and the interfaces |

## Development

Run these commands in the root of this repository, with GHC 9.14.1 first on
PATH:

```
cabal build all
cabal test unit
cabal test integration
hlint src app test/unit test/integration/*.hs
fourmolu -i src app test/unit test/integration/*.hs
```

- `cabal test integration` also needs hdb 0.15.0.0, `pgrep`, `ps` and
  `perl` on PATH. It takes about 1 minute.
- Use fourmolu 0.21.0.0. The settings are in `fourmolu.yaml`. CI checks
  the format with the same version.
- hlint and fourmolu skip `test/integration/programs/`. Those programs are
  test data, and the golden files contain their line numbers.

## License

0BSD (Zero-Clause BSD). You can use, copy, change and share mistnet for
any purpose, with no conditions. See [`LICENSE`](LICENSE).
