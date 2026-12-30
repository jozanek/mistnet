---
name: mistnet
description: Debug a Haskell program with hdb, the debugger for GHC, through the command mistnet. Use it to see the stack, the local variables and the values of expressions at a line of code or at an exception.
---

# Debug a Haskell program with mistnet

`mistnet snapshot` runs the program once under hdb, the debugger for GHC.
It stops at your breakpoints or at exceptions, and prints the stack, the
local variables and the values of your expressions at each stop. Then the
session ends.

## Run it

Run it in the project folder, the folder with the `.cabal` file:

    mistnet snapshot --break "src/Report.hs:40" --eval "total"

- `--break SPEC`: a breakpoint, in the form `FILE:LINE [skip N] [if CONDITION]`.
  - FILE is relative to the project folder, or an absolute path.
  - `skip N` skips the first N hits.
  - CONDITION is a Haskell expression. The program stops only when it is True.
  - Use `skip` or `if`, not both: hdb does not support them together.
  - Repeat `--break` for more breakpoints.
- `--break-on-error`: stop where the program throws an uncaught exception.
- `--break-on-exception`: stop at every exception.
- `--eval EXPR`: a Haskell expression to evaluate at each stop. Repeat it for
  more.
- `--stops N`: stop at most N times (default 1). Between two stops, the
  program continues.
- `--arg ARG`: an argument for the program. Repeat it for more.
- `--entry FILE`: the file with `main` (default `app/Main.hs`, else `Main.hs`).
- `--timeout SECONDS`: wait at most this long for each stop (default 60).

## Read the result

- At a breakpoint, only the variables that the code at that line uses are in
  scope.
- `_` is a value that the program has not evaluated yet. Ask for it with
  `--eval` to see it. An evaluation forces lazy values. If it throws an
  exception, the result shows the exception. But if a `String` throws in the
  middle, for example `show xs` for a list with an element that throws, hdb
  ends the debug session. Then evaluate a smaller part of the value.
- A value with a constructor shows only its outer constructor: `Just 2`
  shows as `Just`. To see the whole value, evaluate `show EXPR`, for
  example `--eval "show total"`. The type needs a `Show` instance. mistnet
  cuts a value after 2,000 characters, and shows how to ask for a part.
- An expression fails with `Cannot resolve unknown runtime type` when it needs
  an unknown type variable. A type variable stays unknown when the program has
  not evaluated the value yet. It also stays unknown when the value does not
  show its type. Examples are an empty list, and `ids :: t Id` with
  `newtype Id`. Expressions that do not need the type variable still work, for
  example `length xs` for `xs :: [a]`. Break at the call where the type is
  known, and evaluate the argument there. Or give the type:
  `show (Unsafe.Coerce.unsafeCoerce ids :: Set.Set Id)`.
- `Locals` can show a wrong type for a type variable or a `newtype`. Then
  `show EXPR` gives a wrong value with no error. Compare `Locals` with the
  signature, or with the call when the signature has a type variable. When
  they differ, break at the call, or use `unsafeCoerce` with that type. A
  wrong type with `unsafeCoerce` can crash the program. For a `newtype`
  parameter, not a type variable, you can also add `{-# NOINLINE f #-}`
  below the function. Then run again, and remove the pragma afterwards.
- The result also shows the program output so far, and how the session ended,
  for example with a compile error, or with no stop within the timeout.

## Examples

Stop at the third hit of a line, and see two values:

    mistnet snapshot --break "src/Report.hs:40 skip 2" --eval "total" --eval "length rows"

Stop only when a condition is True:

    mistnet snapshot --break "src/Report.hs:40 if total > 100" --eval "row"

Find where an uncaught exception comes from:

    mistnet snapshot --break-on-error

## Limits

- Each call runs the program from the start, and loads the whole project
  again. A small project takes 2 to 4 seconds. A large one takes longer, and
  the first load can take more than a minute.
- Breakpoints work only in modules of the project. To stop inside a library,
  the source of the library must be a package of the project.
- For a package outside the project folder, use the absolute path of the
  file, or the path with `..` as `cabal.project` writes it, for example
  `../lib/src/Lib.hs:5`.
- A project cannot load when a test suite or benchmark has
  `build-tool-depends` on an executable of the same project.
- The program cannot read stdin.
