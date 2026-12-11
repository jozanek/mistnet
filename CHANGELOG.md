# Changelog for mistnet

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
