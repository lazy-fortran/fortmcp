# fortmcp delivery plan

fortmcp depends on [fortstd](https://github.com/lazy-fortran/fortstd) only.

## M1: server from fortsched

- [x] fortsched's MCP server moved here: actions, `initialize`, `tools/list`,
      `tools/call`, bare JSON and `Content-Length` framing, bounded stdin
      reads with a timeout.
- [x] fortsched, fo and fortoffice use fortmcp and fortsched no longer contains MCP.

Acceptance: fo's and fortoffice's MCP servers answer a client as before.

## Role in the stack

By the [architecture](https://github.com/lazy-fortran/.github/blob/main/ARCHITECTURE.md) every command of the stack is also a tool for agents.

- [ ] fo, dat and fortsched describe a command once. Its help, JSON output and MCP tool follow from this description.
- [ ] MCP over HTTP through fortweb, with the rights of the caller, for `dat serve`.
