# fortmcp delivery plan

fortmcp depends on [fortstd](https://github.com/lazy-fortran/fortstd) only.

## M1: server from fx

- [x] fx's MCP server moved here: actions, `initialize`, `tools/list`,
      `tools/call`, bare JSON and `Content-Length` framing, bounded stdin
      reads with a timeout.
- [ ] fx, fo and fortoffice use fortmcp and fx no longer contains MCP.

Acceptance: fo's and fortoffice's MCP servers answer a client as before.
