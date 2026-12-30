# fortmcp

Model Context Protocol (MCP) servers over stdio in Fortran. A program
registers named actions with a description and a handler, and fortmcp
answers `initialize`, `tools/list` and `tools/call`. Messages arrive as bare
JSON lines or framed by `Content-Length` headers, and replies use the
client's framing. `mcp_answer` gives the answer to a single message, for a
server that gets it by HTTP. JSON comes from
[fortstd](https://github.com/lazy-fortran/fortstd).

fortoffice and fo serve their tools through it.

```bash
fo build
fo test
```

fortmcp is MIT licensed ([LICENSE](LICENSE)).
