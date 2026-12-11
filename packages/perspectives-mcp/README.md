# Perspectives MCP server

This is a standalone Node.js MCP server for compiling and inspecting ARC source
with the Perspectives Distributed Runtime. It does not require the Perspectives
monorepo at install or run time.

## Build a distributable package

From the monorepo root, install the workspace dependencies and run:

```sh
pnpm --dir packages/perspectives-mcp pack
```

The package's `prepack` step compiles the Node PDR runtime and bundles it into
the package. `pnpm` writes a `perspectives-mcp-server-0.1.0.tgz` tarball in
`packages/perspectives-mcp/`. Send that tarball to the recipient.

The colleague installs it with Node.js 22 or newer and npm:

```sh
npm install --global ./perspectives-mcp-server-0.1.0.tgz
```

Then add the server to VS Code's user or workspace MCP configuration:

```json
{
  "servers": {
    "perspectives-pdr": {
      "type": "stdio",
      "command": "perspectives-mcp"
    }
  }
}
```

The first tool call bootstraps an isolated PDR and requires access to the
Perspectives model repositories with trusted TLS certificates. The PDR uses
in-memory PouchDB and key-value storage; its generated cryptographic keys and
local data are discarded when the MCP server exits. The tools do not install
submitted ARC source or expose mutation or peer-synchronisation operations.
Source is processed locally, but dependency resolution can contact the model
repositories. Configure `NODE_EXTRA_CA_CERTS` if the installation needs a
trusted private CA.

See the core README for the available tools and their behavior.
