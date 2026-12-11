perspectives-distributed-runtime
======================

### About
The Perspectives Distributed Runtime (PDR) is part of the software created in the course of the [Perspectives Project](https://academy.perspect.it).

The PDR interprets models written in the Perspectives Language. **Patterns of co-operation** can easily be expressed in PL. Examples of co-operation are: buying and selling, renting stuff, a formal meeting, etc.

The PDR has an API for client programs that offer end users screens to interact with each other. Users of such programs exchange information directly, in a Peer-to-Peer fashion, without intermediate servers that store their information.

### Getting started
The PDR is work in progress. It is not yet in a state that it can be used. Hence, we provide no instructions on how to use it right now. However, [here](./technical%20readme.md) is a page with instructions for developers of the PDR.

### Contributing
The PDR is being intensively developed by the core team. We appreciate feedback on the code you can find in this repository

### Dependencies
#### On Purescript packages belonging to the Perspectives Project
* perspectives-couchdb
* purescript-avar-monadask
* purescript-aff-sockets
* perspectives-apitypes
* perspectives-lru-cache
* perspectives-utilities
* serialisable-nonempty-arrays


#### On Node packages belonging to the Perspectives Project
* perspectives-proxy

### Packages belonging to the project but no core dependencies
* perspectives-react
* perspectives-react-integrated-client
* perspectives-documentation
* perspectives-screens
* screenuploader

### License information
This project is available as open source under the terms of the GPL-3.0-or-later license. For accurate information, please check individual files.


## Docs

- Stable ID mapping sidecar: see `docs/stable-id-mapping.md` for how aliases and snapshots are applied between Phase Two and Phase Three.

## Local MCP server for ARC modelling

The MCP server is a local Node.js stdio adapter, not an MCP endpoint in MyContexts.
It uses the PDR's existing language-server compilation and inspection methods:
`arc_analyze` returns compiler errors and warnings, `arc_inspect` returns definitions,
references, completions, members or perspectives at a zero-based source position,
and `arc_model_source` reads an installed model's source. Analysis does not install
the submitted model. Diagnostics use LSP positions (zero-based); warning positions
may be unavailable. A failed dependency load is reported as a compiler diagnostic,
not as evidence that the source is valid.

To build a distributable npm package from the monorepo root:

```sh
pnpm install
pnpm --dir packages/perspectives-mcp pack
```

Install the resulting tarball globally on the colleague's machine, then
configure VS Code to run the installed `perspectives-mcp` command:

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

See [`packages/perspectives-mcp/README.md`](../perspectives-mcp/README.md) for
packaging and installation instructions.

The first tool call starts a separate, isolated PDR using the Node regression-test
provisioning. It generates fresh signing and transport keypairs and uses in-memory
PouchDB and key-value storage; all data and keys disappear when the server exits.
It does not use or alter a MyContexts installation, and it does not expose
mutation or peer-synchronisation tools. Initial setup downloads the essential
models from their repositories, and imports must be available to the PDR.
Network access and trusted repository certificates are therefore required;
for local development, configure `NODE_EXTRA_CA_CERTS` for the local CA.
Startup can take time. Source sent to these tools is processed locally, although
the runtime may contact model repositories to resolve dependencies. Only connect
trusted MCP clients, since they can submit source and read available model source.

## Layer 1 tests

Run `pnpm run test:layer1` from this package. These tests require no CouchDB or
RabbitMQ service.

The command runs the PureScript Layer 1 suites, followed by all standalone Node
tests matching `test/*.test.mjs`. The Node suites cover context search, database
info (with mocked HTTP), LSP diagnostics and resolution, performance measurement
helpers, and transaction scheduling. They do not run live performance benchmarks.

The parser and compiler suites exercise different stages:

- `Test.Parsing.Arc.Syntax` covers the non-expression grammar;
  `Test.Parsing.Arc` retains supplementary regressions, including screen
  `fillproperty` clauses and independent property permissions. Duplicate legacy
  grammar tests have been removed from the latter.
- `Test.Parsing.Arc.PhaseTwo` checks declaration validation, name qualification,
  and construction of the model's type representation.
- `Test.Parsing.Arc.PhaseThree` checks compiled perspectives, actions, views, and
  role-type normalisation.
- `Test.Query.DescriptionCompiler` checks query functions and their inferred
  domains and ranges, rather than only whether their source parses.
