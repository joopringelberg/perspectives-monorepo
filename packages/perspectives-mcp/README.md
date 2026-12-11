# Install Perspectives tools for Copilot in VS Code

This guide is for people who use Visual Studio Code (VS Code) occasionally.
You do not need to be a programmer to follow the installation steps.

The Perspectives package gives Copilot tools to check and explore models written
in the Perspectives language (ARC). The connection is called **MCP**. Although
the package is called a "server", it runs on your own computer: you do not need
to rent a server or keep a separate application open.

You do **not** need the Perspectives source code, PureScript, pnpm, CouchDB,
RabbitMQ, or a running MyContexts application.

## 1. Have these things ready

- A current version of [VS Code](https://code.visualstudio.com/).
- GitHub Copilot working in VS Code, with access to agent tools. Open the Chat
  view and check that you can send a message and receive a reply. Sign in with
  your GitHub account if asked.
- The package file supplied by the Perspectives maintainer, for example
  `perspectives-mcp-server-0.1.0.tgz`. Only install a package from someone you
  trust: it runs software on your computer.
- An internet connection, both for installation and for downloading Perspectives
  models when the tools first run.

These instructions assume you are working on your own computer, not inside a
Dev Container, WSL, or an SSH connection to another computer. For those setups,
ask your maintainer to install and configure the package where the Copilot
session actually runs.

## 2. Install Node.js

Node.js runs the Perspectives tools. It includes a package installer called npm.

1. Visit [nodejs.org](https://nodejs.org/) and choose the **LTS** version for
   your computer. It must be version **22 or newer**.
2. Run the downloaded installer and follow its instructions. Keep the default
   options, including adding Node.js to PATH if that option is shown.
3. Completely quit VS Code and reopen it, so it can find the newly installed
   software.
4. In VS Code, select **Terminal > New Terminal** from the top menu.
   A command area opens at the bottom of the window.
5. Type the following and press **Enter**:

   ```sh
   node --version
   ```

   You should see a version such as `v24.11.0`. The first number must be at
   least 22.
6. Type the following and press **Enter**:

   ```sh
   npm --version
   ```

   You should see another version number. Its first number does not need to
   match Node.js.

If either command is not recognised, stop here and see Troubleshooting below.
If you already had a suitable Node.js version, you can use it without reinstalling.

## 3. Install the Perspectives package

1. Save the supplied `.tgz` file in your **Downloads** folder. Do not unpack it.
   Check its actual filename; a different version number is fine.
2. In the VS Code terminal, switch to that folder:

   **Windows (PowerShell):**

   ```powershell
   cd "$HOME\Downloads"
   ```

   **macOS or Linux:**

   ```sh
   cd "$HOME/Downloads"
   ```

   If you saved the file elsewhere, use that folder instead.
3. Enter this command, replacing the filename if your file has a different name:

   ```sh
   npm install --global "./perspectives-mcp-server-0.1.0.tgz"
   ```

   Wait until the terminal is ready for another command. Installation downloads
   additional software, so it needs internet access. If you see `npm ERR!` or
   `npm error`, do not continue as if installation succeeded.
4. Check the installation:

   ```sh
   npm list --global --depth=0
   ```

   The list should include `perspectives-mcp-server@0.1.0` (or your supplied
   version).
5. Completely quit and reopen VS Code once more.

You only need to install the package once per computer and Node.js installation,
not once per project or conversation. Keep the supplied file in case you need
to reinstall.

## 4. Connect the tools to Copilot

The recommended setup makes the tools available across your local projects.
VS Code's wording can vary by version; an older-version alternative follows.

1. Open a local project with **File > Open Folder**. You can create and choose
   an empty folder for testing. Only trust folders whose contents you trust.
2. Open the **Chat** view. If there is a **Session Target** or harness selector,
   select **Copilot**, not a cloud or remote session.
3. Open the **Command Palette**:
   - Windows or Linux: **Ctrl+Shift+P**.
   - macOS: **Command+Shift+P**.

   The Command Palette is the search box for VS Code commands, not the terminal.
4. Search for and select **MCP: Add Server**.
5. Choose **Command (stdio)**. This tells VS Code to start a local program;
   you do not need a web address.
6. When asked for the command, enter:

   ```text
   perspectives-mcp
   ```

   If there is a separate arguments field, leave it empty.
7. When asked for a server name or ID, enter:

   ```text
   perspectives-pdr
   ```

8. For the configuration destination, choose **Global**, then **Copilot Global**.
   This is a personal setup for your projects on this computer; it does not
   install anything on your colleagues' computers.
9. Review and accept any trust prompt only if it refers to the package and
   command you intended to install.
10. Run **Chat: Open Customizations** from the Command Palette, select
    **MCP Servers**, and find `perspectives-pdr`. Ensure it is enabled.
    If necessary, use its **...** menu and choose **Start Server**.

The Copilot Global configuration is normally stored in
`~/.copilot/mcp-config.json` (`.copilot` inside your home folder).
The guided setup creates the entry for you. For reference, its format is:

```json
{
  "mcpServers": {
    "perspectives-pdr": {
      "type": "stdio",
      "command": "perspectives-mcp",
      "args": [],
      "tools": ["*"]
    }
  }
}
```

Do not replace an existing configuration containing other servers with this
example. Add only the `perspectives-pdr` entry inside its `mcpServers` section,
or use the guided setup.

### If your VS Code has no "Copilot Global" option

Older versions use the editor-managed configuration:

1. Follow **MCP: Add Server** as above, but choose **User** or **Global** when
   asked where to save it, rather than **Workspace**.
2. Run **MCP: List Servers**, select `perspectives-pdr`, and choose **Start Server**
   if it is not already running.
3. In Chat, select **Agent** mode if a mode selector is shown.
4. Open **Configure Tools** (the tools icon near the chat input) and make sure
   the Perspectives tools are selected.

In this older setup, the user `mcp.json` file uses `"servers"` instead of
`"mcpServers"` and does not need the `"tools"` property. These formats are not
interchangeable. Do not create a second server entry if one already exists.
If your interface matches neither setup, update VS Code or ask your maintainer
for help.

## 5. Verify a real tool call

1. Start a **new local Copilot chat** after changing the setup. Use **Copilot**
   as the session target, or **Agent** mode in older versions.
2. Paste this message into Chat:

   > Use the perspectives-pdr MCP server's arc_model_source tool to read
   > model://perspectives.domains#System. Tell me the domain declaration from
   > the returned source. Do not change any files. If the tool is unavailable
   > or fails, report that rather than guessing.

3. If asked to approve the tool call, review it and allow that call.
   You do not need to approve all future tools automatically.
4. Allow extra time for the first request. The runtime starts and downloads
   its initial models at this point, not just when the server connects.
5. Expand the tool-call details in Chat. Check that `arc_model_source` actually
   ran and returned model source containing a `domain` declaration.

**A confident written answer from Copilot is not enough:** the successful
tool result is what verifies the connection. A running server with three listed
tools confirms discovery, but not that downloading models works.

The three available tools are:

| Tool | What Copilot can use it for |
| --- | --- |
| `arc_analyze` | Check a complete ARC model and return errors and warnings. |
| `arc_inspect` | Look up definitions, references, completions, members, and perspectives in ARC source. |
| `arc_model_source` | Read a model installed in this tool's runtime. |

## 6. Use it in later conversations

You do not need to run `perspectives-mcp` manually or leave a terminal open.
Copilot starts the configured server when needed. In a new conversation, make
sure the server is enabled and ask, for example:

> Use perspectives-pdr to check the complete ARC model in my open file.
> Explain any errors and warnings before suggesting changes.

Copilot chooses when to call tools; explicitly naming the server helps direct it.
For `arc_analyze`, an empty diagnostics list (`[]`) means the compiler reported
no errors or warnings for that request.

This runtime is separate from MyContexts. It does not use or change your
MyContexts data. Its temporary models, generated keys, and local data are
discarded when the server exits. Checking source does not install it as a model.
The tools expose no model-editing or peer-synchronisation operations.

The server processes ARC source locally, but can contact model repositories to
resolve dependencies. Copilot's own handling of chat and source remains governed
by your Copilot account and organisation settings; this is not an offline-AI setup.

## Troubleshooting

### Node.js or npm is not recognised

Completely quit and reopen VS Code. If that does not help, reinstall a supported
Node.js LTS version with the default options, then restart VS Code again.

On Windows, if PowerShell says `npm.ps1` cannot run because scripts are disabled,
use `npm.cmd` instead of `npm` in these instructions. There is no need to loosen
your computer's script-execution policy.

### Installation cannot find the package file

Check that the terminal is in the folder containing the `.tgz` file and that the
filename matches exactly, including its version number. Keep the quotes around
the filename. Do not use the name of an unpacked folder.

### Installation reports a permission error

Ask whoever manages your computer or supplied the package to help configure npm
for installations under your own account. Do not bypass security controls or
retry as administrator just to silence the error.

### Copilot cannot start "perspectives-mcp"

First restart VS Code and repeat the installation check in step 3.
If the package is listed but the server still reports "command not found",
`ENOENT`, or a Windows launch error, ask your maintainer to configure the
absolute Node.js and script paths:

1. In the terminal, run:

   ```sh
   node -p "process.execPath"
   npm root --global
   ```

2. In the server configuration, use the first command's output as `command`.
   Set `args` to an array containing one path: the second command's output
   followed by `/perspectives-mcp-server/scripts/mcp-server.mjs`.
   On Windows, use forward slashes in JSON paths, for example `C:/Users/...`,
   or escape each backslash as `\\`. Do not add extra quote characters inside
   the path strings.
3. Save, stop and start the server, and repeat step 5 in a new chat.

### The server runs, but Copilot does not use its tools

Check you configured the server for the session you are actually using, not a
different local, cloud, or remote session. Ensure the server is enabled and its
tools are allowed; in older versions check **Configure Tools**. Start a new chat
and use the explicit test prompt in step 5. Your organisation may restrict MCP
tools; if the commands or tools are unavailable, ask its administrator.

### A tool fails while downloading models or reports a certificate error

Check your internet connection and any organisation firewall or proxy. The
runtime needs access to Perspectives model repositories with trusted TLS
certificates. If a private certificate authority is required, ask your
maintainer for the correct CA file and help adding `NODE_EXTRA_CA_CERTS` to the
server's environment. Do **not** disable certificate verification.

### You need the error details

Run **Chat: Open Customizations > MCP Servers**, open the `perspectives-pdr`
server's **...** menu, and choose **Show Output** if offered. Alternatively use
**MCP: List Servers**, select the server, and choose **Show Output**.
Send the relevant error message and your Node.js and VS Code versions to your
maintainer. Review logs before sharing them; remove private source or credentials.

### Update or remove the package

To update, obtain the new `.tgz` file from your maintainer and repeat step 3
with its filename. Stop and start the server afterwards and verify it again.

To remove it, first disable or uninstall its server entry in **MCP Servers**.
Then run:

```sh
npm uninstall --global perspectives-mcp-server
```

If you edit configuration manually, remove only the `perspectives-pdr` entry,
not other servers or the whole configuration file.

## For maintainers: build the distributable package

From the monorepo root, install the workspace dependencies with pnpm and run:

```sh
pnpm --dir packages/perspectives-mcp pack
```

The package's `prepack` step compiles the Node PDR runtime and bundles it into
the package. `pnpm` writes a `perspectives-mcp-server-0.1.0.tgz` tarball in
`packages/perspectives-mcp/`. Send that tarball and this guide to the recipient.
The README is also included in the package.

For configuration details, see the official
[VS Code MCP setup guide](https://code.visualstudio.com/docs/agent-customization/mcp-servers)
and [configuration reference](https://code.visualstudio.com/docs/agents/reference/mcp-configuration).
