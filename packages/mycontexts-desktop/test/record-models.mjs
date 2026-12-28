// SPDX-FileCopyrightText: 2026 Joop Ringelberg (joopringelberg@gmail.com), Cor Baars
// SPDX-License-Identifier: GPL-3.0-or-later

// Installs a throw-away account once, recording the public models it reads, so that the tests run
// offline. Does nothing when there already is a recording; delete that file to use newer models.

import console from "node:console";
import { existsSync } from "node:fs";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import process from "node:process";
import { generateKeys, startHost } from "./host-client.mjs";
import { recordingPath, startModelRepository } from "./model-repository.mjs";

if (!existsSync(recordingPath)) {
  console.log("Recording the public models needed for an installation…");
  const directory = await mkdtemp(join(tmpdir(), "mycontexts-record-"));
  const repository = await startModelRepository({ record: true });
  const host = await startHost({ fixturePort: repository.port });
  const userId = "recorder";
  try {
    await host.command("open", { path: join(directory, "installation.mycontexts"), mode: "create", identity: { userId, keys: await generateKeys() } });
    const { handler } = await host.connect();
    const user = { systemIdentifier: `${userId}desktop`, perspectivesUser: userId };
    const options = { isFirstInstallation: true, useSystemVersion: null, myContextsVersion: "3.0.0" };
    await handler.createAccount(userId, user, options, undefined);
    await handler.runPDR(userId, user, options);
    await host.stop();
    if (repository.missing.size > 0) throw new Error(`Not recorded: ${[...repository.missing].join(", ")}`);
    await repository.save();
  } catch (error) {
    console.error("Recording failed:", error.reason ?? error);
    process.exitCode = 1;
    await host.kill();
  } finally {
    await repository.close();
    await rm(directory, { recursive: true, force: true });
  }
  process.exit();
}
