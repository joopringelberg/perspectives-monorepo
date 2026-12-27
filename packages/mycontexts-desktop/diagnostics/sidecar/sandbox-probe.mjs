import { readFile } from "node:fs/promises";
import { connect } from "node:net";
import process from "node:process";

if (Object.keys(process.env).some(key => key !== "MYCONTEXTS_SIDECAR_TEST_PROFILE" && key !== "__CF_USER_TEXT_ENCODING")) {
  throw new Error("Unexpected inherited environment");
}
const port = Number(await readFile(`${process.env.MYCONTEXTS_SIDECAR_TEST_PROFILE}/port`, "utf8"));
const socket = connect({ host: "127.0.0.1", port });
socket.setTimeout(2000);
socket.once("connect", () => { socket.destroy(); process.stdout.write("connected\n"); });
socket.once("error", () => { socket.destroy(); process.stdout.write("blocked\n"); });
socket.once("timeout", () => { socket.destroy(); process.stdout.write("timeout\n"); });
