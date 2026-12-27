import { Buffer } from "node:buffer";

const MAX_FRAME = 100_000;

export class IdentityPipe {
  constructor(input, output, account) {
    if (typeof account !== "string" || !account) throw new Error("Invalid identity account");
    this.input = input;
    this.output = output;
    this.account = account;
    this.iterator = input[Symbol.asyncIterator]();
    this.buffer = Buffer.alloc(0);
    this.tail = Promise.resolve();
    this.failure = null;
    this.checked = false;
    output.on("error", () => { this.failure = new Error("Identity pipe output failed"); });
  }

  async readBytes(length) {
    while (this.buffer.length < length) {
      const { value, done } = await this.iterator.next();
      if (done) throw new Error("Identity pipe disconnected");
      this.buffer = Buffer.concat([this.buffer, value]);
      if (this.buffer.length > MAX_FRAME + 4) throw new Error("Invalid identity pipe frame");
    }
    const result = this.buffer.subarray(0, length);
    this.buffer = this.buffer.subarray(length);
    return result;
  }

  async exchange(request) {
    const data = Buffer.from(JSON.stringify(request));
    if (!data.length || data.length > MAX_FRAME) throw new Error("Invalid identity pipe request length");
    const frame = Buffer.allocUnsafe(data.length + 4);
    frame.writeUInt32BE(data.length);
    data.copy(frame, 4);
    await new Promise((resolve, reject) => this.output.write(frame, error => error ? reject(error) : resolve()));
    const size = (await this.readBytes(4)).readUInt32BE();
    if (!size || size > MAX_FRAME) throw new Error("Invalid identity pipe response length");
    const response = JSON.parse((await this.readBytes(size)).toString("utf8"));
    if (!response || typeof response !== "object" || typeof response.ok !== "boolean") {
      throw new Error("Invalid identity pipe response");
    }
    return response;
  }

  request(account, request, validate = response => response) {
    if (account !== this.account) return Promise.reject(new Error("Identity account mismatch"));
    const operation = this.tail.then(async () => {
      if (this.failure) throw this.failure;
      let response;
      try {
        if (!this.checked) {
          const identity = await this.exchange({ operation: "identity" });
          if (!identity.ok || identity.account !== this.account) {
            this.failure = new Error("Identity account mismatch");
            throw this.failure;
          }
          this.checked = true;
        }
        response = await this.exchange(request);
      } catch {
        this.failure ??= new Error("Identity pipe failed or disconnected");
        throw this.failure;
      }
      if (!response.ok) {
        const code = Number.isSafeInteger(response.code) ? ` (${response.code})` : "";
        throw new Error(`Identity vault operation failed${code}`);
      }
      try {
        return validate(response);
      } catch {
        this.failure = new Error("Invalid identity vault response");
        throw this.failure;
      }
    });
    this.tail = operation.then(() => undefined, () => undefined);
    return operation;
  }

  async writeOnce(account, bundle) {
    if (!(bundle instanceof Uint8Array)) throw new Error("Invalid identity bundle");
    await this.request(account, { operation: "writeOnce", bundle: Buffer.from(bundle).toString("base64") });
  }

  async read(account) {
    return this.request(account, { operation: "read" }, response => {
      if (typeof response.bundle !== "string" || !response.bundle || !/^(?:[A-Za-z0-9+/]{4})*(?:[A-Za-z0-9+/]{2}==|[A-Za-z0-9+/]{3}=)?$/u.test(response.bundle)) {
        throw new Error("Invalid identity vault response");
      }
      return Buffer.from(response.bundle, "base64");
    });
  }
}
