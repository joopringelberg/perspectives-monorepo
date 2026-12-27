const CHANNEL_WIDTH = 1_000_000;
const CHANNEL_REQUESTS = new Set([
  "pdrStarted", "isUserLoggedIn", "runPDR", "createAccount", "resetAccount",
  "reCreateInstances", "recompileLocalModels", "removeAccount",
  "recoverFromRecoveryPoint", "resolveUserIntegrityChoice",
]);

export class ChannelOwnership {
  constructor() {
    this.nextIndex = 1;
    this.clients = new Map();
  }

  connect(client) {
    if (typeof client !== "string" || !client || client.length > 128 ||
        [...client].some(char => char.codePointAt(0) < 32 || (char.codePointAt(0) >= 127 && char.codePointAt(0) <= 159)) ||
        this.clients.has(client)) {
      throw new Error("Invalid or duplicate client");
    }
    const channelId = this.nextIndex * CHANNEL_WIDTH;
    if (channelId + CHANNEL_WIDTH - 1 > 2147483647) {
      throw new Error("Channel identifier space exhausted");
    }
    this.nextIndex++;
    this.clients.set(client, channelId);
    return channelId;
  }

  disconnect(client) {
    if (!this.clients.delete(client)) throw new Error("Unknown client");
  }

  validate(client, message) {
    const channelId = this.clients.get(client);
    if (channelId === undefined) throw new Error("Unknown client");
    if (!message || typeof message !== "object" || Array.isArray(message)) {
      throw new Error("Invalid request");
    }
    const owns = id => Number.isSafeInteger(id) && id >= channelId && id < channelId + CHANNEL_WIDTH;
    if (message.proxyRequest !== undefined) {
      if (CHANNEL_REQUESTS.has(message.proxyRequest) && message.channelId === channelId) return;
      if (message.proxyRequest === "unsubscribe" && message.request &&
          typeof message.request === "object" && !Array.isArray(message.request) &&
          owns(message.request.corrId)) return;
      throw new Error("Invalid or misrouted proxy request");
    }
    if (typeof message.request !== "string" || !message.request || !owns(message.corrId)) {
      throw new Error("Invalid or misrouted API request");
    }
  }
}
