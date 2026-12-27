/* global self */

self.addEventListener("activate", (event) => {
  event.waitUntil(self.clients.claim());
});

self.addEventListener("message", (event) => {
  if (event.data?.messageType !== "relayPort" || !event.data.port) return;
  event.waitUntil(
    self.clients.get(event.source.id).then((client) => {
      if (!client) throw new Error("Diagnostic client is no longer available");
      client.postMessage({ messageType: "youHost", port: event.data.port }, [event.data.port]);
    })
  );
});
