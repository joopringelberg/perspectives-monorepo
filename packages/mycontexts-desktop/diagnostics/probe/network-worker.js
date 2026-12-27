/* global self */

import { runGuestEgressChecks, runNetworkChecks } from "./network-check.mjs";

self.onconnect = (event) => {
  const port = event.ports[0];
  port.onmessage = async ({ data }) => {
    try {
      const result = await runNetworkChecks(data);
      if (data.externalUrl) result.external = await runGuestEgressChecks(data);
      port.postMessage({ result });
    } catch (error) {
      port.postMessage({ error: error.message });
    }
  };
};
