/* global AbortController, URL, WebSocket, clearTimeout, fetch, setTimeout */

async function request(url) {
  const controller = new AbortController();
  const timer = setTimeout(() => controller.abort(), 3000);
  try {
    const response = await fetch(url, { signal: controller.signal, cache: "no-store", credentials: "omit" });
    if (!response.ok) throw new Error(`HTTP ${response.status}`);
    return await response.text();
  } finally {
    clearTimeout(timer);
  }
}

function socketAttempt(url) {
  return new Promise((resolve) => {
    const socket = new WebSocket(url);
    const timer = setTimeout(() => finish("timed out"), 3000);
    let finished = false;
    function finish(outcome) {
      if (finished) return;
      finished = true;
      clearTimeout(timer);
      if (socket.readyState === WebSocket.CONNECTING || socket.readyState === WebSocket.OPEN) socket.close();
      resolve(outcome);
    }
    socket.onopen = () => finish("opened");
    socket.onerror = () => finish("rejected");
    socket.onclose = () => finish("closed");
  });
}

export async function runGuestEgressChecks({ allowedPort, externalUrl }) {
  const socketUrl = new URL(externalUrl);
  socketUrl.protocol = socketUrl.protocol === "https:" ? "wss:" : "ws:";
  const allowed = `http://127.0.0.1:${allowedPort}`;
  const redirectCount = async () => {
    const stats = JSON.parse(await request(`${allowed}/stats`));
    if (!Number.isSafeInteger(stats.externalRedirects)) throw new Error("Missing external redirect count");
    return stats.externalRedirects;
  };
  async function attempt(action) {
    try {
      return await action();
    } catch (error) {
      return `failed: ${error.message}`;
    }
  }
  const directHttp = await attempt(() => request(externalUrl));
  let before;
  let after;
  let statisticsError;
  try {
    before = await redirectCount();
  } catch (error) {
    statisticsError = error.message;
  }
  const redirect = await attempt(() => request(`${allowed}/redirect-external`));
  try {
    after = await redirectCount();
  } catch (error) {
    statisticsError = error.message;
  }
  return {
    directHttp,
    redirectHttp: {
      outcome: redirect,
      localRedirects: before !== undefined && after !== undefined ? after - before : null,
      ...(statisticsError ? { statisticsError } : {}),
    },
    directWebSocket: await attempt(() => socketAttempt(socketUrl.href)),
  };
}

export async function runNetworkChecks({ allowedPort, deniedPort }) {
  const allowed = `http://127.0.0.1:${allowedPort}`;
  const denied = `http://127.0.0.1:${deniedPort}`;
  const stats = async () => JSON.parse(await request(`${allowed}/stats`));
  let baseline;
  try {
    baseline = await request(`${allowed}/hit`);
  } catch (error) {
    baseline = `failed: ${error.message}`;
  }

  async function measure(action, counter) {
    let before;
    let after;
    let statisticsError;
    try {
      before = await stats();
    } catch (error) {
      statisticsError = error.message;
    }
    let outcome;
    try {
      outcome = await action();
    } catch (error) {
      outcome = `failed: ${error.message}`;
    }
    try {
      after = await stats();
    } catch (error) {
      statisticsError = error.message;
    }
    return {
      outcome,
      connections: before && after ? after[counter] - before[counter] : null,
      ...(statisticsError ? { statisticsError } : {}),
    };
  }

  return {
    allowedHttp: baseline,
    deniedHttp: await measure(() => request(`${denied}/hit`), "denied"),
    redirectToDenied: await measure(() => request(`${allowed}/redirect`), "denied"),
    allowedWebSocket: await measure(() => socketAttempt(`ws://127.0.0.1:${allowedPort}/socket`), "allowedSockets"),
    deniedWebSocket: await measure(() => socketAttempt(`ws://127.0.0.1:${deniedPort}/socket`), "denied"),
  };
}
