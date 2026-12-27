const { Request, URL } = globalThis;
const repositoryOrigin = "https://perspectives.domains";
const repositoryPath = /^\/(?:models_perspectives_domains|cw_perspectives_domains)(?:\/|$)/;

export function createOfflineFixtureFetch(fixtureOrigin, localFetch = globalThis.fetch) {
  const local = new URL(fixtureOrigin);
  if (local.protocol !== "http:" || local.hostname !== "127.0.0.1" || !local.port ||
      local.username || local.password || local.pathname !== "/" || local.search || local.hash) {
    throw new Error("The fixture server must be an explicit IPv4 loopback origin");
  }
  return async (input, init) => {
    const request = new Request(input, init);
    const original = new URL(request.url);
    if (!["GET", "HEAD"].includes(request.method) || original.origin !== repositoryOrigin ||
        original.username || original.password || !repositoryPath.test(original.pathname)) {
      throw new Error(`Offline fixture request denied: ${request.method} ${original.origin}${original.pathname}`);
    }
    const target = new URL(original.pathname + original.search, local);
    return localFetch(target.href, {
      method: request.method,
      mode: "cors",
      credentials: "omit",
      redirect: "error",
      cache: "no-store",
      signal: request.signal,
    });
  };
}
