import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import path from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";
import vm from "node:vm";

const frontendRoot = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const origin = "https://hedger.test";

const readWorker = (name) => readFile(path.join(frontendRoot, "public", name), "utf8");

const headersFor = (entries) => {
  const values = new Map(Object.entries(entries).map(([name, value]) => [name.toLowerCase(), String(value)]));
  return {
    get: (name) => values.get(name.toLowerCase()) ?? null,
  };
};

const makeResponse = ({
  status = 200,
  ok = status >= 200 && status < 300,
  redirected = false,
  headers = {},
  body = "",
} = {}) => {
  const rawHeaders = { ...headers };
  return {
    status,
    ok,
    redirected,
    headers: headersFor(rawHeaders),
    body,
    clone() {
      return makeResponse({ status, ok, redirected, headers: rawHeaders, body });
    },
  };
};

const cacheKey = (request) => {
  if (typeof request === "string") return request;
  const url = new URL(request.url);
  return `${url.pathname}${url.search}`;
};

const createCaches = ({ deferPuts = false } = {}) => {
  const stores = new Map();
  const deleted = [];
  const pendingPuts = [];
  const store = (name) => {
    if (!stores.has(name)) stores.set(name, new Map());
    return stores.get(name);
  };
  return {
    deleted,
    stores,
    pendingPuts,
    keys: async () => [...stores.keys()],
    delete: async (name) => {
      deleted.push(name);
      return stores.delete(name);
    },
    open: async (name) => {
      const entries = store(name);
      return {
        put: (request, response) =>
          deferPuts
            ? new Promise((resolve) => {
                pendingPuts.push({
                  request: cacheKey(request),
                  response,
                  complete: () => {
                    entries.set(cacheKey(request), response);
                    resolve();
                  },
                });
              })
            : Promise.resolve().then(() => {
                entries.set(cacheKey(request), response);
              }),
        addAll: async (urls) => {
          for (const url of urls) {
            entries.set(cacheKey(url), makeResponse({ headers: { "X-Hedger-App": "1", "Content-Type": "text/html" } }));
          }
        },
        match: async (request) => entries.get(cacheKey(request)),
      };
    },
    match: async (request) => {
      for (const entries of stores.values()) {
        const found = entries.get(cacheKey(request));
        if (found) return found;
      }
      return undefined;
    },
  };
};

const loadWorker = async (name, { caches, fetchImpl } = {}) => {
  const source = await readWorker(name);
  const listeners = new Map();
  const calls = { skipWaiting: 0, claim: 0, unregister: 0 };
  const self = {
    location: { origin },
    addEventListener: (type, handler) => {
      if (!listeners.has(type)) listeners.set(type, []);
      listeners.get(type).push(handler);
    },
    skipWaiting: async () => {
      calls.skipWaiting += 1;
    },
    clients: {
      claim: async () => {
        calls.claim += 1;
      },
    },
    registration: {
      unregister: async () => {
        calls.unregister += 1;
        return true;
      },
    },
  };
  const sandbox = {
    self,
    caches,
    fetch: fetchImpl ?? (async () => { throw new Error("unexpected fetch"); }),
    URL,
    console,
  };
  vm.runInNewContext(source, sandbox, { filename: name });
  return { calls, listeners };
};

const dispatch = async (listeners, type, event) => {
  for (const handler of listeners.get(type) ?? []) handler(event);
};

const waitUntilEvent = () => ({
  promises: [],
  waitUntil(promise) {
    this.promises.push(promise);
  },
});

const fetchEvent = (request) => ({
  request,
  responsePromise: undefined,
  waitUntilPromises: [],
  respondWith(promise) {
    this.responsePromise = promise;
  },
  waitUntil(promise) {
    this.waitUntilPromises.push(promise);
  },
});

const browserRequest = (pathname, { mode = "cors", method = "GET", url } = {}) => ({
  url: url ?? `${origin}${pathname}`,
  mode,
  method,
});

const flush = () => new Promise((resolve) => setImmediate(resolve));

const markedResponse = ({ body = "response", type = "text/plain", status = 200, redirected = false } = {}) =>
  makeResponse({
    status,
    redirected,
    headers: { "X-Hedger-App": "1", "Content-Type": type },
    body,
  });

const requestPath = (input) => {
  if (typeof input === "string") return input;
  return new URL(input.url).pathname;
};

test("cleanup worker deletes only hedger-* caches, claims clients, and unregisters", async () => {
  const caches = createCaches();
  await caches.open("hedger-app-shell-v1");
  await caches.open("hedger-old-shell");
  await caches.open("other-cache");
  const worker = await loadWorker("sw-cleanup.js", { caches });

  const install = waitUntilEvent();
  await dispatch(worker.listeners, "install", install);
  await Promise.all(install.promises);
  assert.equal(worker.calls.skipWaiting, 1);

  const activate = waitUntilEvent();
  await dispatch(worker.listeners, "activate", activate);
  await Promise.all(activate.promises);

  assert.deepEqual(await caches.keys(), ["other-cache"]);
  assert.deepEqual([...caches.deleted].sort(), ["hedger-app-shell-v1", "hedger-old-shell"]);
  assert.equal(worker.calls.claim, 1);
  assert.equal(worker.calls.unregister, 1);
});

test("normal worker install precaches only marked 200 responses and skips unmarked login HTML", async () => {
  const caches = createCaches();
  const responses = {
    "/": markedResponse({ body: "shell", type: "text/html" }),
    "/index.html": makeResponse({
      headers: { "Content-Type": "text/html" },
      body: "edge-login",
    }),
    "/manifest.webmanifest": markedResponse({ body: "manifest", type: "application/manifest+json" }),
    "/icon.svg": makeResponse({
      status: 403,
      headers: { "X-Hedger-App": "1", "Content-Type": "text/plain" },
      body: "edge-forbidden",
    }),
  };
  const fetchCalls = [];
  const worker = await loadWorker("sw.js", {
    caches,
    fetchImpl: async (input) => {
      const url = requestPath(input);
      fetchCalls.push(url);
      if (url === "/icon.svg") throw new Error("network failure");
      return responses[url];
    },
  });

  const install = waitUntilEvent();
  await dispatch(worker.listeners, "install", install);
  await Promise.all(install.promises);

  assert.deepEqual([...fetchCalls].sort(), ["/", "/icon.svg", "/index.html", "/manifest.webmanifest"]);
  const entries = caches.stores.get("hedger-app-shell-v1");
  assert.equal(entries.get("/")?.body, "shell");
  assert.equal(entries.get("/manifest.webmanifest")?.body, "manifest");
  assert.equal(entries.get("/index.html"), undefined);
  assert.equal(entries.get("/icon.svg"), undefined);
});

test("normal worker activate keeps the current cache, deletes old hedger caches, and claims clients", async () => {
  const caches = createCaches();
  await caches.open("hedger-app-shell-v1");
  await caches.open("hedger-old-shell");
  await caches.open("other-cache");
  const worker = await loadWorker("sw.js", { caches });

  const activate = waitUntilEvent();
  await dispatch(worker.listeners, "activate", activate);
  await Promise.all(activate.promises);

  assert.deepEqual((await caches.keys()).sort(), ["hedger-app-shell-v1", "other-cache"]);
  assert.deepEqual([...caches.deleted].sort(), ["hedger-old-shell"]);
  assert.equal(worker.calls.claim, 1);
});

test("normal worker SKIP_WAITING message calls skipWaiting", async () => {
  const caches = createCaches();
  const worker = await loadWorker("sw.js", { caches });
  await dispatch(worker.listeners, "message", { data: { type: "SKIP_WAITING" } });
  assert.equal(worker.calls.skipWaiting, 1);
  await dispatch(worker.listeners, "message", { data: { type: "OTHER" } });
  assert.equal(worker.calls.skipWaiting, 1);
});

test("normal worker ignores API, runtime config, non-GET, and cross-origin requests", async () => {
  const caches = createCaches();
  let fetchCalls = 0;
  const worker = await loadWorker("sw.js", {
    caches,
    fetchImpl: async () => {
      fetchCalls += 1;
      return markedResponse();
    },
  });

  for (const pathname of ["/api", "/api/v1/health/live", "/hedger-config.js"]) {
    const event = fetchEvent(browserRequest(pathname));
    await dispatch(worker.listeners, "fetch", event);
    assert.equal(event.responsePromise, undefined, `GET ${pathname} should be ignored`);
  }
  for (const pathname of ["/api", "/api/v1/health/live", "/hedger-config.js"]) {
    const event = fetchEvent(browserRequest(pathname, { method: "POST" }));
    await dispatch(worker.listeners, "fetch", event);
    assert.equal(event.responsePromise, undefined, `POST ${pathname} should be ignored`);
  }
  const crossOrigin = fetchEvent(browserRequest("/manifest.webmanifest", { url: "https://other.test/manifest.webmanifest" }));
  await dispatch(worker.listeners, "fetch", crossOrigin);
  assert.equal(crossOrigin.responsePromise, undefined);
  assert.equal(fetchCalls, 0);
});

test("normal worker treats /apifoo as a normal same-origin request", async () => {
  const caches = createCaches();
  const response = markedResponse({ body: "not-api", type: "text/html" });
  let fetchCalls = 0;
  const worker = await loadWorker("sw.js", {
    caches,
    fetchImpl: async () => {
      fetchCalls += 1;
      return response;
    },
  });

  for (const pathname of ["/apifoo", "/API"]) {
    const event = fetchEvent(browserRequest(pathname));
    await dispatch(worker.listeners, "fetch", event);
    assert.notEqual(event.responsePromise, undefined, `${pathname} is not the /api prefix`);
    assert.equal(await event.responsePromise, response);
  }
  assert.equal(fetchCalls, 2);
});

test("normal worker caches a valid navigation shell with a tracked deferred write", async () => {
  const caches = createCaches();
  const shell = markedResponse({ body: "shell", type: "text/html; charset=utf-8" });
  const worker = await loadWorker("sw.js", {
    caches,
    fetchImpl: async () => shell,
  });

  const event = fetchEvent(browserRequest("/transactions", { mode: "navigate" }));
  await dispatch(worker.listeners, "fetch", event);
  assert.equal(await event.responsePromise, shell);
  assert.equal(event.waitUntilPromises.length, 1);
  await Promise.all(event.waitUntilPromises);
  assert.equal(caches.stores.get("hedger-app-shell-v1")?.get("/index.html")?.body, "shell");
});

test("normal worker keeps navigation waitUntil pending until cache.put resolves", async () => {
  const caches = createCaches({ deferPuts: true });
  const shell = markedResponse({ body: "deferred-shell", type: "text/html" });
  const worker = await loadWorker("sw.js", {
    caches,
    fetchImpl: async () => shell,
  });

  const event = fetchEvent(browserRequest("/transactions", { mode: "navigate" }));
  await dispatch(worker.listeners, "fetch", event);
  assert.equal(await event.responsePromise, shell);
  assert.equal(event.waitUntilPromises.length, 1);
  const waitPromise = event.waitUntilPromises[0];
  let settled = false;
  waitPromise.then(() => {
    settled = true;
  });
  await flush();
  assert.equal(caches.pendingPuts.length, 1);
  assert.equal(settled, false);
  assert.equal(caches.stores.get("hedger-app-shell-v1")?.get("/index.html"), undefined);
  caches.pendingPuts[0].complete();
  await waitPromise;
  await flush();
  assert.equal(settled, true);
  assert.equal(caches.stores.get("hedger-app-shell-v1")?.get("/index.html")?.body, "deferred-shell");
});

test("normal worker keeps asset waitUntil pending until cache.put resolves", async () => {
  const caches = createCaches({ deferPuts: true });
  const asset = markedResponse({ body: "deferred-asset", type: "text/javascript" });
  const worker = await loadWorker("sw.js", {
    caches,
    fetchImpl: async () => asset,
  });

  const event = fetchEvent(browserRequest("/assets/index-oAQmsrTD.js"));
  await dispatch(worker.listeners, "fetch", event);
  assert.equal(await event.responsePromise, asset);
  assert.equal(event.waitUntilPromises.length, 1);
  const waitPromise = event.waitUntilPromises[0];
  let settled = false;
  waitPromise.then(() => {
    settled = true;
  });
  await flush();
  assert.equal(caches.pendingPuts.length, 1);
  assert.equal(settled, false);
  assert.equal(caches.stores.get("hedger-app-shell-v1")?.get("/assets/index-oAQmsrTD.js"), undefined);
  caches.pendingPuts[0].complete();
  await waitPromise;
  await flush();
  assert.equal(settled, true);
  assert.equal(caches.stores.get("hedger-app-shell-v1")?.get("/assets/index-oAQmsrTD.js")?.body, "deferred-asset");
});

test("normal worker does not cache edge login HTML without X-Hedger-App", async () => {
  const caches = createCaches();
  const loginHtml = makeResponse({
    headers: { "Content-Type": "text/html; charset=utf-8" },
    body: "login",
  });
  const worker = await loadWorker("sw.js", {
    caches,
    fetchImpl: async () => loginHtml,
  });

  const event = fetchEvent(browserRequest("/transactions", { mode: "navigate" }));
  await dispatch(worker.listeners, "fetch", event);
  assert.equal(await event.responsePromise, loginHtml);
  await flush();
  assert.equal(event.waitUntilPromises.length, 0);
  assert.equal(caches.stores.get("hedger-app-shell-v1")?.get("/index.html"), undefined);
});

test("normal worker does not cache redirected, error, non-200, or non-HTML shell responses", async () => {
  for (const response of [
    markedResponse({ redirected: true, type: "text/html", body: "redirected" }),
    markedResponse({ status: 500, type: "text/html", body: "error" }),
    markedResponse({ status: 204, type: "text/html", body: "" }),
    markedResponse({ status: 201, type: "text/html", body: "created" }),
    markedResponse({ type: "application/json", body: "{}" }),
  ]) {
    const caches = createCaches();
    const worker = await loadWorker("sw.js", {
      caches,
      fetchImpl: async () => response,
    });
    const event = fetchEvent(browserRequest("/transactions", { mode: "navigate" }));
    await dispatch(worker.listeners, "fetch", event);
    assert.equal(await event.responsePromise, response);
    await flush();
    assert.equal(caches.stores.get("hedger-app-shell-v1")?.get("/index.html"), undefined);
    assert.equal(event.waitUntilPromises.length, 0);
  }
});

test("normal worker falls back to the cached shell when navigation is offline", async () => {
  const caches = createCaches();
  const shell = markedResponse({ body: "offline-shell", type: "text/html" });
  let online = true;
  const worker = await loadWorker("sw.js", {
    caches,
    fetchImpl: async () => {
      if (!online) throw new Error("offline");
      return shell;
    },
  });

  const onlineEvent = fetchEvent(browserRequest("/", { mode: "navigate" }));
  await dispatch(worker.listeners, "fetch", onlineEvent);
  await onlineEvent.responsePromise;
  await Promise.all(onlineEvent.waitUntilPromises);

  online = false;
  const offlineEvent = fetchEvent(browserRequest("/net-worth", { mode: "navigate" }));
  await dispatch(worker.listeners, "fetch", offlineEvent);
  const cached = await offlineEvent.responsePromise;
  assert.equal(cached.body, "offline-shell");
});

test("normal worker uses cache-first only for immutable hashed assets", async () => {
  const caches = createCaches();
  let fetchCalls = 0;
  const validAsset = markedResponse({ body: "asset", type: "text/javascript" });
  const edgeAsset = makeResponse({ headers: { "Content-Type": "text/html" }, body: "login" });
  const worker = await loadWorker("sw.js", {
    caches,
    fetchImpl: async () => {
      fetchCalls += 1;
      return fetchCalls === 1 ? validAsset : edgeAsset;
    },
  });

  const cachedEvent = fetchEvent(browserRequest("/assets/index-oAQmsrTD.js"));
  await dispatch(worker.listeners, "fetch", cachedEvent);
  assert.equal(await cachedEvent.responsePromise, validAsset);
  assert.equal(cachedEvent.waitUntilPromises.length, 1);
  await Promise.all(cachedEvent.waitUntilPromises);
  assert.equal(caches.stores.get("hedger-app-shell-v1")?.get("/assets/index-oAQmsrTD.js")?.body, "asset");

  const repeatedEvent = fetchEvent(browserRequest("/assets/index-oAQmsrTD.js"));
  await dispatch(worker.listeners, "fetch", repeatedEvent);
  const repeated = await repeatedEvent.responsePromise;
  assert.equal(repeated.body, "asset");
  assert.equal(fetchCalls, 1);

  for (const pathname of [
    "/assets/plain-file.js",
    "/assets/file-a.css",
    "/assets/logo.svg",
    "/assets/index-oAQmsrTD.js.map",
    "/assets/index-oAQmsrTD.map",
    "/assets/application-configuration.css",
  ]) {
    const event = fetchEvent(browserRequest(pathname));
    await dispatch(worker.listeners, "fetch", event);
    assert.equal(await event.responsePromise, edgeAsset);
    await flush();
    assert.equal(event.waitUntilPromises.length, 0);
    assert.equal(caches.stores.get("hedger-app-shell-v1")?.get(pathname), undefined);
  }
});

test("normal worker cache-first accepts an 8-char hash containing a hyphen", async () => {
  const caches = createCaches();
  const validAsset = markedResponse({ body: "dash-asset", type: "text/javascript" });
  let fetchCalls = 0;
  const worker = await loadWorker("sw.js", {
    caches,
    fetchImpl: async () => {
      fetchCalls += 1;
      return validAsset;
    },
  });

  const first = fetchEvent(browserRequest("/assets/index-ab-cdefg.js"));
  await dispatch(worker.listeners, "fetch", first);
  assert.equal(await first.responsePromise, validAsset);
  await Promise.all(first.waitUntilPromises);
  assert.equal(caches.stores.get("hedger-app-shell-v1")?.get("/assets/index-ab-cdefg.js")?.body, "dash-asset");

  const second = fetchEvent(browserRequest("/assets/index-ab-cdefg.js"));
  await dispatch(worker.listeners, "fetch", second);
  assert.equal((await second.responsePromise).body, "dash-asset");
  assert.equal(fetchCalls, 1);
});

test("normal worker refreshes cacheable non-immutable responses network-first and falls back offline", async () => {
  const caches = createCaches();
  const first = markedResponse({ body: "manifest-v1", type: "application/manifest+json" });
  const second = markedResponse({ body: "manifest-v2", type: "application/manifest+json" });
  let current = first;
  let offline = false;
  const worker = await loadWorker("sw.js", {
    caches,
    fetchImpl: async () => {
      if (offline) throw new Error("offline");
      return current;
    },
  });

  const firstEvent = fetchEvent(browserRequest("/manifest.webmanifest"));
  await dispatch(worker.listeners, "fetch", firstEvent);
  assert.equal(await firstEvent.responsePromise, first);
  await Promise.all(firstEvent.waitUntilPromises);

  current = second;
  const secondEvent = fetchEvent(browserRequest("/manifest.webmanifest"));
  await dispatch(worker.listeners, "fetch", secondEvent);
  assert.equal(await secondEvent.responsePromise, second);
  await Promise.all(secondEvent.waitUntilPromises);
  assert.equal(caches.stores.get("hedger-app-shell-v1")?.get("/manifest.webmanifest")?.body, "manifest-v2");

  offline = true;
  const offlineEvent = fetchEvent(browserRequest("/manifest.webmanifest"));
  await dispatch(worker.listeners, "fetch", offlineEvent);
  const cached = await offlineEvent.responsePromise;
  assert.equal(cached.body, "manifest-v2");
});

test("normal worker requires status 200 and the app header before caching non-immutable responses", async () => {
  for (const response of [
    markedResponse({ status: 204, body: "" }),
    markedResponse({ status: 500, body: "error" }),
    markedResponse({ redirected: true, body: "redirect" }),
    makeResponse({ headers: { "Content-Type": "text/html" }, body: "login" }),
  ]) {
    const caches = createCaches();
    const worker = await loadWorker("sw.js", {
      caches,
      fetchImpl: async () => response,
    });
    const event = fetchEvent(browserRequest("/icon.svg"));
    await dispatch(worker.listeners, "fetch", event);
    assert.equal(await event.responsePromise, response);
    await flush();
    assert.equal(event.waitUntilPromises.length, 0);
    assert.equal(caches.stores.get("hedger-app-shell-v1")?.get("/icon.svg"), undefined);
  }
});
