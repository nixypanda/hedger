import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import path from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";
import vm from "node:vm";

import {
  runtimeConfig,
  serviceWorkerEnabled,
  shouldRegisterServiceWorker,
} from "../src/runtime-config.js";
import {
  registerHedgerServiceWorker,
  wireServiceWorkerPorts,
} from "../src/service-worker.js";

const frontendRoot = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");

test("runtime config defaults to service worker enabled", () => {
  assert.equal(serviceWorkerEnabled(undefined), true);
  assert.equal(serviceWorkerEnabled({}), true);
  assert.equal(serviceWorkerEnabled({ serviceWorker: true }), true);
  assert.equal(serviceWorkerEnabled({ serviceWorker: false }), false);
  assert.equal(serviceWorkerEnabled(null), true);
});

test("runtime config reads the injected global and missing config is enabled", () => {
  assert.deepEqual(runtimeConfig({}), {});
  assert.deepEqual(runtimeConfig({ __HEDGER_CONFIG__: { serviceWorker: false } }), { serviceWorker: false });
});

test("service worker registration defaults enabled and is skipped when disabled", () => {
  assert.equal(
    shouldRegisterServiceWorker({ isProd: true, hasServiceWorker: true, config: {} }),
    true
  );
  assert.equal(
    shouldRegisterServiceWorker({ isProd: true, hasServiceWorker: true, config: { serviceWorker: true } }),
    true
  );
  assert.equal(
    shouldRegisterServiceWorker({ isProd: true, hasServiceWorker: true, config: { serviceWorker: false } }),
    false
  );
  assert.equal(
    shouldRegisterServiceWorker({ isProd: false, hasServiceWorker: true, config: {} }),
    false
  );
  assert.equal(
    shouldRegisterServiceWorker({ isProd: true, hasServiceWorker: false, config: {} }),
    false
  );
});

test("real index.html loads runtime config before the app module", async () => {
  const html = await readFile(path.join(frontendRoot, "index.html"), "utf8");
  const configIndex = html.indexOf('<script src="/hedger-config.js"></script>');
  const appIndex = html.indexOf('<script type="module" src="/src/main.js"></script>');
  assert.notEqual(configIndex, -1);
  assert.notEqual(appIndex, -1);
  assert.ok(configIndex < appIndex, "runtime config script must precede the app module");
});

const createEmitter = () => {
  const handlers = new Map();
  return {
    addEventListener: (type, handler) => {
      if (!handlers.has(type)) handlers.set(type, []);
      handlers.get(type).push(handler);
    },
    emit: (type, event = {}) => {
      for (const handler of handlers.get(type) ?? []) handler(event);
    },
  };
};

const mockNavigator = () => {
  const registerCalls = [];
  const registration = {
    waiting: null,
    installing: null,
    ...createEmitter(),
  };
  const serviceWorker = {
    controller: null,
    register: async (url) => {
      registerCalls.push(url);
      return registration;
    },
    ...createEmitter(),
  };
  return {
    registerCalls,
    registration,
    serviceWorker,
    navigatorObject: { serviceWorker },
  };
};

const createPort = () => {
  const handlers = [];
  const sent = [];
  return {
    sent,
    subscribe: (handler) => handlers.push(handler),
    send: (value) => sent.push(value),
    fire: async () => {
      for (const handler of handlers) await handler();
    },
  };
};

test("service worker registration defaults enabled in production", async () => {
  delete globalThis.__HEDGER_CONFIG__;
  const { registerCalls, navigatorObject } = mockNavigator();
  const result = await registerHedgerServiceWorker({ isProd: true, navigatorObject });
  assert.deepEqual(registerCalls, ["/sw.js"]);
  assert.notEqual(result, null);
});

test("disabled runtime config never calls register", async () => {
  const { registerCalls, navigatorObject } = mockNavigator();
  const result = await registerHedgerServiceWorker({
    isProd: true,
    navigatorObject,
    config: { serviceWorker: false },
  });
  assert.deepEqual(registerCalls, []);
  assert.equal(result, null);
});

test("non-production skip never calls register", async () => {
  const { registerCalls, navigatorObject } = mockNavigator();
  const result = await registerHedgerServiceWorker({
    isProd: false,
    navigatorObject,
    config: {},
  });
  assert.deepEqual(registerCalls, []);
  assert.equal(result, null);
});

test("service worker registration reports waiting state", async () => {
  const { registration, navigatorObject } = mockNavigator();
  const waiting = { id: "waiting" };
  registration.waiting = waiting;
  const waitingStatuses = [];
  const waitingWorkers = [];
  await registerHedgerServiceWorker({
    isProd: true,
    navigatorObject,
    config: {},
    onWaiting: (worker) => waitingWorkers.push(worker),
    onStatus: (status) => waitingStatuses.push(status),
  });
  assert.deepEqual(waitingWorkers, [waiting]);
  assert.deepEqual(waitingStatuses, ["update-ready"]);
});

test("service worker updatefound lifecycle reports installing and installed without controller", async () => {
  const { registration, navigatorObject } = mockNavigator();
  const worker = { state: "installing", ...createEmitter() };
  registration.installing = worker;
  const statuses = [];
  const waitingWorkers = [];
  await registerHedgerServiceWorker({
    isProd: true,
    navigatorObject,
    config: {},
    onWaiting: (value) => waitingWorkers.push(value),
    onStatus: (status) => statuses.push(status),
  });
  registration.emit("updatefound");
  worker.state = "installing";
  worker.emit("statechange");
  worker.state = "installed";
  worker.emit("statechange");
  assert.deepEqual(statuses, ["installing", "installed"]);
  assert.deepEqual(waitingWorkers, []);
});

test("service worker updatefound lifecycle reports update-ready when installed with controller", async () => {
  const { registration, navigatorObject } = mockNavigator();
  navigatorObject.serviceWorker.controller = { id: "controller" };
  const worker = { state: "installing", ...createEmitter() };
  registration.installing = worker;
  const statuses = [];
  const waitingWorkers = [];
  await registerHedgerServiceWorker({
    isProd: true,
    navigatorObject,
    config: {},
    onWaiting: (value) => waitingWorkers.push(value),
    onStatus: (status) => statuses.push(status),
  });
  registration.emit("updatefound");
  worker.state = "installing";
  worker.emit("statechange");
  worker.state = "installed";
  worker.emit("statechange");
  assert.deepEqual(statuses, ["installing", "update-ready"]);
  assert.deepEqual(waitingWorkers, [worker]);
});

test("wired registration port skips disabled config", async () => {
  const registerPort = createPort();
  const statusPort = createPort();
  const { registerCalls, navigatorObject } = mockNavigator();
  wireServiceWorkerPorts({
    registerServiceWorkerPort: registerPort,
    swStatusPort: statusPort,
    navigatorObject,
    isProd: true,
    config: { serviceWorker: false },
  });
  await registerPort.fire();
  assert.deepEqual(registerCalls, []);
  assert.deepEqual(statusPort.sent, []);
});

test("wired registration port registers with missing config in production", async () => {
  delete globalThis.__HEDGER_CONFIG__;
  const registerPort = createPort();
  const statusPort = createPort();
  const { registerCalls, registration, navigatorObject } = mockNavigator();
  const waiting = { id: "waiting" };
  registration.waiting = waiting;
  const waitingWorkers = [];
  wireServiceWorkerPorts({
    registerServiceWorkerPort: registerPort,
    swStatusPort: statusPort,
    navigatorObject,
    isProd: true,
    onWaiting: (worker) => waitingWorkers.push(worker),
  });
  await registerPort.fire();
  assert.deepEqual(registerCalls, ["/sw.js"]);
  assert.deepEqual(waitingWorkers, [waiting]);
  assert.deepEqual(statusPort.sent, ["update-ready"]);
});

test("wired registration port skips non-production builds and handles controllerchange", async () => {
  const registerPort = createPort();
  const statusPort = createPort();
  const { registerCalls, navigatorObject, serviceWorker } = mockNavigator();
  let reloaded = 0;
  wireServiceWorkerPorts({
    registerServiceWorkerPort: registerPort,
    swStatusPort: statusPort,
    navigatorObject,
    isProd: false,
    config: {},
    onReload: () => { reloaded += 1; },
  });
  await registerPort.fire();
  assert.deepEqual(registerCalls, []);
  assert.deepEqual(statusPort.sent, []);
  serviceWorker.emit("controllerchange");
  assert.deepEqual(statusPort.sent, ["controllerchange"]);
  assert.equal(reloaded, 1);
});

test("public fallback runtime config declares the default enabled flag", async () => {
  const source = await readFile(path.join(frontendRoot, "public", "hedger-config.js"), "utf8");
  const sandbox = { window: {} };
  vm.runInNewContext(source, sandbox, { filename: "hedger-config.js" });
  assert.equal(sandbox.window.__HEDGER_CONFIG__.serviceWorker, true);
});
