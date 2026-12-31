import { shouldRegisterServiceWorker } from "./runtime-config.js";

export const registerHedgerServiceWorker = ({
  isProd,
  navigatorObject = globalThis.navigator,
  config,
  onWaiting = () => {},
  onStatus = () => {},
}) => {
  if (!shouldRegisterServiceWorker({
    isProd,
    hasServiceWorker: Boolean(navigatorObject) && "serviceWorker" in navigatorObject,
    config,
  })) {
    return null;
  }
  return navigatorObject.serviceWorker.register("/sw.js").then((registration) => {
    if (registration.waiting) {
      onWaiting(registration.waiting);
      onStatus("update-ready");
    }
    registration.addEventListener?.("updatefound", () => {
      const worker = registration.installing;
      worker?.addEventListener("statechange", () => {
        if (worker.state === "installed" && navigatorObject.serviceWorker.controller) {
          onWaiting(worker);
          onStatus("update-ready");
        } else {
          onStatus(worker.state);
        }
      });
    });
    return registration;
  });
};

export const wireServiceWorkerPorts = ({
  registerServiceWorkerPort,
  swStatusPort,
  navigatorObject = globalThis.navigator,
  isProd,
  config,
  onWaiting = () => {},
  onReload = () => {},
}) => {
  registerServiceWorkerPort.subscribe(() =>
    registerHedgerServiceWorker({
      isProd,
      navigatorObject,
      config,
      onWaiting,
      onStatus: (status) => swStatusPort.send(status),
    })
  );
  navigatorObject?.serviceWorker?.addEventListener?.("controllerchange", () => {
    swStatusPort.send("controllerchange");
    onReload();
  });
};
