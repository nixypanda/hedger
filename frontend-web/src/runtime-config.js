export const runtimeConfig = (global = globalThis) => global.__HEDGER_CONFIG__ ?? {};

export const serviceWorkerEnabled = (config = runtimeConfig()) => config?.serviceWorker !== false;

export const shouldRegisterServiceWorker = ({
  isProd,
  hasServiceWorker,
  config = runtimeConfig(),
}) => Boolean(isProd && hasServiceWorker && serviceWorkerEnabled(config));
