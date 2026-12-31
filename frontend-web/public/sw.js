const APP_SHELL_CACHE = "hedger-app-shell-v1";
const PRECACHE_URLS = ["/", "/index.html", "/manifest.webmanifest", "/icon.svg"];

// Only cache successful, non-redirected Hedger responses marked with our app
// header. An edge login page, redirect, or error page must never replace the
// offline shell or assets.
const hasAppHeader = (response) => response.headers?.get?.("X-Hedger-App") === "1";
const isCacheable = (response) => response.status === 200 && !response.redirected && hasAppHeader(response);
const isAppShell = (response) => isCacheable(response) && (response.headers.get("Content-Type") ?? "").toLowerCase().startsWith("text/html");

// Matches the backend's immutable hashed asset shape: /assets/<name>-<hash>.<ext>
// where the hash is exactly eight ASCII letters, digits, underscores, or
// hyphens, the extension is one alphanumeric segment, and .map is excluded.
const HASHED_ASSET = /^\/assets\/[^/]+-[A-Za-z0-9_-]{8}\.[A-Za-z0-9]+$/;
const isImmutableAsset = (pathname) => HASHED_ASSET.test(pathname) && !/\.map$/i.test(pathname);

const scheduleCacheWrite = (event, request, response) => {
  if (!isCacheable(response)) return;
  const copy = response.clone();
  const write = caches.open(APP_SHELL_CACHE).then((cache) => cache.put(request, copy));
  event.waitUntil(write);
};

// Precache is best effort: non-cacheable responses (such as an edge login page
// without X-Hedger-App) and network failures skip that entry instead of failing
// install or caching unmarked content.
const precache = async () => {
  const cache = await caches.open(APP_SHELL_CACHE);
  await Promise.all(PRECACHE_URLS.map(async (url) => {
    try {
      const response = await fetch(url);
      if (!isCacheable(response)) return;
      await cache.put(url, response.clone());
    } catch (_) {}
  }));
};

self.addEventListener("install", (event) => event.waitUntil(precache()));
self.addEventListener("activate", (event) => event.waitUntil(caches.keys().then((names) => Promise.all(names.filter((name) => name.startsWith("hedger-") && name !== APP_SHELL_CACHE).map((name) => caches.delete(name)))).then(() => self.clients.claim())));
self.addEventListener("message", (event) => { if (event.data?.type === "SKIP_WAITING") self.skipWaiting(); });
self.addEventListener("fetch", (event) => {
  if (event.request.method !== "GET") return;
  const url = new URL(event.request.url);
  if (url.origin !== self.location.origin || url.pathname === "/api" || url.pathname.startsWith("/api/") || url.pathname === "/hedger-config.js") return;
  if (event.request.mode === "navigate") {
    event.respondWith(fetch(event.request).then((response) => {
      if (isAppShell(response)) {
        const copy = response.clone();
        const write = caches.open(APP_SHELL_CACHE).then((cache) => cache.put("/index.html", copy));
        event.waitUntil(write);
      }
      return response;
    }).catch(() => caches.match("/index.html")));
    return;
  }
  if (isImmutableAsset(url.pathname)) {
    event.respondWith(caches.match(event.request).then((cached) => cached || fetch(event.request).then((response) => {
      scheduleCacheWrite(event, event.request, response);
      return response;
    })));
    return;
  }
  event.respondWith(fetch(event.request).then((response) => {
    scheduleCacheWrite(event, event.request, response);
    return response;
  }).catch(() => caches.match(event.request)));
});
