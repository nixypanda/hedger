import "./main.css";
import { Elm } from "./Main.elm";

const CONFIG_KEY = "hedger-preferences-v1";
const readSaved = () => {
  try { return JSON.parse(localStorage.getItem(CONFIG_KEY) || "null"); }
  catch (_) { return null; }
};
const normalizeTheme = (value) => value === "dark" ? "dark" : "light";
const applyTheme = (mode) => {
  const normalized = normalizeTheme(mode);
  document.documentElement.dataset.theme = normalized;
  document.documentElement.style.colorScheme = normalized;
  document.querySelector('meta[name="theme-color"]')?.setAttribute("content", normalized === "dark" ? "#0f172a" : "#703ee8");
};

const saved = readSaved();
const initialMode = normalizeTheme(saved?.themeMode);
applyTheme(initialMode);
const isIos = /iphone|ipad|ipod/i.test(navigator.userAgent) || (navigator.platform === "MacIntel" && navigator.maxTouchPoints > 1);
const isStandalone = matchMedia("(display-mode: standalone)").matches || navigator.standalone === true;
const app = Elm.Main.init({ node: document.getElementById("app"), flags: { isIos, isStandalone, viewportWidth: innerWidth, viewportHeight: innerHeight, initialMode } });

app.ports.storeConfig.subscribe((preferences) => {
  try { localStorage.setItem(CONFIG_KEY, JSON.stringify(preferences)); } catch (_) {}
  applyTheme(preferences.themeMode);
});
if (saved) app.ports.configLoaded.send(saved);

let waitingWorker = null;
if (!import.meta.env.PROD && "serviceWorker" in navigator) {
  navigator.serviceWorker.getRegistrations().then((registrations) => registrations.forEach((registration) => registration.unregister()));
  if ("caches" in window) {
    caches.keys().then((keys) => keys.filter((key) => key.startsWith("hedger-")).forEach((key) => caches.delete(key)));
  }
}
app.ports.registerServiceWorker.subscribe(() => {
  if (!import.meta.env.PROD || !("serviceWorker" in navigator)) return;
  navigator.serviceWorker.register("/sw.js").then((registration) => {
    if (registration.waiting) { waitingWorker = registration.waiting; app.ports.swStatus.send("update-ready"); }
    registration.addEventListener("updatefound", () => {
      const worker = registration.installing;
      worker?.addEventListener("statechange", () => {
        if (worker.state === "installed" && navigator.serviceWorker.controller) { waitingWorker = worker; app.ports.swStatus.send("update-ready"); }
        else app.ports.swStatus.send(worker.state);
      });
    });
  });
});
navigator.serviceWorker?.addEventListener("controllerchange", () => { app.ports.swStatus.send("controllerchange"); location.reload(); });
app.ports.skipWaiting.subscribe(() => waitingWorker?.postMessage({ type: "SKIP_WAITING" }));

let deferredPrompt;
addEventListener("beforeinstallprompt", (event) => { event.preventDefault(); deferredPrompt = event; app.ports.promptInstallReady.send(null); });
app.ports.promptInstall.subscribe(() => { if (deferredPrompt) deferredPrompt.prompt().finally(() => { deferredPrompt = null; }); });

const RECONNECT_DELAY_MS = 5000;
let disconnectJournal = () => {};
const connectJournal = (ledgerId) => {
  let events = null;
  let reconnectTimer = null;
  let mayHaveMissedChanges = false;
  const refresh = (state) => app.ports.journalChanged.send({ ledgerId, state });
  const open = () => {
    let opened = false;
    events = new EventSource(`/api/v1/ledgers/${encodeURIComponent(ledgerId)}/events`);
    for (const eventType of ["revision", "state"]) {
      events.addEventListener(eventType, (event) => refresh(event.data));
    }
    events.addEventListener("open", () => {
      opened = true;
      if (!mayHaveMissedChanges) return;
      mayHaveMissedChanges = false;
      refresh("reconnected");
    });
    events.addEventListener("error", () => {
      const closed = events.readyState === EventSource.CLOSED;
      // The browser retries a dropped stream itself and sends Last-Event-ID, so the server replays
      // what was missed. It has no id to send if the stream never opened, and it gives up for good
      // on any response but 200; a new EventSource starts without the id too.
      if (closed || !opened) mayHaveMissedChanges = true;
      if (closed) reconnectTimer = setTimeout(open, RECONNECT_DELAY_MS);
    });
  };
  open();
  return () => { clearTimeout(reconnectTimer); events.close(); };
};
app.ports.setActiveLedger.subscribe((ledgerId) => {
  disconnectJournal();
  disconnectJournal = ledgerId ? connectJournal(ledgerId) : () => {};
});
