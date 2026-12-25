// Has the page ready with no network. A new version waits beside the one in use, as "next", until a
// page with no game going takes it: see site.js.
"use strict";

const hash = "4ab92d097086a060928749538741d5a292dc4e4f6f7ec21f08be8b632c468670";
const others = ["manifest.webmanifest"];
const kept = caches.open("grimoire");

/// The page this file came with. What's between here and the server may still have an older one.
async function get_page() {
  for (const cache of ["default", "reload"]) {
    const got = await fetch("./", { cache });
    if (!got.ok) continue;
    const bytes = await got.arrayBuffer();
    const digest = new Uint8Array(await crypto.subtle.digest("SHA-256", bytes));
    const is_it = Array.from(digest, byte => byte.toString(16).padStart(2, "0")).join("") === hash;
    if (is_it) return new Response(bytes, { headers: { "content-type": "text/html; charset=utf-8" } });
  }
  throw new Error("the page isn't there yet");
}

async function take() {
  const cache = await kept, page = await get_page();
  await Promise.all(others.map(async name => {
    const got = await fetch(name, { cache: "no-cache" });
    if (!got.ok) throw new Error(name);
    await cache.put(name, got);
  }));
  await cache.put(await cache.match("current") ? "next" : "current", page);
  await skipWaiting();
}

oninstall = event => event.waitUntil(take());
onactivate = event => event.waitUntil(clients.claim());
onfetch = event => {
  const { request } = event, { origin, pathname } = new URL(request.url), at = origin + pathname;
  if (request.method !== "GET" || !at.startsWith(registration.scope)) return;
  const name = at.slice(registration.scope.length);
  const is_page = request.mode === "navigate" && (name === "" || name === "index.html");
  if (!is_page && !others.includes(name)) return;
  event.respondWith(kept.then(cache => cache.match(is_page ? "current" : name)).then(got => got ?? fetch(request)));
};
