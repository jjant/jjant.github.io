// Has the page ready with no network. A new version waits beside the one in use, as "next", until a
// page with no game going takes it: see site.js.
"use strict";

const hash = "7711edbb7eef6775da7f8ebc3db4a8ab24b3dff329b25efc8551707173088a78";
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
/// Only the page itself and what's beside it. The rest is the browser's own business, and so is all of
/// download/: those are large, and an old one would be worse than none.
onfetch = event => {
  const { request } = event, { origin, pathname } = new URL(request.url), at = origin + pathname;
  if (request.method !== "GET" || !at.startsWith(registration.scope)) return;
  const name = at.slice(registration.scope.length);
  const is_page = request.mode === "navigate" && (name === "" || name === "index.html");
  if (!is_page && !others.includes(name)) return;
  event.respondWith(kept.then(cache => cache.match(is_page ? "current" : name)).then(got => got ?? fetch(request)));
};
