// What a plain reload shows is the newest version there is, as with shift: the server is asked each
// time, and what's kept here is for when it doesn't answer. Only a load ever changes the version.
//
// The one thing that waits is a game that the new version can't open. Then the version that knows it
// goes on, "current", with a word about the new one, "next", until they leave the game behind.
"use strict";

const others = ["manifest.webmanifest"];
/// The players' sheets, by the number that each has inside the page.
const sheets = ["trouble-brewing.pdf", "bad-moon-rising.pdf", "sects-and-violets.pdf"];
const kept = caches.open("grimoire");
/// How long there may be no answer at all, and how long until all of it is here, in ms. What comes
/// later is for the next time.
const first_ms = 3_000, whole_ms = 8_000;
/// One that's still coming by then never will. The browser asks for a page once at a time, and it
/// would be in the way of the next.
const stuck_ms = 60_000;
/// Some browsers have been known never to say what they keep.
const saved_ms = 1_500;

const later = (ms, what) => new Promise(done => setTimeout(done, ms, what));
/// Whoever answers for a network may say anything, and what's cut in half is no page either.
const is_ours = text => text.includes('<script id="app-wasm"') && /<\/html>\s*$/.test(text.slice(-100));
const page_of = text => new Response(text, { headers: { "content-type": "text/html; charset=utf-8" } });

async function text_of(name) {
  try { return await (await (await kept).match(name))?.text() ?? null; } catch { return null; }
}

/// If there's no room for it, it's had from the server the next time too.
async function keep(name, text) {
  try { await (await kept).put(name, page_of(text)); return true; } catch { return false; }
}
async function forget(name) { try { await (await kept).delete(name); } catch {} }

const answer_of = request => new Promise((done, fail) => {
  request.onsuccess = () => done(request.result); request.onerror = () => fail(request.error);
});
/// What `what` makes of the saves, or undefined if nobody says. See store.js.
function with_saves(what) {
  async function ask() {
    const asking = indexedDB.open("grimoire", 1);
    asking.onupgradeneeded = () => asking.result.createObjectStore("saves");
    const base = await answer_of(asking);
    try {
      const saves = base.transaction("saves").objectStore("saves");
      return await what(saves, (await answer_of(saves.getAllKeys(IDBKeyRange.bound(0, Infinity)))).at(-1) ?? 0);
    } finally { base.close(); }
  }
  return Promise.race([ask().catch(() => undefined), later(saved_ms)]);
}
/// The game this browser has: its bytes, or null if there's none or it was left behind.
const saved = () => with_saves(async (saves, number) =>
  !number || await answer_of(saves.get("left")) === number ? null : answer_of(saves.get(number)));

/// Whether that version can open that game. Each says in its head which saves it knows: where in a
/// save to look, and what's there. Those from before that don't, and have it in the program.
function opens(text, game) {
  if (!game) return true;
  const says = /<meta name="save-format" content="(\d+) ([0-9a-f]+)">/.exec(text.slice(0, 5_000));
  if (says) {
    const at = +says[1], there = game.subarray(at, at + says[2].length / 2);
    // One that ends before that has no game in it.
    return there.length * 2 < says[2].length || Array.from(there, b => b.toString(16).padStart(2, "0")).join("") === says[2];
  }
  const mark = /GUI[\dA-Z]/.exec(String.fromCharCode(...game.subarray(0, 4_000)))?.[0];
  const program = /<script id="app-wasm"[^>]*>([^<]*)</.exec(text)?.[1];
  return !mark || !program || atob(program).includes(mark);
}

/// Which to show, with a newer one at hand or not: `show`, and `offers` if another waits. What's
/// kept changes in `after`, that nobody waits for.
async function choose(newer) {
  const [current, next, game] = await Promise.all([text_of("current"), newer ? newer : text_of("next"), saved()]);
  if (!current && !next) throw new Error("nothing is kept");
  if (!next) return { show: current, async after() {} };
  if (!current || current === next || opens(next, game) || !opens(current, game)) {
    // With no word about the game, the one that knows it isn't thrown away.
    const sure = game !== undefined || !current;
    return { show: next, async after() {
      if (current === next || (sure ? await keep("current", next) : false)) await forget("next");
    } };
  }
  // With no game in what's saved, only people and wishes, the old one gives way by itself as soon as
  // it's open. So the new one has to be there by then.
  if (newer) await keep("next", newer);
  return { show: current, offers: true, async after() {} };
}

/// In the page of the version that goes on. It's the old one's page and may be any of them, so this
/// brings all it needs.
function offer() {
  // It was found, so with shift it can be looked for again at once: see site.js.
  try { sessionStorage.removeItem("grimoire back"); } catch {}
  const box = document.createElement("div"), words = document.createElement("p"), reader = document.getElementById("reader");
  box.id = "newer"; box.setAttribute("role", "region"); box.setAttribute("aria-label", "A newer version"); box.hidden = true;
  const look = document.createElement("style");
  look.textContent = `#newer { position: fixed; left: 50%; top: calc(env(safe-area-inset-top) + 64px); transform: translateX(-50%);
      box-sizing: border-box; width: min(94vw, 460px); padding: 14px 18px; border-radius: 14px; border: 1px solid #b08a3e;
      background: #241830; color: #f4e8cf; font: 16px/1.4 system-ui, sans-serif; text-align: center; }
    #newer[hidden] { display: none; }
    #newer p { margin: 0 0 10px; }
    #newer button { min-height: 44px; margin: 4px; padding: 0 16px; border: 1px solid #b08a3e; border-radius: 10px; background: #0d0a12;
      color: #f4e8cf; font: 600 16px system-ui, sans-serif; }
    #newer button:focus-visible { outline: 3px solid #fff; outline-offset: 3px; }`;
  const button = (label, what) => {
    const made = document.createElement("button");
    made.type = "button"; made.textContent = label; made.onclick = what; return made;
  };
  function ask(focus) {
    words.textContent = "There's a new version of Grimoire. It can't open the game kept here, so the game goes on in this one.";
    box.replaceChildren(words, button("Take the new one", sure));
    if (focus) box.querySelector("button").focus();
  }
  function sure() {
    words.textContent = "The game kept here would be lost.";
    box.replaceChildren(words, button("Keep the game", () => ask(true)), button("Lose it, and take the new one", take));
    box.querySelector("button").focus();
  }
  /// The game stays where it is until something is written over it: it's only said that it was left.
  function take() {
    const failed = e => { words.textContent = "That didn't work: " + (e?.message ?? "try again"); };
    const base = indexedDB.open("grimoire", 1);
    base.onerror = () => failed(base.error);
    base.onsuccess = () => {
      const change = base.result.transaction("saves", "readwrite"), saves = change.objectStore("saves");
      const keys = saves.getAllKeys(IDBKeyRange.bound(0, Infinity));
      keys.onsuccess = () => saves.put(keys.result.at(-1) ?? 0, "left");
      change.oncomplete = () => location.reload();
      change.onabort = () => failed(change.error);
    };
  }
  // Only on the first page, whatever is done afterwards.
  const look_there = () => {
    const is_first = [...reader.querySelectorAll("button")].some(b => b.textContent === "New game");
    if (box.hidden !== is_first) return;
    box.hidden = !is_first;
    if (is_first) ask(false);
  };
  // The keys pressed here aren't the app's.
  for (const what of ["keydown", "keyup"]) box.addEventListener(what, event => event.stopPropagation());
  document.body.append(look, box);
  new MutationObserver(look_there).observe(reader, { childList: true, subtree: true, characterData: true });
  look_there();
}

async function get_newest(cache, patience = stuck_ms) {
  const stop = new AbortController(), give_up = () => stop.abort();
  const first = setTimeout(give_up, patience), all = setTimeout(give_up, stuck_ms);
  const got = await fetch("./", { cache, signal: stop.signal }).finally(() => clearTimeout(first));
  if (!got.ok) throw new Error(got.status);
  const text = await got.text().finally(() => clearTimeout(all));
  if (!is_ours(text)) throw new Error("that isn't the page");
  return text;
}

/// `wait` is for what goes on after the page has its answer.
async function answer(request, wait) {
  const has_any = !!await kept.then(cache => cache.match("current")).catch(() => null);
  const newest = get_newest("no-cache", has_any ? first_ms : stuck_ms).then(choose);
  wait(newest.then(chosen => chosen.after()).catch(() => {}));
  const soon = await Promise.race([newest, ...(has_any ? [later(whole_ms)] : [])]).catch(() => null);
  const chosen = soon ?? await choose(null).catch(() => null);
  if (!chosen) return fetch(request);
  if (!soon) wait(chosen.after());
  return page_of(chosen.offers ? `${chosen.show}<script>(${offer})()</script>` : chosen.show);
}

/// What's beside the page is the server's too, while it answers.
async function beside(name, wait) {
  const got = await Promise.race([fetch(name, { cache: "no-cache" }).catch(() => null), later(first_ms)]);
  if (got?.ok) { const copy = got.clone(); wait(kept.then(cache => cache.put(name, copy)).catch(() => {})); return got; }
  return await (await kept).match(name) ?? got ?? fetch(name);
}

/// A link that somebody was sent, or copied. It's the server's while that answers, and else the one inside
/// the page that's kept: nothing more is, for it.
async function sheet(n, request) {
  const asked = fetch(request), got = await Promise.race([asked.catch(() => null), later(first_ms)]);
  // Whoever answers for a network may say anything.
  if (got?.ok && /pdf/.test(got.headers.get("content-type"))) return got;
  const inside = new RegExp(`<script id="sheet-${n}"[^>]*>([^<]*)<`).exec(await text_of("current"))?.[1];
  if (!inside) return asked;
  return new Response(Uint8Array.from(atob(inside), c => c.charCodeAt(0)), { headers: { "content-type": "application/pdf" } });
}

/// With a page kept already, whatever it is, there's nothing to wait for: this worker is in use at
/// once, and the next load is the newest.
async function begin() {
  await skipWaiting();
  if (await text_of("current")) return;
  await (await kept).put("current", page_of(await get_newest("default")));
  await Promise.all(others.map(async name => {
    const got = await fetch(name);
    if (got.ok) await (await kept).put(name, got);
  }));
}

oninstall = event => event.waitUntil(begin());
onactivate = event => event.waitUntil(clients.claim());
/// From a page that came round this worker, with shift: that one is the newest, so it's kept.
onmessage = event => {
  if (event.data === "came round") event.waitUntil(get_newest("no-cache").then(choose).then(chosen => chosen.after()).catch(() => {}));
};
/// Only the page itself and what's beside it. The rest is the browser's own business, and so is all of
/// download/: those are large, and an old one would be worse than none.
onfetch = event => {
  const { request } = event, { origin, pathname, hash } = new URL(request.url), at = origin + pathname;
  if (request.method !== "GET" || !at.startsWith(registration.scope)) return;
  const name = at.slice(registration.scope.length), wait = what => event.waitUntil(what);
  if (others.includes(name)) return event.respondWith(beside(name, wait));
  if (request.mode !== "navigate") return;
  if (sheets.includes(name)) return event.respondWith(sheet(sheets.indexOf(name), request));
  if (name !== "" && name !== "index.html") return;
  // The television's window is told of the game by the page that opened it, so it's of the same version.
  if (hash === "#tv") return event.respondWith(text_of("current").then(text => text ? page_of(text) : fetch(request)));
  event.respondWith(answer(request, wait));
};
