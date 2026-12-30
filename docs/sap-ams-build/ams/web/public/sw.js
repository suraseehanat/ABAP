// Opens the app without a network, from the copy that web/offline/app.ts has made. It writes nothing itself, and it never
// touches /api: an old answer would look like the truth.
const PATIENCE = 4000;

self.addEventListener('install', () => self.skipWaiting()); // this file has no data of its own, a new one can start at once
self.addEventListener('activate', e => e.waitUntil(self.clients.claim()));

self.addEventListener('fetch', e => {
  const { pathname, origin } = new URL(e.request.url);
  if (e.request.method !== 'GET' || origin !== location.origin || pathname.startsWith('/api/')) return;
  if (e.request.mode === 'navigate') e.respondWith(page(e.request));
  else if (pathname.startsWith('/assets/')) e.respondWith(file(e.request));
});

/** The page comes from the server, so a new version arrives by itself. The copy helps when no answer comes in four seconds,
 *  and when the web server says that AMS behind it does not run (502). */
async function page(request) {
  const answer = await fetch(request, { signal: AbortSignal.timeout(PATIENCE) }).catch(() => Response.error());
  const good = answer.status > 0 && answer.status < 500;
  return good ? answer : await caches.match('/') ?? answer;
}

/** A file under /assets/ has its version in its name and never changes. */
const file = async request => await caches.match(request) ?? fetch(request);
