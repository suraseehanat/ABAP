// Opens the app without a network. It never touches /api: an old answer would look like the truth.
const COPY = 'ams-app';
const PATIENCE = 4000;

self.addEventListener('install', () => self.skipWaiting()); // this file has no data of its own, a new one can start at once
self.addEventListener('activate', e => e.waitUntil(self.clients.claim()));

self.addEventListener('fetch', e => {
  const { pathname, origin } = new URL(e.request.url);
  if (e.request.method !== 'GET' || origin !== location.origin || pathname.startsWith('/api/')) return;
  if (e.request.mode === 'navigate') e.respondWith(page(e.request));
  else if (pathname.startsWith('/assets/')) e.respondWith(file(e.request));
});

/** The page comes from the server, so a new version arrives by itself. The copy helps when there is no answer in four seconds. */
async function page(request) {
  try {
    return await fetch(request, { signal: AbortSignal.timeout(PATIENCE) });
  } catch {
    return (await caches.match('/')) ?? Response.error();
  }
}

/** A file under /assets/ has its version in its name and never changes. */
async function file(request) {
  const known = await caches.match(request);
  if (known) return known;
  const answer = await fetch(request);
  if (answer.ok) await (await caches.open(COPY)).put(request, answer.clone());
  return answer;
}
