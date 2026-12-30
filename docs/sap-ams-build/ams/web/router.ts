// The address bar decides which page is shown. Links work, the back button works, a page can be bookmarked.
import { useEffect, useState } from 'react';

export function go(path: string, replace = false) {
  if (replace) history.replaceState(null, '', path); else history.pushState(null, '', path);
  window.dispatchEvent(new PopStateEvent('popstate'));
  window.scrollTo(0, 0);
}
export function usePath() {
  const [url, setUrl] = useState(location.pathname + location.search);
  useEffect(() => {
    const read = () => setUrl(location.pathname + location.search);
    addEventListener('popstate', read);
    return () => removeEventListener('popstate', read);
  }, []);
  return url;
}
export function match(pattern: string, path: string): Record<string, string> | null {
  const m = new RegExp('^' + pattern.replace(/:(\w+)/g, '(?<$1>[^/]+)') + '$').exec(path);
  return m ? Object.fromEntries(Object.entries(m.groups ?? {}).map(([k, v]) => [k, decodeURIComponent(v!)])) : null;
}
