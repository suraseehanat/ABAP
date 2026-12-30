import { useEffect } from 'react';

/** Loads again every two seconds as long as something is running on the server. */
export function usePoll(running: boolean | undefined, again: () => void) {
  useEffect(() => {
    if (!running) return;
    const timer = setInterval(again, 2000);
    return () => clearInterval(timer);
  }, [running, again]);
}
