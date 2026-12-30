const QUIET = 2000;

/** Says whether a label is news. The camera sees the same label ten times a second, the user wants to hear it once. */
export function once() {
  let last = '', seen = 0;
  /** text was read at this moment (in ms). silent: nobody is listening now, so a new label stays new. */
  return (text: string, at: number, silent = false): boolean => {
    const same = text === last && at - seen <= QUIET;
    if (same) seen = at;
    if (same || silent) return false;
    last = text; seen = at;
    return true;
  };
}
