// one rule for a tag number, used by the phone and by the server
const TAG = /^TC-[A-Z]{2}-\d{4}$/;

/** Text from the QR code or from the keyboard -> tag number, or null when it is not one of ours. */
export function tagFromScan(text: string): string | null {
  const last = text.trim().split(/[?#]/)[0].split('/').pop() ?? '';
  const tag = last.trim().toUpperCase();
  return TAG.test(tag) ? tag : null;
}
