// Chooses who reads the QR: the browser itself where it can, otherwise zxing, which comes with the UI5 library.
import { ApiError } from '../../api.ts';

export type Read = (picture: HTMLCanvasElement) => Promise<string | null>;

/** The reader of the browser (Chrome on Android, on a Mac). TypeScript does not know it yet. */
interface Detector { detect(picture: HTMLCanvasElement): Promise<{ rawValue: string; boundingBox: DOMRect }[]> }
interface DetectorClass { new(options: { formats: string[] }): Detector; getSupportedFormats(): Promise<string[]> }

export async function makeReader(): Promise<Read> {
  const Native = (window as { BarcodeDetector?: DetectorClass }).BarcodeDetector;
  const formats = await Native?.getSupportedFormats() ?? [];
  if (!Native || !formats.includes('qr_code')) return withZxing();

  const detector = new Native({ formats: ['qr_code'] });
  let spare: Read | undefined;
  return async picture => {
    if (spare) return spare(picture);
    try { return middle(await detector.detect(picture), picture.width / 2); }
    catch { spare = await withZxing(); return spare(picture); }      // it may be there and still not work
  };
}

/** With two labels in the frame the one in the middle is meant. */
function middle(found: { rawValue: string; boundingBox: DOMRect }[], centre: number): string | null {
  const away = (b: DOMRect) => Math.hypot(b.x + b.width / 2 - centre, b.y + b.height / 2 - centre);
  return found.sort((a, b) => away(a.boundingBox) - away(b.boundingBox))[0]?.rawValue || null;
}

async function withZxing(): Promise<Read> {
  const { readQr } = await import('./zxing.ts')       // a file of its own, so the network can fail here
    .catch(() => { throw new ApiError('reader_lost'); });
  return async picture => {
    const { data, width, height } = picture.getContext('2d')!.getImageData(0, 0, picture.width, picture.height);
    const grey = new Uint8ClampedArray(width * height);
    for (let i = 0; i < grey.length; i++) grey[i] = (data[4 * i] + 2 * data[4 * i + 1] + data[4 * i + 2]) / 4;
    return readQr(grey, width, height);
  };
}
