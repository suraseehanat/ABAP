// Reads a QR without the help of the browser. Loaded only when it is needed, because it is big.
import {
  BinaryBitmap, DecodeHintType, GlobalHistogramBinarizer, HybridBinarizer, QRCodeReader, RGBLuminanceSource,
} from '@zxing/library';

type Grey = Uint8ClampedArray;                        // one byte per pixel, 0 = black
const reader = new QRCodeReader();
const hints = new Map([[DecodeHintType.TRY_HARDER, true]]);

const attempt = (Way: typeof GlobalHistogramBinarizer, grey: Grey, width: number, height: number): string | null => {
  try { return reader.decode(new BinaryBitmap(new Way(new RGBLuminanceSource(grey, width, height))), hints).getText(); }
  catch { return null; }                              // "nothing found" is an exception in zxing, but not for us
};

/** The text of the QR in a picture, or null. Two ways, because no single one reads both a dirty and a dark label. */
export function readQr(grey: Grey, width: number, height: number): string | null {
  // every spot compared with its neighbours: shadows, dirt, small labels
  return attempt(HybridBinarizer, grey, width, height)
    // the picture made calm and clear, then one limit for all of it: dark corners, grain
    ?? attempt(GlobalHistogramBinarizer, clear(calm(grey, width, height)), width >> 1, height >> 1);
}

/** Four pixels become one. The grain of a dark picture disappears, the squares of the QR stay. */
function calm(grey: Grey, width: number, height: number): Grey {
  const w = width >> 1, h = height >> 1, out = new Uint8ClampedArray(w * h);
  for (let y = 0; y < h; y++) for (let x = 0; x < w; x++) {
    const p = 2 * (y * width + x);
    out[y * w + x] = (grey[p] + grey[p + 1] + grey[p + width] + grey[p + width + 1]) / 4;
  }
  return out;
}

/** Spreads the greys from black to white. The brightest 6 % are cut off, or one lamp would keep the label dark. */
function clear(grey: Grey): Grey {
  const count = new Uint32Array(256);
  for (const v of grey) count[v]++;
  let low = 0, high = 255;
  for (let n = count[low]; n < grey.length * 0.02; n += count[++low]);
  for (let n = count[high]; n < grey.length * 0.06; n += count[--high]);
  const stretch = 255 / Math.max(1, high - low);
  return grey.map(v => (v - low) * stretch);
}
