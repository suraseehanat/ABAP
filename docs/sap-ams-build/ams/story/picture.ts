// Pictures for the story, drawn by the program: a machine with its label and the plate
// of its maker. No camera, no photos of real places, and yet the QR on them can be read.
import { crc32, deflateSync } from 'node:zlib';
import QRCode from 'qrcode';
import { linkOf } from '../server/labels.ts';

const WIDTH = 640, HEIGHT = 480;
const COLOURS = ['#d5dadd', '#a9b4ba', '#5b738b', '#354a5f', '#ffffff', '#1d2d3e', '#c5ced6'];
const [WALL, FLOOR, BODY, EDGE, WHITE, BLACK, METAL] = COLOURS.keys();

/** Letters of 5 x 7 points, five columns each, the lowest bit on top. */
const LETTERS: Record<string, string> = {
  '-': '0808080808', '.': '0060600000', '/': '2010080402', 0: '3e5149453e', 1: '00427f4000', 2: '4261514946', 3: '2141454b31',
  4: '1814127f10', 5: '2745454539', 6: '3c4a494930', 7: '0171090503', 8: '3649494936', 9: '064949291e', A: '7e1111117e',
  B: '7f49494936', C: '3e41414122', D: '7f4141221c', E: '7f49494941', F: '7f09090901', G: '3e4149497a', H: '7f0808087f',
  I: '00417f4100', J: '2040413f01', K: '7f08142241', L: '7f40404040', M: '7f020c027f', N: '7f0408107f', O: '3e4141413e',
  P: '7f09090906', Q: '3e4151215e', R: '7f09192946', S: '4649494931', T: '01017f0101', U: '3f4040403f', V: '1f2040201f',
  W: '3f4038403f', X: '6314081463', Y: '0708700807', Z: '6151494543',
};

type Canvas = Uint8Array;                             // one byte for each point: the number of its colour
function box(c: Canvas, x: number, y: number, w: number, h: number, colour: number) {
  for (let row = y; row < y + h; row++) c.fill(colour, row * WIDTH + x, row * WIDTH + x + w);
}
function write(c: Canvas, text: string, x: number, y: number, size: number) {
  for (const [i, letter] of [...text].entries()) {
    const columns = Buffer.from(LETTERS[letter] ?? '0000000000', 'hex');
    for (let point = 0; point < 35; point++)
      if (columns[point % 5] >> Math.floor(point / 5) & 1)
        box(c, x + (i * 6 + point % 5) * size, y + Math.floor(point / 5) * size, size, size, BLACK);
  }
}
/** The label of the company: the QR on the left, the number
 *  beside it. size: points for one square of the QR. */
function label(c: Canvas, tag: string, x: number, y: number, size: number) {
  const { size: squares, data } = QRCode.create(linkOf(tag), { errorCorrectionLevel: 'H' }).modules, edge = 4 * size;
  box(c, x, y, (squares + 8) * size + 62 * size, (squares + 8) * size, WHITE);
  for (let i = 0; i < squares * squares; i++)
    if (data[i]) box(c, x + edge + i % squares * size, y + edge + Math.floor(i / squares) * size, size, size, BLACK);
  write(c, tag, x + (squares + 6) * size, y + (squares >> 1) * size, size);
}

/** What the camera saw, as PNG. close: only the label. Without a tag the thing has no label yet. */
export function picture({ tag, serial, close }: { tag?: string; serial?: string | null; close?: boolean }): Buffer {
  const c = new Uint8Array(WIDTH * HEIGHT).fill(close ? BODY : WALL);
  if (close) label(c, tag!, 48, 150, 5);
  else {
    box(c, 0, 400, WIDTH, 80, FLOOR);
    box(c, 70, 60, 500, 360, EDGE);
    box(c, 76, 66, 488, 348, BODY);
    if (tag) label(c, tag, 100, 90, 3);
    if (serial) { box(c, 100, 300, 440, 70, METAL); write(c, `S/N ${serial}`, 118, 324, 4); }
  }
  return png(c);
}

const chunk = (name: string, data: Buffer) => {
  const body = Buffer.concat([Buffer.from(name), data]), out = Buffer.alloc(body.length + 8);
  out.writeUInt32BE(data.length);
  body.copy(out, 4);
  out.writeUInt32BE(crc32(body), body.length + 4);
  return out;
};
function png(c: Canvas): Buffer {
  const head = Buffer.alloc(13), rows = Buffer.alloc((WIDTH + 1) * HEIGHT);
  head.writeUInt32BE(WIDTH);
  head.writeUInt32BE(HEIGHT, 4);
  head.set([8, 3], 8);                                // eight bits for a point, colours from a table
  for (let y = 0; y < HEIGHT; y++) rows.set(c.subarray(y * WIDTH, (y + 1) * WIDTH), y * (WIDTH + 1) + 1);
  const colours = Buffer.from(COLOURS.join('').replaceAll('#', ''), 'hex');
  return Buffer.concat([Buffer.from('89504e470d0a1a0a', 'hex'),
    chunk('IHDR', head), chunk('PLTE', colours), chunk('IDAT', deflateSync(rows)), chunk('IEND', Buffer.alloc(0))]);
}
