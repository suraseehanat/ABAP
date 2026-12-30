// Draws the label of the spot welding machine and turns it into a video that Chromium plays as its camera.
import { writeFileSync } from 'node:fs';
import QRCode from 'qrcode';

const W = 1280, H = 960;

export async function labelHtml(link, tag, name, { mm = 1 } = {}) {
  const svg = await QRCode.toString(link, { type: 'svg', errorCorrectionLevel: 'H', margin: 4 });
  return `<div style="width:${60 * mm}px;height:${30 * mm}px;background:#fff;color:#111;display:grid;grid-template-columns:${22 * mm}px 1fr;align-items:center;gap:${1.5 * mm}px;padding:0 ${2 * mm}px;box-sizing:border-box;font-family:Loma,sans-serif;border-radius:${mm}px">
    <div>${svg}</div>
    <div style="line-height:1.35"><div style="font-size:${3 * mm}px">ไทยแคบิเนต</div><b style="font-size:${4.6 * mm}px;white-space:nowrap">${tag}</b><div style="font-size:${3 * mm}px">${name}</div></div></div>`;
}

/** One still picture of the label on a grey machine, as a looping Y4M video. smear = part of the QR hidden by dirt. */
export async function cameraVideo(browser, file, link, tag, name, { smear = false, blur = 0 } = {}) {
  const page = await browser.newPage({ viewport: { width: W, height: H } });
  await page.setContent(`<body style="margin:0;background:linear-gradient(160deg,#7d8a94,#56626c 60%,#46515a);height:${H}px;position:relative;overflow:hidden">
    <div style="position:absolute;left:430px;top:290px;transform:rotate(-4deg);filter:blur(${blur}px);box-shadow:0 6px 18px #0007">${await labelHtml(link, tag, name, { mm: 13 })}
    ${smear ? '<i style="position:absolute;left:150px;top:180px;width:80px;height:80px;background:#4a3a2a;border-radius:40%"></i>' : ''}</div></body>`);
  const rgba = await page.evaluate(async ({ png, W, H }) => {
    const img = new Image(); img.src = png; await img.decode();
    const c = new OffscreenCanvas(W, H), x = c.getContext('2d'); x.drawImage(img, 0, 0);
    let s = ''; const d = x.getImageData(0, 0, W, H).data;
    for (let i = 0; i < d.length; i += 32768) s += String.fromCharCode(...d.subarray(i, i + 32768));
    return btoa(s);
  }, { png: 'data:image/png;base64,' + (await page.screenshot()).toString('base64'), W, H });
  await page.close();
  const p = Buffer.from(rgba, 'base64'), y = Buffer.alloc(W * H), u = Buffer.alloc(W * H / 4), v = Buffer.alloc(W * H / 4);
  for (let j = 0; j < H; j++) for (let i = 0; i < W; i++) {
    const o = 4 * (j * W + i), r = p[o], g = p[o + 1], b = p[o + 2];
    y[j * W + i] = 16 + (65.7 * r + 129.1 * g + 25.1 * b) / 256;
    if (!(j & 1) && !(i & 1)) { const k = (j >> 1) * (W >> 1) + (i >> 1); u[k] = 128 + (-37.9 * r - 74.5 * g + 112.4 * b) / 256; v[k] = 128 + (112.4 * r - 94.2 * g - 18.3 * b) / 256; }
  }
  const frame = Buffer.concat([Buffer.from('FRAME\n'), y, u, v]);
  writeFileSync(file, Buffer.concat([Buffer.from(`YUV4MPEG2 W${W} H${H} F10:1 Ip A1:1 C420jpeg\n`), frame, frame, frame, frame, frame]));
}
