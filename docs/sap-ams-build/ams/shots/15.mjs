// Chapter 15: why a camera stays black (http, no permission, a dark room), and the scanner when it works.
import { networkInterfaces } from 'node:os';
import { see, snap, tap, world } from '../e2e/world.mjs';

const READY = 'ให้ QR อยู่ในกรอบ', WELDER = { label: 'TC-MC-0012', name: 'เครื่องเชื่อมจุด' };
const refused = () => {
  navigator.mediaDevices.getUserMedia = async () => { throw new DOMException('', 'NotAllowedError'); };
};
/** The camera of world.mjs in room W-01 after work: hardly any light, a lot of grain, and a lamp that can be switched. */
const darkRoom = () => {
  const real = navigator.mediaDevices.getUserMedia.bind(navigator.mediaDevices);
  const canvas = (w, h) => Object.assign(document.createElement('canvas'), { width: w, height: h });
  navigator.mediaDevices.getUserMedia = async wish => {
    const stream = await real(wish), video = Object.assign(document.createElement('video'), { srcObject: stream, muted: true });
    await video.play();
    const out = canvas(1280, 960), ctx = out.getContext('2d'), grain = canvas(1400, 1100), g = grain.getContext('2d');
    const dots = g.createImageData(1400, 1100);
    for (let i = 0; i < dots.data.length; i += 4) {
      dots.data[i] = dots.data[i + 1] = dots.data[i + 2] = 255 * Math.random();
      dots.data[i + 3] = 26;
    }
    g.putImageData(dots, 0, 0);
    const beam = ctx.createRadialGradient(640, 470, 200, 640, 470, 760);
    beam.addColorStop(0, '#0000'); beam.addColorStop(1, '#000c');
    let lamp = false;
    setInterval(() => {
      ctx.drawImage(video, 0, 0, 1280, 960);
      ctx.fillStyle = lamp ? beam : 'rgb(0 0 0 / .96)'; ctx.fillRect(0, 0, 1280, 960);
      if (!lamp) ctx.drawImage(grain, -120 * Math.random(), -140 * Math.random());
    }, 60);
    const [track] = out.captureStream(15).getTracks();
    track.getCapabilities = () => ({ torch: true });
    track.applyConstraints = async c => { lamp = c.advanced[0].torch; };
    return new MediaStream([track]);
  };
};
/** Bar, camera and the field below it, without the empty rest of the page. */
const part = { clip: { x: 0, y: 0, width: 390, height: 520 } };
const more = { clip: { ...part.clip, height: 565 } };  // a message above the camera pushes the field down

const w = await world('golive', { sap: false, env: { HOST: '0.0.0.0' } });

// the address that the phone in the hall was given: http and a number, not localhost
const lan = Object.values(networkInterfaces()).flat().find(a => a.family === 'IPv4' && !a.internal).address;
let p = await w.open(null, '/scan', { at: `http://${lan}:${new URL(w.url).port}` });
await p.locator('input').first().fill('weld.keeper');
await p.locator('input[type=password]').fill('demo');
await p.keyboard.press('Enter');
await see(p, 'https');
await snap(p, 'http', part);

p = await w.open('weld.keeper', '/scan', { scripts: [refused] });
await see(p, 'ยังไม่ได้อนุญาต');
await snap(p, 'denied', part);

// nothing leaves the page after a label was read, so that the picture can be taken
p = await w.open('weld.keeper', '/', { ...WELDER, scripts: [darkRoom] });
await p.route('**/api/tags/*', () => { });
await p.locator('.shell ui5-button[icon="bar-code"]').click();
await see(p, READY);
await p.waitForTimeout(2000);
await snap(p, 'dark', part);
await see(p, 'ยังอ่านไม่ได้', 20000);                  // it is really too dark: nothing was read for eight seconds
await tap(p, 'เปิดไฟฉาย');
await see(p, 'กำลังเปิด');
await see(p, READY);
await snap(p, 'torch', part);

p = await w.open('weld.keeper', '/scan', { label: 'TC-MC-0777', name: 'ป้ายที่ไม่มีในระบบ' });
await see(p, 'ไม่พบเลขป้ายนี้ในระบบ');
await snap(p, 'unknown', more);
await w.stop();
