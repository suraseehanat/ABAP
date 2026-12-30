// The camera that reads labels, one after the other, as part of a page. Used for scanning, counting and reprinting.
import { Button } from '@ui5/webcomponents-react';
import { useEffect, useRef, useState } from 'react';
import { say } from '../shared/messages.ts';
import { ApiError } from './api.ts';
import { cutOut, hasTorch, startCamera, switchTorch } from './pages/labels/camera.ts';
import { once } from './pages/labels/once.ts';
import { makeReader } from './pages/labels/reader.ts';
import './pages/labels/scanner.css';

export { signal } from './pages/labels/signal.ts';    // a tone and a buzz for the page that got the label

export interface ScannerProps {
  /** The raw text of a QR. The same label comes again only after another one, or after two seconds out of sight. */
  onRead: (text: string) => void;
  /** The camera could not start. The scanner itself shows the reason and a button to try again. */
  onProblem?: (code: string) => void;
  /** Keep the picture but do not report labels, for example while a sheet is open. */
  paused?: boolean;
  /** The words for a code. A page without a field for the number must not ask people to type it. */
  words?: (code: string) => string;
}

const pause = (ms: number) => new Promise(ok => setTimeout(ok, ms));

export function Scanner(props: ScannerProps) {
  const video = useRef<HTMLVideoElement>(null);
  const { words = say } = props;
  const page = useRef(props);                         // the loop below lives longer than one drawing of the page
  page.current = props;
  const [open, setOpen] = useState(false);
  const [problem, setProblem] = useState('');
  const [torch, setTorch] = useState<{ track: MediaStreamTrack; on: boolean } | null>(null);
  const [slow, setSlow] = useState(false);
  const [attempt, setAttempt] = useState(0);
  const visible = useVisible();

  async function watch(end: AbortSignal) {
    setOpen(false); setProblem(''); setTorch(null);
    const [read, track] = await Promise.all([makeReader(), startCamera(video.current!, end)]);
    if (end.aborted) return;
    setOpen(true);
    if (hasTorch(track)) setTorch({ track, on: false });
    const canvas = document.createElement('canvas'), isNews = once();
    for (let seen = performance.now(); !end.aborted; await pause(60)) {
      if (track.readyState === 'ended') throw new ApiError('camera_busy');       // a call or another app took the camera
      const text = await read(cutOut(video.current!, canvas)), now = performance.now();
      if (text) seen = now;
      setSlow(now - seen > 8000);
      if (text && !end.aborted && isNews(text, now, page.current.paused)) page.current.onRead(text);
    }
  }
  useEffect(() => {                                   // a hidden page lets go of the camera and takes it again later
    if (!visible) return;
    const end = new AbortController();
    watch(end.signal).catch(e => {
      if (end.signal.aborted) return;
      end.abort();
      const code = e instanceof ApiError ? e.code : 'camera';
      setProblem(code);
      page.current.onProblem?.(code);
    });
    return () => end.abort();
  }, [visible, attempt]);

  const flip = () => switchTorch(torch!.track, !torch!.on)
    .then(() => setTorch({ ...torch!, on: !torch!.on }), () => setTorch(null));   // a lamp that fails takes its button along
  const hint = !open ? 'กำลังเปิดกล้อง' : slow ? words('camera_slow') : 'ให้ QR อยู่ในกรอบ';
  return (
    <div className="scanner">
      <video ref={video} playsInline muted />
      {problem ? (
        <div className="off">
          <span role="alert">{words(problem)}</span>
          <Button onClick={() => setAttempt(attempt + 1)}>เปิดกล้องอีกครั้ง</Button>
        </div>
      ) : <>
        {open && <i className="aim" />}
        <p><span role="status">{hint}</span>{torch && <Button onClick={flip}>{torch.on ? 'ปิดไฟฉาย' : 'เปิดไฟฉาย'}</Button>}</p>
      </>}
    </div>
  );
}

function useVisible() {
  const [visible, set] = useState(!document.hidden);
  useEffect(() => {
    const look = () => set(!document.hidden);
    document.addEventListener('visibilitychange', look);
    return () => document.removeEventListener('visibilitychange', look);
  }, []);
  return visible;
}
