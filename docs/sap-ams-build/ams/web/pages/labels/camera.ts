// The camera of the phone: open it, say why it does not open, and always close it again.
import { ApiError } from '../../api.ts';

const WHY: Record<string, string> = {
  NotAllowedError: 'camera_denied', NotFoundError: 'camera_none', NotReadableError: 'camera_busy',
};

/** Shows the camera on the back in the video until the signal ends. Fails with the code of a message for the user. */
export async function startCamera(video: HTMLVideoElement, end: AbortSignal): Promise<MediaStreamTrack> {
  if (!window.isSecureContext) throw new ApiError('camera_insecure');            // browsers hide the camera without https
  const stream = await navigator.mediaDevices.getUserMedia({
    video: { facingMode: 'environment', width: { ideal: 1920 }, height: { ideal: 1080 } },
  }).catch(e => { throw new ApiError(WHY[e.name] ?? 'camera'); });

  const [track] = stream.getVideoTracks();
  end.addEventListener('abort', () => track.stop());
  if (end.aborted) track.stop();                      // the user left while the browser was still asking for permission
  video.srcObject = stream;
  await video.play();
  return track;
}

export const hasTorch = (track: MediaStreamTrack) => !!(track.getCapabilities?.() as { torch?: boolean } | undefined)?.torch;
export const switchTorch = (track: MediaStreamTrack, on: boolean) =>
  track.applyConstraints({ advanced: [{ torch: on } as MediaTrackConstraintSet] });

const PIXELS = 640;                                   // enough for a label an arm away, small enough for ten pictures a second
const PART = 0.8;                                     // the frame on the screen is 0.66 wide: a label may stick out a little

/** Copies the part of the video around the aiming frame. The video fills its box, so both have the same middle. */
export function cutOut(video: HTMLVideoElement, canvas: HTMLCanvasElement) {
  const { videoWidth: w, videoHeight: h, clientWidth, clientHeight } = video;
  const side = PART * Math.min(clientWidth, clientHeight) / Math.max(clientWidth / w, clientHeight / h);
  canvas.width = canvas.height = PIXELS;
  canvas.getContext('2d', { willReadFrequently: true })!
    .drawImage(video, (w - side) / 2, (h - side) / 2, side, side, 0, 0, PIXELS, PIXELS);
  return canvas;
}
