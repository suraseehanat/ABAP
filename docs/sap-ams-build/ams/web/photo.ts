import { ApiError } from './api.ts';

/** Makes a photo of the phone small enough to send, 1600 pixels still show the serial number on a type plate. */
export async function shrink(file: Blob, longest = 1600): Promise<Blob> {
  const image = await createImageBitmap(file).catch(() => { throw new ApiError('bad_file'); });       // not a picture after all
  const scale = Math.min(1, longest / Math.max(image.width, image.height));
  const canvas = document.createElement('canvas');
  canvas.width = Math.round(image.width * scale);
  canvas.height = Math.round(image.height * scale);
  canvas.getContext('2d')!.drawImage(image, 0, 0, canvas.width, canvas.height);
  return new Promise((ok, no) => canvas.toBlob(b => b ? ok(b) : no(new ApiError('bad_file')), 'image/jpeg', 0.8));
}
