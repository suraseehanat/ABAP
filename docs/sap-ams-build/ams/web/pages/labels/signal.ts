// The user looks at the machine, not at the screen, and wears gloves in a loud hall: a tone and a buzz tell the result.
let audio: AudioContext | undefined;

// a phone lets a page make sound only after the user has touched it, so the first touch prepares the sound
addEventListener('click', () => { audio = new AudioContext(); }, { once: true, capture: true });

/** Short and high: read. Long and low: this label is a problem, look at the screen. */
export function signal(good: boolean) {
  navigator.vibrate?.(good ? 70 : [150, 80, 150]);    // an iPhone has no vibration for web pages
  if (!audio) return;
  const tone = audio.createOscillator(), end = audio.currentTime + (good ? 0.12 : 0.4);
  tone.type = 'square';
  tone.frequency.value = good ? 1800 : 300;
  tone.connect(audio.destination);
  tone.start();
  tone.stop(end);
}
