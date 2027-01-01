// One field for a tag: scan it or type it. What the text means is up to the page.
import '@ui5/webcomponents-icons/dist/bar-code.js';
import { Button, Input, Label } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { Scanner } from '../../Scanner.tsx';

/** main: this is the first thing to do on the page. onText may answer false: then the typed text stays. */
interface Props { onText: (text: string) => unknown; label: string; button: string; busy?: boolean; main?: boolean }

export function TagField({ onText, label, button, busy, main }: Props) {
  const [text, setText] = useState('');
  const [camera, setCamera] = useState(false);
  const submit = async () => { if (await onText(text.trim()) !== false) setText(''); };
  return (
    <div className="tag-field">
      {camera && <Scanner onRead={onText} paused={busy} />}
      <form onSubmit={e => { e.preventDefault(); submit(); }}>
        <Label for="tag">{label}</Label>
        <Button icon="bar-code" design={main && !camera ? 'Emphasized' : 'Default'}
          onClick={() => setCamera(!camera)}>
          {camera ? 'ปิดกล้อง' : 'สแกนป้าย'}
        </Button>
        <Input id="tag" value={text} placeholder="TC-MC-0012" onInput={e => setText(e.target.value)} />
        <Button type="Submit" disabled={!text.trim() || busy}>{button}</Button>
      </form>
    </div>
  );
}
