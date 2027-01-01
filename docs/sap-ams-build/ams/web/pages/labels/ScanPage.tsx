// Which thing is this? The camera is on at once, typing is the way out, and a link from a label lands here too.
import { Button, Input, Label } from '@ui5/webcomponents-react';
import { useEffect, useState } from 'react';
import { tagFromScan } from '../../../shared/tag.ts';
import type { Item } from '../../../shared/types.ts';
import { api, ApiError } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { Scanner, signal } from '../../Scanner.tsx';
import { Page, Strip, useAction, Waiting } from '../../ui.tsx';

export function ScanPage({ query }: PageProps) {
  const link = query.get('tag');                      // the label was read by the phone's own camera
  const [opening, setOpening] = useState(!!link);     // the link comes first, our camera only when it leads nowhere
  const [number, setNumber] = useState('');
  const [asked, setAsked] = useState('');             // the number the message is about
  const { busy, error, run } = useAction();

  async function open(text: string, from: 'link' | 'camera' | 'keyboard') {
    const tag = tagFromScan(text);                    // only the number counts, a link on a label is never followed
    setAsked(tag ?? '');
    if (tag) setNumber(tag);
    const found = await run(async () => {
      if (!tag) throw new ApiError(from === 'camera' ? 'not_ours' : 'bad_number');
      const item = await api.get<Item>(`/tags/${tag}`);
      go(`/items/${item.itemId}`, from === 'link');   // "back" from the item must not open the link again
    });
    signal(found);
    if (!found) setOpening(false);
  }
  useEffect(() => { if (link) open(link, 'link'); }, [link]);

  if (opening) return <Waiting />;
  return (
    <Page busy={busy}>
      {error && <Strip design="Negative">{asked} {error}</Strip>}
      <Scanner onRead={text => open(text, 'camera')} paused={busy} />
      <form className="typed" onSubmit={e => { e.preventDefault(); open(number, 'keyboard'); }}>
        <Label for="tag">หรือพิมพ์เลขป้าย ถ้า QR ขาดหรือกล้องใช้ไม่ได้</Label>
        <Input id="tag" value={number} placeholder="TC-MC-0012" onInput={e => setNumber(e.target.value)} />
        <Button type="Submit" design="Emphasized" disabled={!number.trim() || busy}>{busy ? 'กำลังเปิด' : 'เปิด'}</Button>
      </form>
    </Page>
  );
}
