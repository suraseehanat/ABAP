// A new label for one that is burnt or gone, on the phone, in front of the machine: find it, prove it, print, scan, photo.
import './labels.css';
import { Button, Input, Label, List, ListItemStandard } from '@ui5/webcomponents-react';
import { useState } from 'react';
import { tagFromScan } from '../../../shared/tag.ts';
import type { TagRow } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { Empty, Page, place, useAction, useLoad, Waiting } from '../../ui.tsx';
import { NewCopy } from './NewCopy.tsx';
import { ProofForm } from './ProofForm.tsx';

const search = async (q: string) =>
  (await api.get<{ labels: TagRow[] }>(`/labels?state=printed&q=${encodeURIComponent(q)}`)).labels;

export function ReprintPage({ query }: PageProps) {
  const tag = tagFromScan(query.get('tag') ?? '');    // in the address, so that a reload comes back to the same label
  return tag ? <Reprint key={tag} tag={tag} /> : <Find />;
}

function Reprint({ tag }: { tag: string }) {
  const { data, error, again } = useLoad(() => search(tag), [tag]);
  if (!data) return error ? <Page error={error} footer={<Button onClick={again}>ลองใหม่</Button>}>{null}</Page> : <Waiting />;
  const label = data[0];
  if (!label?.itemId) return (
    <Page footer={<Button onClick={() => go('/labels/reprint', true)}>ค้นใหม่</Button>}>
      <Empty title="ไม่พบป้ายนี้ในพื้นที่ที่คุณดูแล" hint="พิมพ์แทนได้เฉพาะป้ายที่เคยพิมพ์แล้ว และเป็นของในพื้นที่ของคุณ" />
    </Page>
  );
  // printed today, maybe before the phone was locked: go on with the new label, do not ask everything again
  return label.print === 'again' && label.copyNo > 1
    ? <NewCopy label={label} error={error} onDone={again} />
    : <ProofForm label={label} onPrinted={again} />;
}

/** The label cannot be scanned any more, so the machine is found by what can still be read. */
function Find() {
  const [q, setQ] = useState('');
  const [found, setFound] = useState<TagRow[] | null>(null);
  const { busy, error, run } = useAction();
  const open = (tag: string) => go(`/labels/reprint?tag=${tag}`);
  const find = () => run(async () => {
    const labels = await search(q);
    if (labels.length === 1) open(labels[0].tagNo); else setFound(labels);
  });
  return (
    <Page error={error} busy={busy}>
      <form className="typed" onSubmit={e => { e.preventDefault(); find(); }}>
        <Label for="q">เลขป้าย serial number หรือชื่อของ</Label>
        <Input id="q" value={q} onInput={e => setQ(e.target.value)} />
        <Button type="Submit" design="Emphasized" disabled={!q.trim() || busy}>ค้นหา</Button>
      </form>
      {found?.length === 0 && <Empty title="ไม่พบในพื้นที่ที่คุณดูแล" hint="ลองดูเลขที่แผ่นป้ายของผู้ผลิต หรือค้นด้วยชื่อของ" />}
      {!!found?.length && (
        <List headerText={`พบ ${found.length} ชิ้น เลือกชิ้นที่อยู่ตรงหน้า`}
          onItemClick={e => open((e.detail.item as HTMLElement).dataset.tag!)}>
          {found.map(l => <ListItemStandard key={l.tagNo} data-tag={l.tagNo} type="Navigation"
            text={l.name!} description={`${l.tagNo} · ${place(l)}`} />)}
        </List>
      )}
    </Page>
  );
}
