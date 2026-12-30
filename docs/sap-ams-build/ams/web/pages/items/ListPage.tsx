// Search and list. The address holds the filter: it survives the back button, a reload and a copy to a colleague.
import '@ui5/webcomponents-icons/dist/excel-attachment.js';
import { Button, Title } from '@ui5/webcomponents-react';
import type { ItemList, ValueTotal } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { day, Empty, money, Page, Strip, time, useAction, useLoad, Waiting } from '../../ui.tsx';
import { download, toCsv } from './csv.ts';
import { EVERY, FilterBar, type Filter } from './FilterBar.tsx';
import { ItemRows } from './ItemRows.tsx';
import './items.css';

const address = (f: Filter) => new URLSearchParams(Object.entries(f).filter(([, v]) => v)).toString();
const load = (question: string, page: number) => api.get<ItemList>(`/items?${question}&page=${page}`);

export function ListPage({ query }: PageProps) {
  const chosen = Object.fromEntries(query);
  // who looks for something by name or number wants it also when it was sold; the filter then says so
  const filter = { ...chosen, status: chosen.status ?? (chosen.q ? EVERY : 'ยังไม่ตัดออก') };
  const change = (to: Filter) => go('/items?' + address({ ...chosen, page: '', ...to }), true);
  const { page = '1', status, ...rest } = filter as Filter;
  const question = address({ ...rest, status: status === EVERY ? '' : status });
  return (
    <Page wide>
      <FilterBar filter={filter} onChange={change} />
      <Results key={question + page} question={question} page={Number(page) || 1} everything={!address(chosen)}
        onPage={p => change({ page: String(p) })} />
    </Page>
  );
}

/** One answer of the server. A new question starts a new component, so a late answer to the old one is dropped. */
function Results({ question, page, everything, onPage }: {
  question: string; page: number; everything: boolean; onPage: (page: number) => void;
}) {
  const { data, error, again } = useLoad(() => load(question, page));
  const csv = useAction();
  const saveAll = () => csv.run(async () => {
    const items = [];
    for (let p = 1; p === 1 || items.length < data!.total; p++) {
      const part = (await load(question, p)).items;
      if (!part.length) break;                          // somebody retired an item while we were reading
      items.push(...part);
    }
    download('รายการของ.csv', toCsv(items));
  });

  if (!data) return <Waiting error={error} again={again} />;
  if (!data.total) return everything
    ? <Empty title="ยังไม่มีของในรายการของคุณ" hint="ของที่คุณถือหรือดูแลจะขึ้นที่นี่ ของชิ้นอื่นสแกนป้ายเพื่อดูว่าต้องถามใคร" />
    : <Empty title="ไม่พบของตามที่เลือก" hint="ลองคำที่สั้นลง หรือล้างตัวกรอง รายการนี้มีเฉพาะของที่คุณมีสิทธิ์เห็น" />;
  const first = (page - 1) * data.pageSize + 1, last = first + data.items.length - 1;
  return (
    <section className="card list-results">
      <div className="list-bar">
        <Title>{data.total} ชิ้น</Title>
        <Button design="Transparent" icon="excel-attachment" disabled={csv.busy} onClick={saveAll}>
          {csv.busy ? 'กำลังเตรียมไฟล์' : 'ส่งออก Excel'}
        </Button>
      </div>
      {csv.error && <Strip design="Negative">{csv.error}</Strip>}
      {data.value && <Total value={data.value} />}
      <ItemRows items={data.items} />
      {data.total > data.pageSize && <div className="list-bar">
        <span>{data.items.length ? `${first}–${last} จาก ${data.total}` : `หน้านี้ว่าง มีทั้งหมด ${data.total} ชิ้น`}</span>
        <Button disabled={page <= 1} onClick={() => onPage(page - 1)}>ก่อนหน้า</Button>
        <Button disabled={last >= data.total} onClick={() => onPage(page + 1)}>ถัดไป</Button>
      </div>}
    </section>
  );
}
/** A sum is only worth something when the reader knows which sum it is. */
const Total = ({ value: v }: { value: ValueTotal }) => (
  <Strip>
    มูลค่าสุทธิรวม {money(v.nbv)} บาท จาก {v.numbers} เลขสินทรัพย์
    <small>
      SAP company code {v.companyCode} · area {v.area} · {
        v.valueType === 'posted' ? 'ลงบัญชีแล้วถึง' : 'แผน ณ'} {day(v.valueDate)} · อ่านเมื่อ {time(v.readAt)}
    </small>
  </Strip>
);
