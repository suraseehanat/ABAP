import { useEffect, useState } from 'react';
import { tagFromScan } from '../shared/tag.ts';
import type { Machine } from '../shared/types.ts';
import { getByTag } from './api.ts';
import { MachinePage } from './MachinePage.tsx';
import { ScanPage } from './ScanPage.tsx';

export function App() {
  const [machine, setMachine] = useState<Machine | null>(null);

  useEffect(() => {                           // the label read with the phone's own camera opens /TC-MC-0012
    const tag = tagFromScan(location.pathname);
    if (tag) getByTag(tag).then(setMachine, () => { });
  }, []);

  // a late answer from SAP must not bring back the machine of the previous scan
  const update = (fresh: Machine) => setMachine(now => now?.itemId === fresh.itemId ? fresh : now);

  return machine
    ? <MachinePage key={machine.itemId} machine={machine} onChange={update} onNext={() => setMachine(null)} />
    : <ScanPage onFound={setMachine} />;
}
