// The way of a request from the first wish to SAP, one station below the other.
import '@ui5/webcomponents-icons/dist/accept.js';
import '@ui5/webcomponents-icons/dist/circle-task.js';
import '@ui5/webcomponents-icons/dist/decline.js';
import '@ui5/webcomponents-icons/dist/lateness.js';
import { Icon, Title } from '@ui5/webcomponents-react';
import type { RequestStep } from '../../../shared/types.ts';
import { day, time } from '../../ui.tsx';

const LOOK = {
  done: ['accept', 'Positive', 'เสร็จแล้ว'], now: ['lateness', 'Critical', 'กำลังรอ'],
  next: ['circle-task', 'NonInteractive', 'ยังไม่ถึง'], stopped: ['decline', 'Negative', 'หยุด'],
} as const;
const when = (at: string | null) => at && at.length > 10 ? time(at) : day(at);      // some steps know the day only

export const StepPath = ({ steps }: { steps: RequestStep[] }) => (
  <section className="card">
    <Title level="H5">ขั้นตอน</Title>
    <ol className="path">
      {steps.map(s => {
        const [icon, design, words] = LOOK[s.state];
        return (
          <li key={s.title} className={s.state} aria-current={s.state === 'now' ? 'step' : undefined}>
            <Icon name={icon} design={design} accessibleName={words} />
            <div>
              <b>{s.title}</b>
              {(s.who || s.at) && <span>{[s.who, when(s.at)].filter(Boolean).join(' · ')}</span>}
              {s.note && <span>{s.note}</span>}
            </div>
          </li>
        );
      })}
    </ol>
  </section>
);
