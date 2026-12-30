// The first page after login: what waits for this user, the most urgent on top.
import { Button, ObjectStatus, Title } from '@ui5/webcomponents-react';
import type { Todo } from '../../../shared/types.ts';
import { api } from '../../api.ts';
import type { PageProps } from '../../pages.ts';
import { go } from '../../router.ts';
import { Empty, Page, useLoad, Waiting } from '../../ui.tsx';
import './items.css';

export function TodoPage(_: PageProps) {
  const { data, error, busy, again } = useLoad(() => api.get<Todo[]>('/todo'));
  const buttons = (
    <>
      <Button icon="search" onClick={() => go('/items')}>ค้นหาของ</Button>
      <Button design="Emphasized" icon="bar-code" onClick={() => go('/scan')}>สแกนป้าย</Button>
    </>
  );
  return (
    <Page error={data && error} busy={busy} footer={buttons}>
      {!data && <Waiting error={error} again={again} />}
      {data?.length === 0 && <Empty title="ไม่มีงานค้าง" hint="คำขอ ของที่ต้องรับ และเรื่องที่ต้องตรวจจะขึ้นที่นี่" />}
      {data?.map(t => (
        <a key={t.title + t.path} className="card todo" href={t.path} onClick={e => { e.preventDefault(); go(t.path); }}>
          <Title wrappingType="Normal">{t.title}</Title>
          {t.count !== null && <ObjectStatus state={t.urgent ? 'Critical' : 'Information'} showDefaultIcon={t.urgent}>
            {t.count} รายการ
          </ObjectStatus>}
        </a>
      ))}
    </Page>
  );
}
