// A page that throws while it is drawn. Without this React takes the whole app away: white screen.
import { Button } from '@ui5/webcomponents-react';
import { Component, type ReactNode } from 'react';
import { Page, Strip } from './ui.tsx';

/** Stands around the page only, so the bar and the menu stay. React knows this only as a class. */
export class Boundary extends Component<{ children: ReactNode }, { error?: Error }> {
  state: { error?: Error } = {};
  static getDerivedStateFromError(error: Error) { return { error }; }
  render() {
    if (!this.state.error) return this.props.children;
    const again = <Button design="Emphasized" onClick={() => location.reload()}>เปิดหน้านี้ใหม่</Button>;
    return (
      <Page footer={again}>
        <Strip design="Negative">
          เปิดหน้านี้ไม่ได้ สิ่งที่บันทึกแล้วยังอยู่ และหน้าอื่นยังใช้ได้ กดเปิดหน้านี้ใหม่
          ถ้ายังไม่ได้ ถ่ายรูปจอนี้ แจ้งผู้ดูแลระบบ AMS
          <small>{String(this.state.error)}</small>
        </Strip>
      </Page>
    );
  }
}
