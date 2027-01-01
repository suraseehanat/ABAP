// The tables of the round look alike: heads with a width each, and cells with a small second line.
import { TableHeaderCell, TableHeaderRow } from '@ui5/webcomponents-react';
import type { ReactNode } from 'react';

/** name, width below which the column moves under the first one, share of the table. A number stands at the right. */
export type Head = [name: string, least: string, share?: string, number?: boolean];
export const heads = (all: Head[]) => (
  <TableHeaderRow>
    {all.map(([name, least, share, number]) => (
      <TableHeaderCell key={name} minWidth={least} width={share} horizontalAlign={number ? 'End' : undefined}>
        {name}
      </TableHeaderCell>
    ))}
  </TableHeaderRow>
);
export const Two = ({ children, small }: { children: ReactNode; small?: ReactNode }) =>
  <div className="count-two">{children}{small && <small>{small}</small>}</div>;
export const rowOf = (e: { detail: { row: unknown } }) => Number((e.detail.row as HTMLElement).dataset.n);
