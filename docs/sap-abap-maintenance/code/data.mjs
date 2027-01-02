// Master data of the sample company that several chapters need. Documents belong to the chapters: chNN/data.mjs.
export const data = {
  KNA1: [
    { kunnr: '0000200001', name1: 'Bangkok Office Mart' },
    { kunnr: '0000200002', name1: 'Thonburi Workspace Supply' },
    { kunnr: '0000200003', name1: 'Ratchada Interior Works' },
    { kunnr: '0000200011', name1: 'Eastern Scrap Trading' },
    { kunnr: '0000200015', name1: 'Rayong Metal Recycling' },
  ].map((c) => ({ land1: 'TH', ...c })),
};
