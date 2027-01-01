// Stands in for the AMS database (tables ams_item, ams_sap_link, ams_sap_asset). Chapter 2 replaces it with PostgreSQL.
import type { Machine } from '../shared/types.ts';

const item = (m: Partial<Machine>): Machine => ({
  itemId: '', tagNo: '', name: '', status: 'พร้อมใช้', serialNo: '', plant: '1000', location: 'WELD', room: '', keeper: 'ผู้ดูแลพื้นที่ WELD', sap: null, ...m,
});

const machines: Machine[] = [
  item({
    itemId: 'M-000012', tagNo: 'TC-MC-0012', name: 'เครื่องเชื่อมจุด 35 kVA', serialNo: 'SW35-2611-078', room: 'W-02',
    sap: {
      companyCode: '1000', assetNo: '000000200012', subNo: '0000', description: 'Spot welding machine 35 kVA',
      costCenter: '0000001010', plant: '1000', location: 'WELD', room: 'W-02', readAt: '2027-02-16T05:00:00+07:00',
    },
  }),
  item({
    itemId: 'M-000014', tagNo: 'TC-MC-0014', name: 'เครื่องอัดลม 15 kW', room: 'W-01',
    sap: {
      companyCode: '1000', assetNo: '000000200013', subNo: '0000', description: 'Air compressor 15 kW',
      costCenter: '0000001010', plant: '1000', location: 'WELD', room: 'W-01', readAt: '2027-02-16T05:00:00+07:00',
    },
  }),
];

export const findByTag = (tag: string) => machines.find(m => m.tagNo === tag);
export const findById = (id: string) => machines.find(m => m.itemId === id);
