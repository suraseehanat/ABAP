// Users, places and SAP numbers: what every part of AMS talks about.
export type Role = 'ผู้ถือครอง' | 'ผู้ดูแลพื้นที่' | 'หัวหน้าแผนก' | 'บัญชีสินทรัพย์' | 'ผู้ดูแลระบบ AMS' | 'ผู้ตรวจสอบ';
/** A role, and for what: a place for the keeper, a cost center for the head. Empty = everywhere. */
export interface UserRole {
  role: Role;
  company_code: string | null; plant: string | null; location: string | null; cost_center: string | null;
}
export interface User { userId: string; name: string; employeeNo: string | null; roles: UserRole[] }

export interface Place { plant: string; location: string | null; room: string | null }
export interface Spot { location: string | null; room: string | null }
export interface AssetKey { companyCode: string; assetNo: string; subNo: string }
