export interface SapCopy {
  assetNo: string; subNo: string; companyCode: string;
  description: string; costCenter: string; plant: string; location: string; room: string;
  readAt: string;          // when AMS last read this record from SAP
}
export interface Machine {
  itemId: string; tagNo: string; name: string; status: string; serialNo: string;
  plant: string; location: string; room: string; keeper: string;
  sap: SapCopy | null;     // null = no SAP number yet
}
