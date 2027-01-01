// The register of the simulated SAP Gateway: which class answers a service, and for each entity set its type and key.
// The fields and their types come from the ABAP structure. The service that writes stands in change.mjs, with its buttons.
import { services as writing } from './change.mjs';

export const services = {
  ZAMS_ASSET_V1_SRV: {
    class: 'ZCL_ZAMS_ASSET_V1_DPC_EXT',
    sets: { AssetSet: { type: 'Asset', key: ['company_code', 'asset_no', 'sub_no', 'key_date'] } },
  },
  ZAMS_VALUE_V1_SRV: {
    class: 'ZCL_ZAMS_VALUE_V1_DPC_EXT',
    sets: {
      PostedValueSet: { type: 'PostedValue', key: ['company_code', 'asset_no', 'sub_no', 'area', 'fiscal_year', 'period'] },
    },
  },
  ZAMS_CODE_V1_SRV: {
    class: 'ZCL_ZAMS_CODE_V1_DPC_EXT',
    sets: {
      PlantSet: { type: 'Plant', key: ['plant'] },
      LocationSet: { type: 'Location', key: ['plant', 'location'] },
      CostCenterSet: { type: 'CostCenter', key: ['controlling_area', 'cost_center', 'valid_to'] },
    },
  },
  ...writing,
};
