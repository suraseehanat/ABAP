// The service document and $metadata, made from the ABAP structures. Good enough to see fields, types and keys.
import { abap, rowType } from './abap.mjs';

export const serviceDocument = service => ({ EntitySets: Object.keys(service.sets) });

const { Date, Packed, String } = abap.types;
function property(name, field, isKey) {
  const type = field instanceof Date ? 'Edm.DateTime" Precision="7'
    : field instanceof Packed ? `Edm.Decimal" Precision="${field.getLength() * 2 - 1}" Scale="${field.getDecimals()}`
    : field instanceof String ? 'Edm.String' : `Edm.String" MaxLength="${field.getLength()}`;
  return `<Property Name="${name}" Type="${type}" Nullable="${field instanceof Date && !isKey}"/>`;
}

function entityType(service, setName, { type, key }) {
  const fields = Object.entries(rowType(service.class, setName).get());
  return `<EntityType Name="${type}" sap:content-version="1">
<Key>${key.map(k => `<PropertyRef Name="${k}"/>`).join('')}</Key>
${fields.map(([name, field]) => property(name, field, key.includes(name))).join('\n')}
</EntityType>`;
}

export function metadata(name, service) {
  const sets = Object.entries(service.sets);
  return `<?xml version="1.0" encoding="utf-8"?>
<edmx:Edmx Version="1.0" xmlns:edmx="http://schemas.microsoft.com/ado/2007/06/edmx"
 xmlns:m="http://schemas.microsoft.com/ado/2007/08/dataservices/metadata" xmlns:sap="http://www.sap.com/Protocols/SAPData">
<edmx:DataServices m:DataServiceVersion="2.0">
<Schema Namespace="${name}" xmlns="http://schemas.microsoft.com/ado/2008/09/edm">
${sets.map(([set, definition]) => entityType(service, set, definition)).join('\n')}
<EntityContainer Name="${name}_Entities" m:IsDefaultEntityContainer="true">
${sets.map(([set, { type }]) => `<EntitySet Name="${set}" EntityType="${name}.${type}"/>`).join('\n')}
</EntityContainer>
</Schema>
</edmx:DataServices>
</edmx:Edmx>
`;
}
