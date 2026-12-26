export default () => {
  const edge = 'var(--cds-chart-axis)',
    accent = 'var(--cds-chart-categorical-1)',
    ink = 'var(--cds-text-primary)',
    quiet = 'var(--cds-text-secondary)',
    tint = 'var(--cds-chart-reference-tint)',
    card = 'var(--cds-surface-1)';
  const box = (x, y, w, h, main) => (
    <g>
      <rect x={x} y={y} width={w} height={h} rx='8' fill={card} />
      <rect
        x={x}
        y={y}
        width={w}
        height={h}
        rx='8'
        fill={main ? accent : 'none'}
        fillOpacity={main ? 0.12 : 1}
        stroke={main ? accent : edge}
        strokeWidth={main ? 2 : 1.25}
      />
    </g>
  );
  const zone = (x) => <rect x={x} y='48' width='224' height='396' rx='8' fill={tint} />;
  return (
    <svg viewBox='0 0 760 460' role='img' aria-label='ตำแหน่งอยู่กับที่ แต่ตัวเครื่องย้ายได้ SAP จึงแยกเป็นสองระเบียน' fontSize='13'>
      <defs>
        <marker id='obj-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        ตำแหน่งอยู่กับที่ แต่ตัวเครื่องย้ายได้ SAP จึงแยกเป็นสองระเบียน
      </text>
      {zone(24)}
      {zone(268)}
      {zone(512)}
      <g>
        <text x='136' y='72' textAnchor='middle' fontWeight='600' fill={ink}>
          Functional Location
        </text>
        <text x='136' y='91' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ตำแหน่งในโรงงาน อยู่กับที่
        </text>
      </g>
      <g>
        <text x='380' y='72' textAnchor='middle' fontWeight='600' fill={ink}>
          Equipment
        </text>
        <text x='380' y='91' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ตัวเครื่อง ย้ายได้ มีประวัติของตัวเอง
        </text>
      </g>
      <g>
        <text x='624' y='72' textAnchor='middle' fontWeight='600' fill={ink}>
          BOM
        </text>
        <text x='624' y='91' textAnchor='middle' fontSize='11.5' fill={quiet}>
          รายการชิ้นส่วนที่ใช้วางแผนอะไหล่
        </text>
      </g>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M56 158V205H72' />
        <path d='M88 232V279H104' />
        <path d='M88 232V353H104' />
        <path d='M232 279H284' markerEnd='url(#obj-arrow)' />
        <path d='M316 306V353H332' />
        <path d='M476 279H528' markerEnd='url(#obj-arrow)' />
        <path d='M380 158V250' strokeDasharray='5 4' markerEnd='url(#obj-arrow)' />
      </g>
      <g>
        {box(40, 106, 192, 52, false)}
        <text x='54' y='128' fontSize='12.5' fontWeight='600' fill={ink}>
          1000
        </text>
        <text x='54' y='147' fontSize='11.5' fill={quiet}>
          โรงงานหลัก
        </text>
      </g>
      <g>
        {box(72, 180, 160, 52, false)}
        <text x='86' y='202' fontSize='12.5' fontWeight='600' fill={ink}>
          1000-CW
        </text>
        <text x='86' y='221' fontSize='11.5' fill={quiet}>
          ระบบน้ำหล่อเย็น
        </text>
      </g>
      <g>
        {box(104, 254, 128, 52, false)}
        <text x='116' y='276' fontSize='12.5' fontWeight='600' fill={ink}>
          1000-CW-P01
        </text>
        <text x='116' y='295' fontSize='11.5' fill={quiet}>
          ตำแหน่งปั๊มที่ 1
        </text>
      </g>
      <g>
        {box(104, 328, 128, 52, false)}
        <text x='116' y='350' fontSize='12.5' fontWeight='600' fill={ink}>
          1000-CW-P02
        </text>
        <text x='116' y='369' fontSize='11.5' fill={quiet}>
          ตำแหน่งปั๊มที่ 2
        </text>
      </g>
      <g>
        {box(284, 106, 192, 52, false)}
        <text x='298' y='128' fontSize='12.5' fontWeight='600' fill={ink}>
          10000460 ปั๊มสำรอง
        </text>
        <text x='298' y='147' fontSize='11.5' fill={quiet}>
          ยังไม่ติดตั้ง เก็บในคลัง
        </text>
      </g>
      <text x='390' y='208' fontSize='11.5' fill={ink}>
        สลับเข้าแทน
      </text>
      <g>
        {box(284, 252, 192, 54, true)}
        <text x='298' y='275' fontSize='12.5' fontWeight='600' fill={ink}>
          10000451 ปั๊มน้ำหล่อเย็น
        </text>
        <text x='298' y='294' fontSize='11.5' fill={ink}>
          ติดตั้งที่ 1000-CW-P01
        </text>
      </g>
      <g>
        {box(332, 328, 144, 52, false)}
        <text x='346' y='350' fontSize='12.5' fontWeight='600' fill={ink}>
          10000452 มอเตอร์
        </text>
        <text x='346' y='369' fontSize='11.5' fill={quiet}>
          เครื่องย่อยของปั๊ม
        </text>
      </g>
      <g>
        {box(528, 232, 192, 94, false)}
        <text x='542' y='255' fontSize='12.5' fontWeight='600' fill={ink}>
          อะไหล่ของปั๊ม
        </text>
        <text x='542' y='276' fontSize='11.5' fill={quiet}>
          Mechanical Seal 1 ชุด
        </text>
        <text x='542' y='295' fontSize='11.5' fill={quiet}>
          Bearing 2 ตลับ
        </text>
        <text x='542' y='314' fontSize='11.5' fill={quiet}>
          ปะเก็น 1 ชุด
        </text>
      </g>
      <text x='136' y='420' textAnchor='middle' fontSize='11.5' fill={ink}>
        ตอบว่า “เสียที่ไหน”
      </text>
      <text x='380' y='420' textAnchor='middle' fontSize='11.5' fill={ink}>
        ตอบว่า “เครื่องไหนเสีย”
      </text>
      <text x='624' y='420' textAnchor='middle' fontSize='11.5' fill={ink}>
        ตอบว่า “ต้องใช้อะไหล่อะไร”
      </text>
    </svg>
  );
};
