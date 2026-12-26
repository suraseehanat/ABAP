export default () => {
  const edge = 'var(--cds-chart-axis)',
    accent = 'var(--cds-chart-categorical-1)',
    ink = 'var(--cds-text-primary)',
    quiet = 'var(--cds-text-secondary)',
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
  const ask = (x, y, w, h) => (
    <polygon
      points={`${x},${y + h / 2} ${x + 14},${y} ${x + w - 14},${y} ${x + w},${y + h / 2} ${x + w - 14},${y + h} ${x + 14},${y + h}`}
      fill={card}
      stroke={edge}
      strokeWidth='1.25'
    />
  );
  return (
    <svg viewBox='0 0 760 623' role='img' aria-label='ถามตามลำดับนี้ คำตอบ “ใช่” ข้อแรกคือกระบวนการที่ต้องใช้'>
      <defs>
        <marker id='select-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        ถามตามลำดับนี้ คำตอบ “ใช่” ข้อแรกคือกระบวนการที่ต้องใช้
      </text>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M328 78H411' markerEnd='url(#select-arrow)' />
        <path d='M176 99.5V141.5' markerEnd='url(#select-arrow)' />
        <path d='M328 164H411' markerEnd='url(#select-arrow)' />
        <path d='M176 185.5V227.5' markerEnd='url(#select-arrow)' />
        <path d='M328 250H411' markerEnd='url(#select-arrow)' />
        <path d='M176 271.5V313.5' markerEnd='url(#select-arrow)' />
        <path d='M328 336H411' markerEnd='url(#select-arrow)' />
        <path d='M176 357.5V399.5' markerEnd='url(#select-arrow)' />
        <path d='M328 422H411' markerEnd='url(#select-arrow)' />
        <path d='M176 443.5V481' markerEnd='url(#select-arrow)' />
      </g>
      <g>
        {ask(24, 56.5, 304, 43)}
        <text x='176' y='82' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ต้องซ่อมทันทีโดยไม่รอวางแผนไหม?
        </text>
      </g>
      <g>
        {box(412, 52, 324, 52, false)}
        <text x='428' y='73.5' fontSize='12.5' fontWeight='600' fill={ink}>
          ซ่อมฉุกเฉิน (Emergency)
        </text>
        <text x='428' y='90.5' fontSize='11.5' fill={quiet}>
          ทำให้ปลอดภัยก่อน แล้วซ่อม บันทึกย้อนหลังได้
        </text>
      </g>
      <g>
        {ask(24, 142.5, 304, 43)}
        <text x='176' y='168' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          เป็นการตรวจสอบเครื่องมือวัดไหม?
        </text>
      </g>
      <g>
        {box(412, 138, 324, 52, false)}
        <text x='428' y='159.5' fontSize='12.5' fontWeight='600' fill={ink}>
          สอบเทียบเครื่องมือวัด (Calibration)
        </text>
        <text x='428' y='176.5' fontSize='11.5' fill={quiet}>
          ผลผ่านหรือไม่ผ่านบันทึกใน Inspection Lot
        </text>
      </g>
      <g>
        {ask(24, 228.5, 304, 43)}
        <text x='176' y='254' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ถอดอะไหล่ไปซ่อมแล้วคืนคลังไหม?
        </text>
      </g>
      <g>
        {box(412, 224, 324, 52, false)}
        <text x='428' y='245.5' fontSize='12.5' fontWeight='600' fill={ink}>
          ซ่อมคืนสภาพอะไหล่หมุนเวียน (Refurbishment)
        </text>
        <text x='428' y='262.5' fontSize='11.5' fill={quiet}>
          เบิกของเสีย รับคืนของซ่อมแล้ว
        </text>
      </g>
      <g>
        {ask(24, 314.5, 304, 43)}
        <text x='176' y='340' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ต้องหยุดผลิตและรวมหลายงานไหม?
        </text>
      </g>
      <g>
        {box(412, 310, 324, 52, false)}
        <text x='428' y='331.5' fontSize='12.5' fontWeight='600' fill={ink}>
          หยุดซ่อมใหญ่ (Shutdown)
        </text>
        <text x='428' y='348.5' fontSize='11.5' fill={quiet}>
          ผูกทุกใบสั่งงานไว้กับ Revision เดียว
        </text>
      </g>
      <g>
        {ask(24, 400.5, 304, 43)}
        <text x='176' y='426' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          เป็นงานที่ถึงรอบของแผน PM ไหม?
        </text>
      </g>
      <g>
        {box(412, 396, 324, 52, false)}
        <text x='428' y='417.5' fontSize='12.5' fontWeight='600' fill={ink}>
          งาน PM ตามรอบ (Preventive)
        </text>
        <text x='428' y='434.5' fontSize='11.5' fill={quiet}>
          อยู่ในบท 3
        </text>
      </g>
      <g>
        {box(24, 482, 304, 69, true)}
        <text x='176' y='503.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ซ่อมแบบวางแผนล่วงหน้า
        </text>
        <text x='176' y='520.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          Planned Corrective
        </text>
        <text x='176' y='537.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          งานที่รอได้ ใช้เส้นทางมาตรฐานในบท 2
        </text>
      </g>
      <text x='367' y='71' textAnchor='middle' fontSize='11.5' fill={quiet}>
        ใช่
      </text>
      <text x='185' y='124' fontSize='11.5' fill={quiet}>
        ไม่ใช่
      </text>
      <text x='367' y='157' textAnchor='middle' fontSize='11.5' fill={quiet}>
        ใช่
      </text>
      <text x='185' y='210' fontSize='11.5' fill={quiet}>
        ไม่ใช่
      </text>
      <text x='367' y='243' textAnchor='middle' fontSize='11.5' fill={quiet}>
        ใช่
      </text>
      <text x='185' y='296' fontSize='11.5' fill={quiet}>
        ไม่ใช่
      </text>
      <text x='367' y='329' textAnchor='middle' fontSize='11.5' fill={quiet}>
        ใช่
      </text>
      <text x='185' y='382' fontSize='11.5' fill={quiet}>
        ไม่ใช่
      </text>
      <text x='367' y='415' textAnchor='middle' fontSize='11.5' fill={quiet}>
        ใช่
      </text>
      <text x='185' y='465.8' fontSize='11.5' fill={quiet}>
        ไม่ใช่
      </text>
      <text x='24' y='579' fontSize='11.5' fill={quiet}>
        ทุกกระบวนการใช้ผู้รับเหมาได้ โดยเพิ่มขั้นตอนงานจ้างในใบสั่งงาน
      </text>
      <text x='24' y='597' fontSize='11.5' fill={quiet}>
        ยกเว้นส่งอะไหล่ในคลังออกไปซ่อมข้างนอก ต้องใช้งานจ้างแบบ Subcontracting
      </text>
    </svg>
  );
};
