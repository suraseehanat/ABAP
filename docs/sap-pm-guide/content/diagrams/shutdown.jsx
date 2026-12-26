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
  return (
    <svg viewBox='0 0 760 410' role='img' aria-label='Revision รวมงานจากหลายแหล่งไว้ในช่วงหยุดเดียว'>
      <defs>
        <marker id='shut-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        Revision รวมงานจากหลายแหล่งไว้ในช่วงหยุดเดียว
      </text>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M224 137H258V221' />
        <path d='M224 221H289' markerEnd='url(#shut-arrow)' />
        <path d='M224 305H258V221' />
        <path d='M470 221H511V86H551' markerEnd='url(#shut-arrow)' />
        <path d='M644 116V139' markerEnd='url(#shut-arrow)' />
        <path d='M644 200V223' markerEnd='url(#shut-arrow)' />
        <path d='M644 302V325' markerEnd='url(#shut-arrow)' />
      </g>
      <g>
        {box(24, 107, 200, 60, false)}
        <text x='124' y='132.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          งานซ่อมที่รอหยุดเครื่อง
        </text>
        <text x='124' y='151.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          มาจากใบแจ้งซ่อม
        </text>
      </g>
      <g>
        {box(24, 191, 200, 60, false)}
        <text x='124' y='216.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          งาน PM ที่ถึงรอบ
        </text>
        <text x='124' y='235.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          มาจากแผน PM
        </text>
      </g>
      <g>
        {box(24, 275, 200, 60, false)}
        <text x='124' y='300.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          งานจ้างและงานปรับปรุง
        </text>
        <text x='124' y='319.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ผู้วางแผนเปิดใบเอง
        </text>
      </g>
      <g>
        {box(290, 171, 180, 100, true)}
        <text x='380' y='207' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          Revision SD2027
        </text>
        <text x='380' y='226' textAnchor='middle' fontSize='11.5' fill={ink}>
          10–14 พ.ค. 2027
        </text>
        <text x='380' y='245' textAnchor='middle' fontSize='11.5' fill={ink}>
          ช่วงหยุดซ่อมใหญ่
        </text>
      </g>
      <g>
        {box(552, 56, 184, 60, false)}
        <text x='644' y='81.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ระบบย้ายวันที่
        </text>
        <text x='644' y='100.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ทุกใบมาอยู่ในช่วงหยุดเครื่อง
        </text>
      </g>
      <g>
        {box(552, 140, 184, 60, false)}
        <text x='644' y='165.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ตรวจ แล้วปล่อยงาน
        </text>
        <text x='644' y='184.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          อะไหล่ คน และงานจ้าง
        </text>
      </g>
      <g>
        {box(552, 224, 184, 78, false)}
        <text x='644' y='249' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ทำงานและปิดทุกใบ
        </text>
        <text x='644' y='268' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ใบสั่งงานเป็น TECO
        </text>
        <text x='644' y='287' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ใบแจ้งซ่อมเป็น NOCO
        </text>
      </g>
      <g>
        {box(552, 326, 184, 60, false)}
        <text x='644' y='351.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ปิด Revision
        </text>
        <text x='644' y='370.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ใส่วันที่จบจริง
        </text>
      </g>
    </svg>
  );
};
