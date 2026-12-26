export default () => {
  const edge = 'var(--cds-chart-axis)',
    accent = 'var(--cds-chart-categorical-1)',
    ink = 'var(--cds-text-primary)',
    quiet = 'var(--cds-text-secondary)',
    tint = 'var(--cds-chart-reference-tint)',
    card = 'var(--cds-surface-1)';
  const box = (x, y, w, h, main) => (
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
  );
  return (
    <svg viewBox='0 0 760 516' role='img' aria-label='งานเข้าสองทางหลัก ต้นทุนรวมที่ใบสั่งงาน อาการและสาเหตุอยู่ในใบแจ้งซ่อม' fontSize='13'>
      <defs>
        <marker id='ov-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        งานเข้าสองทางหลัก ต้นทุนรวมที่ใบสั่งงาน อาการและสาเหตุอยู่ในใบแจ้งซ่อม
      </text>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M232 98H284' markerEnd='url(#ov-arrow)' />
        <path d='M232 210H284' markerEnd='url(#ov-arrow)' />
        <path d='M484 98H536' markerEnd='url(#ov-arrow)' />
        <path d='M484 210H536' markerEnd='url(#ov-arrow)' />
        <path d='M332 304V250' markerEnd='url(#ov-arrow)' />
        <path d='M436 304V250' markerEnd='url(#ov-arrow)' />
        <path d='M636 248V388H128V250' strokeDasharray='5 4' markerEnd='url(#ov-arrow)' />
      </g>
      <g>
        {box(24, 56, 208, 84, false)}
        <text x='40' y='80' fontWeight='600' fill={ink}>
          ใบแจ้งซ่อม (บท 2)
        </text>
        <text x='40' y='100' fontSize='11.5' fill={quiet}>
          Notification
        </text>
        <text x='40' y='122' fontSize='11.5' fill={ink}>
          เครื่องเสีย หรือขอให้ตรวจ
        </text>
      </g>
      <g>
        {box(24, 164, 208, 84, false)}
        <text x='40' y='188' fontWeight='600' fill={ink}>
          แผน PM (บท 3)
        </text>
        <text x='40' y='208' fontSize='11.5' fill={quiet}>
          Maintenance Plan
        </text>
        <text x='40' y='230' fontSize='11.5' fill={ink}>
          ครบรอบเวลา หรือครบค่ามิเตอร์
        </text>
      </g>
      <g>
        {box(284, 56, 200, 192, true)}
        <text x='384' y='88' textAnchor='middle' fontSize='15' fontWeight='600' fill={ink}>
          ใบสั่งงาน (บท 2)
        </text>
        <text x='384' y='108' textAnchor='middle' fontSize='11.5' fill={quiet}>
          Maintenance Order
        </text>
        <text x='384' y='146' textAnchor='middle' fill={ink}>
          งานที่ต้องทำและผู้ทำ
        </text>
        <text x='384' y='172' textAnchor='middle' fill={ink}>
          อะไหล่และงานจ้าง
        </text>
        <text x='384' y='198' textAnchor='middle' fill={ink}>
          ต้นทุนแผนเทียบต้นทุนจริง
        </text>
        <text x='384' y='224' textAnchor='middle' fill={ink}>
          สถานะตั้งแต่เปิดจนปิด
        </text>
      </g>
      <g>
        {box(536, 56, 200, 84, false)}
        <text x='552' y='80' fontWeight='600' fill={ink}>
          ต้นทุนมีเจ้าของ
        </text>
        <text x='552' y='100' fontSize='11.5' fill={quiet}>
          Settlement
        </text>
        <text x='552' y='122' fontSize='11.5' fill={ink}>
          โอนเข้า Cost Center ที่ใช้เครื่อง
        </text>
      </g>
      <g>
        {box(536, 164, 200, 84, false)}
        <text x='552' y='188' fontWeight='600' fill={ink}>
          เครื่องมีประวัติ
        </text>
        <text x='552' y='208' fontSize='11.5' fill={quiet}>
          Maintenance History
        </text>
        <text x='552' y='230' fontSize='11.5' fill={ink}>
          อาการและสาเหตุจากใบแจ้งซ่อม
        </text>
      </g>
      <g>
        {box(228, 304, 148, 52, false)}
        <text x='302' y='326' textAnchor='middle' fontWeight='600' fill={ink}>
          คลังและจัดซื้อ
        </text>
        <text x='302' y='345' textAnchor='middle' fontSize='11.5' fill={quiet}>
          อะไหล่ งานจ้าง
        </text>
      </g>
      <g>
        {box(392, 304, 148, 52, false)}
        <text x='466' y='326' textAnchor='middle' fontWeight='600' fill={ink}>
          ช่างซ่อมบำรุง
        </text>
        <text x='466' y='345' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ชั่วโมงทำงานจริง
        </text>
      </g>
      <text x='382' y='380' textAnchor='middle' fontSize='11.5' fill={quiet}>
        ใช้ประวัติปรับรอบและเนื้องานของแผน PM
      </text>
      <g>
        <rect x='24' y='408' width='712' height='92' rx='8' fill={tint} stroke={edge} strokeWidth='1.25' />
        <text x='40' y='431' fontWeight='600' fill={ink}>
          ข้อมูลพื้นฐาน (บท 1): เอกสารทุกใบข้างบนอ้างอิงข้อมูลชุดนี้
        </text>
        <rect x='40' y='442' width='332' height='46' rx='6' fill={card} stroke={edge} />
        <text x='54' y='461' fontSize='11.5' fontWeight='600' fill={ink}>
          โครงสร้างองค์กร
        </text>
        <text x='54' y='479' fontSize='11.5' fill={quiet}>
          Plant, Planning Plant, Planner Group, Work Center
        </text>
        <rect x='388' y='442' width='332' height='46' rx='6' fill={card} stroke={edge} />
        <text x='402' y='461' fontSize='11.5' fontWeight='600' fill={ink}>
          เครื่องจักร
        </text>
        <text x='402' y='479' fontSize='11.5' fill={quiet}>
          Functional Location, Equipment, BOM
        </text>
      </g>
    </svg>
  );
};
