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
    <svg viewBox='0 0 760 394' role='img' aria-label='แผน PM หนึ่งแผนตอบสามคำถาม แล้วระบบเปิดใบสั่งงานให้เอง'>
      <defs>
        <marker id='blocks-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        แผน PM หนึ่งแผนตอบสามคำถาม แล้วระบบเปิดใบสั่งงานให้เอง
      </text>
      <g>
        {box(284, 56, 200, 266, true)}
        <text x='384' y='92' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          Maintenance Plan
        </text>
        <text x='384' y='112' textAnchor='middle' fontSize='11.5' fill={ink}>
          รอบและกติกาการเปิดงาน
        </text>
      </g>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M224 94H283' markerEnd='url(#blocks-arrow)' />
        <path d='M224 188H299' markerEnd='url(#blocks-arrow)' />
        <path d='M224 282H299' markerEnd='url(#blocks-arrow)' />
        <path d='M644 125V156' markerEnd='url(#blocks-arrow)' />
        <path d='M644 219V250' markerEnd='url(#blocks-arrow)' />
        <path d='M484 94H551' markerEnd='url(#blocks-arrow)' />
        <path d='M644 313V356H384V323' strokeDasharray='5 4' markerEnd='url(#blocks-arrow)' />
      </g>
      <g>
        {box(24, 56, 200, 76, false)}
        <text x='38' y='78' fontSize='11.5' fill={quiet}>
          เมื่อไร
        </text>
        <text x='38' y='98' fontSize='12.5' fontWeight='600' fill={ink}>
          รอบ (Cycle) หรือ Strategy
        </text>
        <text x='38' y='117' fontSize='11.5' fill={quiet}>
          Strategy ใช้เฉพาะแผน IP42
        </text>
      </g>
      <g>
        {box(24, 150, 200, 76, false)}
        <text x='38' y='172' fontSize='11.5' fill={quiet}>
          ที่เครื่องไหน
        </text>
        <text x='38' y='192' fontSize='12.5' fontWeight='600' fill={ink}>
          Equipment หรือ
        </text>
        <text x='38' y='211' fontSize='12.5' fontWeight='600' fill={ink}>
          Functional Location
        </text>
      </g>
      <g>
        {box(24, 244, 200, 76, false)}
        <text x='38' y='266' fontSize='11.5' fill={quiet}>
          ทำอะไร
        </text>
        <text x='38' y='286' fontSize='12.5' fontWeight='600' fill={ink}>
          Task List
        </text>
        <text x='38' y='305' fontSize='11.5' fill={quiet}>
          ขั้นตอน ชั่วโมงคน อะไหล่
        </text>
      </g>
      <g>
        {box(300, 164, 168, 142, false)}
        <text x='384' y='226' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          Maintenance Item
        </text>
        <text x='384' y='247' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ผูกเครื่องเข้ากับ
        </text>
        <text x='384' y='264' textAnchor='middle' fontSize='11.5' fill={quiet}>
          งานที่ต้องทำ
        </text>
      </g>
      <g>
        {box(552, 63, 184, 62, false)}
        <text x='644' y='89' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          Maintenance Call
        </text>
        <text x='644' y='109' textAnchor='middle' fontSize='11.5' fill={quiet}>
          นัดแต่ละรอบ มีวันครบกำหนด
        </text>
      </g>
      <g>
        {box(552, 157, 184, 62, false)}
        <text x='644' y='183' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ใบสั่งงาน
        </text>
        <text x='644' y='203' textAnchor='middle' fontSize='11.5' fill={quiet}>
          งานเบื้องหลังเปิดให้เมื่อใกล้ถึงวัน
        </text>
      </g>
      <g>
        {box(552, 251, 184, 62, false)}
        <text x='644' y='277' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ปิดงาน
        </text>
        <text x='644' y='297' textAnchor='middle' fontSize='11.5' fill={quiet}>
          บันทึกวันที่เสร็จจริง
        </text>
      </g>
      <text x='516' y='85' textAnchor='middle' fontSize='11.5' fill={quiet}>
        กด Start
      </text>
      <text x='516' y='110' textAnchor='middle' fontSize='11.5' fill={quiet}>
        ใน IP10
      </text>
      <text x='514' y='376' textAnchor='middle' fontSize='11.5' fill={quiet}>
        วันที่เสร็จจริงมีผลกับรอบถัดไป
      </text>
    </svg>
  );
};
