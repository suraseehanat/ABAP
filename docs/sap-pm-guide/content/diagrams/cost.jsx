export default () => {
  const edge = 'var(--cds-chart-axis)',
    rule = 'var(--cds-chart-grid)',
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
  return (
    <svg viewBox='0 0 760 356' role='img' aria-label='ต้นทุนทุกก้อนมารวมที่ใบสั่งงาน แล้วโอนออกจนเหลือศูนย์'>
      <defs>
        <marker id='cost-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        ต้นทุนทุกก้อนมารวมที่ใบสั่งงาน แล้วโอนออกจนเหลือศูนย์
      </text>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M256 93H288V179' />
        <path d='M256 179H320' markerEnd='url(#cost-arrow)' />
        <path d='M256 265H288V179' />
        <path d='M491 179H575' markerEnd='url(#cost-arrow)' />
      </g>
      <g>
        {box(24, 62, 232, 62, false)}
        <text x='38' y='88' fontSize='12.5' fontWeight='600' fill={ink}>
          อะไหล่จากคลัง
        </text>
        <text x='38' y='108' fontSize='11.5' fill={quiet}>
          เบิกด้วย Movement 261
        </text>
        <text x='242' y='88' textAnchor='end' fontSize='13' fontWeight='600' fill={ink}>
          8,500
        </text>
      </g>
      <g>
        {box(24, 148, 232, 62, false)}
        <text x='38' y='174' fontSize='12.5' fontWeight='600' fill={ink}>
          ชั่วโมงช่าง
        </text>
        <text x='38' y='194' fontSize='11.5' fill={quiet}>
          6 ชม. × 350 บาท
        </text>
        <text x='242' y='174' textAnchor='end' fontSize='13' fontWeight='600' fill={ink}>
          2,100
        </text>
      </g>
      <g>
        {box(24, 234, 232, 62, false)}
        <text x='38' y='260' fontSize='12.5' fontWeight='600' fill={ink}>
          งานจ้างภายนอก
        </text>
        <text x='38' y='280' fontSize='11.5' fill={quiet}>
          รับงานตามใบสั่งซื้อ
        </text>
        <text x='242' y='260' textAnchor='end' fontSize='13' fontWeight='600' fill={ink}>
          4,000
        </text>
      </g>
      <g>
        {box(321, 134, 170, 90, true)}
        <text x='406' y='164' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          ใบสั่งงาน
        </text>
        <text x='406' y='186' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          รวม 14,600 บาท
        </text>
        <text x='406' y='207' textAnchor='middle' fontSize='11.5' fill={ink}>
          หลังโอนเหลือ 0
        </text>
      </g>
      <text x='533' y='169' textAnchor='middle' fontSize='11.5' fill={quiet}>
        Settlement
      </text>
      <g>
        {box(576, 134, 160, 90, false)}
        <text x='656' y='164' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          Cost Center
        </text>
        <text x='656' y='186' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          รับ 14,600 บาท
        </text>
        <text x='656' y='207' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ของเครื่องที่ซ่อม
        </text>
      </g>
      <text x='24' y='336' fontSize='11.5' fill={quiet}>
        ผู้รับต้นทุนเป็น Asset, Project (WBS) หรือ Order อื่นก็ได้ ตาม Settlement Rule
      </text>
    </svg>
  );
};
