export default () => {
  const edge = 'var(--cds-chart-axis)',
    rule = 'var(--cds-chart-grid)',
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
    <svg viewBox='0 0 760 488' role='img' aria-label='อะไหล่ตัวเดิมออกจากคลังในราคาของเสีย แล้วกลับเข้าในราคาของซ่อมแล้ว'>
      <defs>
        <marker id='refurb-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        อะไหล่ตัวเดิมออกจากคลังในราคาของเสีย แล้วกลับเข้าในราคาของซ่อมแล้ว
      </text>
      <rect x='24' y='48' width='712' height='44' rx='6' fill='var(--cds-chart-reference-tint)' />
      <g>
        <text x='113' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ผู้วางแผน
        </text>
        <text x='113' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          และหัวหน้างานซ่อม
        </text>
      </g>
      <g>
        <line x1='202' x2='202' y1='48' y2='474' stroke={rule} />
        <text x='291' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          คลัง
        </text>
        <text x='291' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          Inventory
        </text>
      </g>
      <g>
        <line x1='380' x2='380' y1='48' y2='474' stroke={rule} />
        <text x='469' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          โรงซ่อม
        </text>
        <text x='469' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          Workshop
        </text>
      </g>
      <g>
        <line x1='558' x2='558' y1='48' y2='474' stroke={rule} />
        <text x='647' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          บัญชีต้นทุน
        </text>
        <text x='647' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          Controlling
        </text>
      </g>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M210 138H195' markerEnd='url(#refurb-arrow)' />
        <path d='M113 164V182H291V197' markerEnd='url(#refurb-arrow)' />
        <path d='M372 232.5H387' markerEnd='url(#refurb-arrow)' />
        <path d='M469 258.5V285H291V300' markerEnd='url(#refurb-arrow)' />
        <path d='M291 370V388H113V403' markerEnd='url(#refurb-arrow)' />
        <path d='M194 430H565' markerEnd='url(#refurb-arrow)' />
      </g>
      <g>
        {box(210, 112, 162, 52, false)}
        <text x='291' y='133.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          1 เก็บของเสียเข้าคลัง
        </text>
        <text x='291' y='150.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          สภาพ C3 ชำรุด
        </text>
      </g>
      <g>
        {box(32, 112, 162, 52, true)}
        <text x='113' y='133.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          2 เปิดใบสั่งงาน PM04
        </text>
        <text x='113' y='150.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          IW81 แล้วปล่อยงาน (REL)
        </text>
      </g>
      <g>
        {box(210, 198, 162, 69, false)}
        <text x='291' y='219.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          3 เบิกของเสียออก
        </text>
        <text x='291' y='236.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          Movement 261 สภาพ C3
        </text>
        <text x='291' y='253.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ราคา 1,000 บาท
        </text>
      </g>
      <g>
        {box(388, 206.5, 162, 52, false)}
        <text x='469' y='228' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          4 ซ่อมและบันทึกชั่วโมง
        </text>
        <text x='469' y='245' textAnchor='middle' fontSize='11.5' fill={quiet}>
          IW41
        </text>
      </g>
      <g>
        {box(210, 301, 162, 69, false)}
        <text x='291' y='322.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          5 รับของซ่อมแล้วคืนคลัง
        </text>
        <text x='291' y='339.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          Movement 101 สภาพ C2
        </text>
        <text x='291' y='356.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ราคา 8,000 บาท
        </text>
      </g>
      <g>
        {box(32, 404, 162, 52, false)}
        <text x='113' y='425.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          6 ปิดทางเทคนิค
        </text>
        <text x='113' y='442.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          สถานะ TECO
        </text>
      </g>
      <g>
        {box(566, 404, 162, 52, false)}
        <text x='647' y='425.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          7 โอนต้นทุนเข้าอะไหล่
        </text>
        <text x='647' y='442.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          KO88
        </text>
      </g>
    </svg>
  );
};
