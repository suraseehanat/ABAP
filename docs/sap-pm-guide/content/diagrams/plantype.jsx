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
    <svg viewBox='0 0 760 312' role='img' aria-label='ตอบสองคำถามก็รู้ว่าต้องใช้แผน PM แบบไหน'>
      <defs>
        <marker id='plantype-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        ตอบสองคำถามก็รู้ว่าต้องใช้แผน PM แบบไหน
      </text>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M328 82H411' markerEnd='url(#plantype-arrow)' />
        <path d='M176 112V145' markerEnd='url(#plantype-arrow)' />
        <path d='M328 176H411' markerEnd='url(#plantype-arrow)' />
        <path d='M176 206V239' markerEnd='url(#plantype-arrow)' />
      </g>
      <g>
        {ask(24, 52, 304, 60)}
        <text x='176' y='77.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ต้องนับด้วยหน่วยต่างชนิดพร้อมกันไหม?
        </text>
        <text x='176' y='94.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          เช่น ทุก 500 ชั่วโมง หรือทุก 6 เดือน
        </text>
      </g>
      <g>
        {box(412, 56, 324, 52, false)}
        <text x='428' y='77.5' fontSize='12.5' fontWeight='600' fill={ink}>
          Multiple Counter Plan
        </text>
        <text x='428' y='94.5' fontSize='11.5' fill={quiet}>
          แบบ OR ถึงเงื่อนไขไหนก่อนก็เปิดงาน สร้างด้วย IP43
        </text>
      </g>
      <g>
        {ask(24, 146, 304, 60)}
        <text x='176' y='171.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          งานแต่ละรอบต่างกันไหม?
        </text>
        <text x='176' y='188.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          เช่น รายเดือนอัดจาระบี รายปีเปลี่ยนซีล
        </text>
      </g>
      <g>
        {box(412, 150, 324, 52, false)}
        <text x='428' y='171.5' fontSize='12.5' fontWeight='600' fill={ink}>
          Strategy Plan
        </text>
        <text x='428' y='188.5' fontSize='11.5' fill={quiet}>
          หลายรอบในแผนเดียว ใช้ Strategy และ IP42
        </text>
      </g>
      <g>
        {box(24, 240, 304, 52, true)}
        <text x='176' y='261.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          Single Cycle Plan
        </text>
        <text x='176' y='278.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          รอบเดียว งานเดิมทุกครั้ง สร้างด้วย IP41
        </text>
      </g>
      <text x='367' y='75' textAnchor='middle' fontSize='11.5' fill={quiet}>
        ใช่
      </text>
      <text x='185' y='132' fontSize='11.5' fill={quiet}>
        ไม่ใช่
      </text>
      <text x='367' y='169' textAnchor='middle' fontSize='11.5' fill={quiet}>
        ใช่
      </text>
      <text x='185' y='226' fontSize='11.5' fill={quiet}>
        ไม่ใช่
      </text>
    </svg>
  );
};
