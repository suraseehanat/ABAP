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
    <svg viewBox='0 0 760 591' role='img' aria-label='งานจ้างเริ่มและจบที่ใบสั่งงาน แม้คนทำอยู่นอกบริษัท'>
      <defs>
        <marker id='external-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        งานจ้างเริ่มและจบที่ใบสั่งงาน แม้คนทำอยู่นอกบริษัท
      </text>
      <rect x='24' y='48' width='712' height='44' rx='6' fill='var(--cds-chart-reference-tint)' />
      <g>
        <text x='95.2' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ผู้วางแผน
        </text>
        <text x='95.2' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          และหัวหน้างานซ่อม
        </text>
      </g>
      <g>
        <line x1='166.4' x2='166.4' y1='48' y2='577' stroke={rule} />
        <text x='237.6' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          จัดซื้อ
        </text>
        <text x='237.6' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          Purchasing
        </text>
      </g>
      <g>
        <line x1='308.8' x2='308.8' y1='48' y2='577' stroke={rule} />
        <text x='380' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ผู้รับเหมา
        </text>
        <text x='380' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          Supplier
        </text>
      </g>
      <g>
        <line x1='451.2' x2='451.2' y1='48' y2='577' stroke={rule} />
        <text x='522.4' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ผู้ตรวจรับงาน
        </text>
        <text x='522.4' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          Service receiver
        </text>
      </g>
      <g>
        <line x1='593.6' x2='593.6' y1='48' y2='577' stroke={rule} />
        <text x='664.8' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          บัญชีเจ้าหนี้
        </text>
        <text x='664.8' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          Accounts Payable
        </text>
      </g>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M95.2 181V214' markerEnd='url(#external-arrow)' />
        <path d='M158.4 241H173.4' markerEnd='url(#external-arrow)' />
        <path d='M237.6 267V300' markerEnd='url(#external-arrow)' />
        <path d='M300.8 327H315.8' markerEnd='url(#external-arrow)' />
        <path d='M380 353V371H522.4V386' markerEnd='url(#external-arrow)' />
        <path d='M459.2 421.5H159.4' markerEnd='url(#external-arrow)' />
        <path d='M522.4 456V474H664.8V489' markerEnd='url(#external-arrow)' />
        <path d='M95.2 447.5V497.5' markerEnd='url(#external-arrow)' />
      </g>
      <g>
        {box(32, 112, 126.4, 69, true)}
        <text x='95.2' y='133.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ใส่ขั้นตอนงานจ้าง
        </text>
        <text x='95.2' y='150.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ในใบสั่งงาน
        </text>
        <text x='95.2' y='167.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          Control Key PM03
        </text>
      </g>
      <g>
        {box(32, 215, 126.4, 52, false)}
        <text x='95.2' y='236.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ปล่อยงาน
        </text>
        <text x='95.2' y='253.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          สถานะ REL
        </text>
      </g>
      <g>
        {box(174.4, 215, 126.4, 52, false)}
        <text x='237.6' y='236.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ใบขอซื้อ (PR)
        </text>
        <text x='237.6' y='253.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ระบบสร้างให้
        </text>
      </g>
      <g>
        {box(174.4, 301, 126.4, 52, false)}
        <text x='237.6' y='322.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ใบสั่งซื้อ (PO)
        </text>
        <text x='237.6' y='339.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ME21N
        </text>
      </g>
      <g>
        {box(316.8, 301, 126.4, 52, false)}
        <text x='380' y='322.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          เข้าทำงาน
        </text>
        <text x='380' y='339.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ตามใบสั่งซื้อ
        </text>
      </g>
      <g>
        {box(459.2, 387, 126.4, 69, false)}
        <text x='522.4' y='408.5' textAnchor='middle' fontSize='12' fontWeight='600' fill={ink}>
          ตรวจและอนุมัติรับงาน
        </text>
        <text x='522.4' y='425.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          Service Entry Sheet
        </text>
        <text x='522.4' y='442.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ML81N
        </text>
      </g>
      <g>
        {box(32, 395.5, 126.4, 52, false)}
        <text x='95.2' y='417' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ต้นทุนเข้าใบสั่งงาน
        </text>
        <text x='95.2' y='434' textAnchor='middle' fontSize='11.5' fill={quiet}>
          เมื่ออนุมัติรับงาน
        </text>
      </g>
      <g>
        {box(601.6, 490, 126.4, 69, false)}
        <text x='664.8' y='511.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          บันทึกใบแจ้งหนี้
        </text>
        <text x='664.8' y='528.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          MIRO
        </text>
        <text x='664.8' y='545.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ปรับส่วนต่างในใบสั่งงาน
        </text>
      </g>
      <g>
        {box(32, 498.5, 126.4, 52, false)}
        <text x='95.2' y='520' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ปิดทางเทคนิค
        </text>
        <text x='95.2' y='537' textAnchor='middle' fontSize='11.5' fill={quiet}>
          สถานะ TECO
        </text>
      </g>
    </svg>
  );
};
