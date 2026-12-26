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
    <svg viewBox='0 0 760 280' role='img' aria-label='งานที่รอได้ไหลผ่านคิวสี่ช่อง ค้างช่องไหนให้แก้ที่ช่องนั้น'>
      <defs>
        <marker id='queue-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        งานที่รอได้ไหลผ่านคิวสี่ช่อง ค้างช่องไหนให้แก้ที่ช่องนั้น
      </text>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M157 111H216' markerEnd='url(#queue-arrow)' />
        <path d='M350 111H409' markerEnd='url(#queue-arrow)' />
        <path d='M543 111H602' markerEnd='url(#queue-arrow)' />
      </g>
      <line x1='24' x2='736' y1='184' y2='184' stroke={rule} />
      <g>
        {box(24, 74, 133, 74, false)}
        <text x='90.5' y='97.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          รอวางแผน
        </text>
        <text x='90.5' y='116' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ใบแจ้งซ่อม
        </text>
        <text x='90.5' y='133.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ที่ยังไม่มีใบสั่งงาน
        </text>
      </g>
      <text x='24' y='210' fontSize='11.5' fill={quiet}>
        มักค้างเพราะ
      </text>
      <text x='24' y='232' fontSize='11.5' fill={ink}>
        อาการไม่ชัด
      </text>
      <text x='24' y='250' fontSize='11.5' fill={ink}>
        ต้องไปดูหน้างานก่อน
      </text>
      <g>
        {box(217, 74, 133, 74, false)}
        <text x='283.5' y='97.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          รอของหรือรอคน
        </text>
        <text x='283.5' y='116' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ใบสั่งงาน
        </text>
        <text x='283.5' y='133.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          สถานะ CRTD
        </text>
      </g>
      <text x='217' y='210' fontSize='11.5' fill={quiet}>
        มักค้างเพราะ
      </text>
      <text x='217' y='232' fontSize='11.5' fill={ink}>
        อะไหล่ขาด หรือฝ่ายผลิต
      </text>
      <text x='217' y='250' fontSize='11.5' fill={ink}>
        ยังไม่ให้หยุดเครื่อง
      </text>
      <g>
        {box(410, 74, 133, 74, true)}
        <text x='476.5' y='97.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          พร้อมลงมือ
        </text>
        <text x='476.5' y='116' textAnchor='middle' fontSize='11.5' fill={ink}>
          ใบสั่งงาน
        </text>
        <text x='476.5' y='133.5' textAnchor='middle' fontSize='11.5' fill={ink}>
          สถานะ REL
        </text>
      </g>
      <text x='410' y='210' fontSize='11.5' fill={quiet}>
        มักค้างเพราะ
      </text>
      <text x='410' y='232' fontSize='11.5' fill={ink}>
        ของที่สั่งซื้อยังไม่มา
      </text>
      <text x='410' y='250' fontSize='11.5' fill={ink}>
        หรือช่างไปงานฉุกเฉิน
      </text>
      <g>
        {box(603, 74, 133, 74, false)}
        <text x='669.5' y='97.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          รอปิดงาน
        </text>
        <text x='669.5' y='116' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ใบสั่งงาน
        </text>
        <text x='669.5' y='133.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          สถานะ CNF
        </text>
      </g>
      <text x='603' y='210' fontSize='11.5' fill={quiet}>
        มักค้างเพราะ
      </text>
      <text x='603' y='232' fontSize='11.5' fill={ink}>
        ยังไม่ตรวจรับงานจ้าง
      </text>
      <text x='603' y='250' fontSize='11.5' fill={ink}>
        หรือไม่มีรหัสสาเหตุ
      </text>
      <text x='187' y='102' textAnchor='middle' fontSize='11.5' fill={quiet}>
        เปิดใบ
      </text>
      <text x='380' y='102' textAnchor='middle' fontSize='11.5' fill={quiet}>
        ปล่อยงาน
      </text>
      <text x='573' y='102' textAnchor='middle' fontSize='11.5' fill={quiet}>
        บันทึกครบ
      </text>
    </svg>
  );
};
