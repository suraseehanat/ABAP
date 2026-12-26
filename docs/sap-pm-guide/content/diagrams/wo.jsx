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
  const ask = (x, y, w, h) => (
    <polygon
      points={`${x},${y + h / 2} ${x + 12},${y} ${x + w - 12},${y} ${x + w},${y + h / 2} ${x + w - 12},${y + h} ${x + 12},${y + h}`}
      fill={card}
      stroke={edge}
      strokeWidth='1.25'
    />
  );
  return (
    <svg viewBox='0 0 760 894' role='img' aria-label='งานผ่านห้าขั้นและหลายมือ แต่ทุกขั้นหลังแจ้งซ่อมผูกกับใบสั่งงานใบเดียว'>
      <defs>
        <marker id='wo-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        งานผ่านห้าขั้นและหลายมือ แต่ทุกขั้นหลังแจ้งซ่อมผูกกับใบสั่งงานใบเดียว
      </text>
      <rect x='24' y='48' width='712' height='44' rx='6' fill='var(--cds-chart-reference-tint)' />
      <g>
        <text x='95.2' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ผู้แจ้งซ่อม
        </text>
        <text x='95.2' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          ฝ่ายผลิต
        </text>
      </g>
      <g>
        <line x1='166.4' x2='166.4' y1='48' y2='880' stroke={rule} />
        <text x='237.6' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ผู้วางแผน
        </text>
        <text x='237.6' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          และหัวหน้างานซ่อม
        </text>
      </g>
      <g>
        <line x1='308.8' x2='308.8' y1='48' y2='880' stroke={rule} />
        <text x='380' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ช่าง
        </text>
        <text x='380' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          Technician
        </text>
      </g>
      <g>
        <line x1='451.2' x2='451.2' y1='48' y2='880' stroke={rule} />
        <text x='522.4' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          คลังและจัดซื้อ
        </text>
        <text x='522.4' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          MM
        </text>
      </g>
      <g>
        <line x1='593.6' x2='593.6' y1='48' y2='880' stroke={rule} />
        <text x='664.8' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          บัญชีต้นทุน
        </text>
        <text x='664.8' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          Controlling
        </text>
      </g>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M155.4 146.5H176.4' markerEnd='url(#wo-arrow)' />
        <path d='M237.6 168V216' markerEnd='url(#wo-arrow)' />
        <path d='M197.4 168V205.5H95.2V224.5' markerEnd='url(#wo-arrow)' />
        <path d='M237.6 303V338' markerEnd='url(#wo-arrow)' />
        <path d='M297.8 260H522.4V338' strokeDasharray='5 4' markerEnd='url(#wo-arrow)' />
        <path d='M297.8 365H461.2' markerEnd='url(#wo-arrow)' />
        <path d='M237.6 391V421H380V440' markerEnd='url(#wo-arrow)' />
        <path d='M522.4 391V431.5' markerEnd='url(#wo-arrow)' />
        <path d='M462.2 467H441.2' markerEnd='url(#wo-arrow)' />
        <path d='M380 493V528' markerEnd='url(#wo-arrow)' />
        <path d='M380 598V618H237.6V633' markerEnd='url(#wo-arrow)' />
        <path d='M237.6 686V706H664.8V721' markerEnd='url(#wo-arrow)' />
        <path d='M664.8 774V794H237.6V809' markerEnd='url(#wo-arrow)' />
      </g>
      <g>
        {box(35, 112, 120.4, 69, false)}
        <text x='95.2' y='133.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          1 แจ้งซ่อม
        </text>
        <text x='95.2' y='150.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          เครื่อง อาการ
        </text>
        <text x='95.2' y='167.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          IW21
        </text>
      </g>
      <g>
        {ask(177.4, 125, 120.4, 43)}
        <text x='237.6' y='150.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ต้องซ่อมไหม?
        </text>
      </g>
      <g>
        {box(35, 225.5, 120.4, 69, false)}
        <text x='95.2' y='247' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          รับทราบผล
        </text>
        <text x='95.2' y='264' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ไม่ต้องซ่อม: NOCO
        </text>
        <text x='95.2' y='281' textAnchor='middle' fontSize='11.5' fill={quiet}>
          เลื่อนไว้ก่อน: NOPO
        </text>
      </g>
      <g>
        {box(177.4, 217, 120.4, 86, true)}
        <text x='237.6' y='238.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          2 วางแผน
        </text>
        <text x='237.6' y='255.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          เปิดใบสั่งงาน (CRTD)
        </text>
        <text x='237.6' y='272.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          งาน คน อะไหล่ วันที่
        </text>
        <text x='237.6' y='289.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          IW22 แล้ว IW32
        </text>
      </g>
      <g>
        {box(177.4, 339, 120.4, 52, false)}
        <text x='237.6' y='360.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          3 ปล่อยงาน
        </text>
        <text x='237.6' y='377.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          สถานะ REL
        </text>
      </g>
      <g>
        {box(462.2, 339, 120.4, 52, false)}
        <text x='522.4' y='360.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          จัดของตามใบจอง
        </text>
        <text x='522.4' y='377.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          หรือสั่งซื้อ
        </text>
      </g>
      <g>
        {box(462.2, 432.5, 120.4, 69, false)}
        <text x='522.4' y='454' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          จ่ายอะไหล่ (MIGO)
        </text>
        <text x='522.4' y='471' textAnchor='middle' fontSize='11.5' fill={quiet}>
          เบิกจากคลัง: 261
        </text>
        <text x='522.4' y='488' textAnchor='middle' fontSize='11.5' fill={quiet}>
          รับของที่ซื้อ: 101
        </text>
      </g>
      <g>
        {box(319.8, 441, 120.4, 52, false)}
        <text x='380' y='462.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          4 ลงมือซ่อม
        </text>
        <text x='380' y='479.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ตามใบสั่งงาน
        </text>
      </g>
      <g>
        {box(319.8, 529, 120.4, 69, false)}
        <text x='380' y='550.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          บันทึกผล
        </text>
        <text x='380' y='567.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ชั่วโมง อาการ สาเหตุ
        </text>
        <text x='380' y='584.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          IW41, IW22
        </text>
      </g>
      <g>
        {box(177.4, 634, 120.4, 52, false)}
        <text x='237.6' y='655.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          5 ปิดทางเทคนิค
        </text>
        <text x='237.6' y='672.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          สถานะ TECO
        </text>
      </g>
      <g>
        {box(604.6, 722, 120.4, 52, false)}
        <text x='664.8' y='743.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          โอนต้นทุน
        </text>
        <text x='664.8' y='760.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          KO88
        </text>
      </g>
      <g>
        {box(177.4, 810, 120.4, 52, false)}
        <text x='237.6' y='831.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ปิดทางธุรกิจ
        </text>
        <text x='237.6' y='848.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          สถานะ CLSD
        </text>
      </g>
      <text x='245.6' y='196.5' textAnchor='start' fontSize='11.5' fill={quiet}>
        ต้องซ่อม
      </text>
      <text x='99.2' y='199.5' textAnchor='start' fontSize='11.5' fill={quiet}>
        ไม่ซ่อมตอนนี้
      </text>
      <text x='319.8' y='252' textAnchor='start' fontSize='11.5' fill={quiet}>
        อะไหล่ที่ต้องรอนาน
      </text>
      <text x='319.8' y='276' textAnchor='start' fontSize='11.5' fill={quiet}>
        ขอซื้อได้ก่อนปล่อยงาน
      </text>
      <text x='380' y='358' textAnchor='middle' fontSize='11.5' fill={quiet}>
        ถ้าใช้อะไหล่
      </text>
      <text x='243.6' y='414' textAnchor='start' fontSize='11.5' fill={quiet}>
        ถ้าไม่ใช้อะไหล่
      </text>
    </svg>
  );
};
