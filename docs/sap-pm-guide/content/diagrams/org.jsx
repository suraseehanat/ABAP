export default () => {
  const edge = 'var(--cds-chart-axis)',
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
    <svg viewBox='0 0 760 560' role='img' aria-label='Plant 1000 วางแผนให้ทั้งสองโรงงาน แต่ช่างและคลังอยู่ในโรงงานของตัวเอง' fontSize='13'>
      <defs>
        <marker id='org-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        Plant 1000 วางแผนให้ทั้งสองโรงงาน แต่ช่างและคลังอยู่ในโรงงานของตัวเอง
      </text>
      <g>
        <rect x='24' y='48' width='712' height='496' rx='10' fill='none' stroke={edge} strokeWidth='1.25' strokeDasharray='5 4' />
        <text x='40' y='71' fontWeight='600' fill={ink}>
          Client
        </text>
        <text x='84' y='71' fontSize='11.5' fill={quiet}>
          หน่วยบนสุดในระบบ SAP ใช้ข้อมูลหลักชุดเดียวกัน
        </text>
      </g>
      <g>
        <rect x='40' y='84' width='680' height='348' rx='8' fill={tint} stroke={edge} strokeWidth='1.25' />
        <text x='56' y='107' fontWeight='600' fill={ink}>
          Company Code 1000
        </text>
        <text x='200' y='107' fontSize='11.5' fill={quiet}>
          นิติบุคคลที่ออกงบการเงิน
        </text>
      </g>
      <g>
        {box(56, 120, 352, 296, false)}
        <text x='72' y='144' fontWeight='600' fill={ink}>
          Plant 1000 โรงงานหลัก
        </text>
        <text x='72' y='163' fontSize='11.5' fill={quiet}>
          เป็นทั้ง Maintenance Plant และ Planning Plant
        </text>
      </g>
      <g>
        {box(424, 120, 280, 296, false)}
        <text x='448' y='144' fontWeight='600' fill={ink}>
          Plant 1100 โรงงานสาขา
        </text>
        <text x='448' y='163' fontSize='11.5' fill={quiet}>
          เป็น Maintenance Plant อย่างเดียว
        </text>
      </g>
      <g>
        {box(72, 178, 320, 62, true)}
        <text x='88' y='203' fontWeight='600' fill={ink}>
          Planner Group 100
        </text>
        <text x='88' y='224' fontSize='11.5' fill={ink}>
          ทีมที่รับใบแจ้งซ่อมและวางแผนงานเครื่องกล
        </text>
      </g>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M442 209H434V159H410' markerEnd='url(#org-arrow)' />
      </g>
      <g>
        <text x='448' y='206' fontSize='11.5' fill={ink}>
          ไม่มีทีมวางแผนของตัวเอง
        </text>
        <text x='448' y='224' fontSize='11.5' fill={ink}>
          จึงผูกกับ Planning Plant 1000
        </text>
      </g>
      <g>
        {box(72, 254, 152, 66, false)}
        <text x='84' y='278' fontSize='12.5' fontWeight='600' fill={ink}>
          Work Center
        </text>
        <text x='84' y='299' fontSize='11.5' fill={quiet}>
          ทีมช่าง กำลังคน ค่าแรง
        </text>
      </g>
      <g>
        {box(240, 254, 152, 66, false)}
        <text x='252' y='278' fontSize='12.5' fontWeight='600' fill={ink}>
          Storage Location
        </text>
        <text x='252' y='299' fontSize='11.5' fill={quiet}>
          คลังอะไหล่
        </text>
      </g>
      <g>
        {box(72, 334, 152, 66, false)}
        <text x='84' y='358' fontSize='12.5' fontWeight='600' fill={ink}>
          Location
        </text>
        <text x='84' y='379' fontSize='11.5' fill={quiet}>
          อาคารหรือพื้นที่ในโรงงาน
        </text>
      </g>
      <g>
        {box(240, 334, 152, 66, false)}
        <text x='252' y='358' fontSize='12.5' fontWeight='600' fill={ink}>
          Plant Section
        </text>
        <text x='252' y='379' fontSize='11.5' fill={quiet}>
          เขตผลิตและผู้รับผิดชอบ
        </text>
      </g>
      <g>
        {box(440, 254, 248, 146, false)}
        <text x='456' y='278' fontSize='12.5' fontWeight='600' fill={ink}>
          มีหน่วยของตัวเองครบ
        </text>
        <text x='456' y='303' fontSize='11.5' fill={quiet}>
          Work Center
        </text>
        <text x='456' y='325' fontSize='11.5' fill={quiet}>
          Storage Location
        </text>
        <text x='456' y='347' fontSize='11.5' fill={quiet}>
          Location
        </text>
        <text x='456' y='369' fontSize='11.5' fill={quiet}>
          Plant Section
        </text>
      </g>
      <g>
        <rect x='40' y='448' width='680' height='80' rx='8' fill={tint} stroke={edge} strokeWidth='1.25' />
        <text x='56' y='471' fontWeight='600' fill={ink}>
          Controlling Area 1000
        </text>
        <text x='212' y='471' fontSize='11.5' fill={quiet}>
          มุมบัญชีบริหาร ครอบได้หลาย Company Code
        </text>
        {box(56, 482, 320, 34, false)}
        <text x='216' y='504' textAnchor='middle' fontSize='11.5' fill={ink}>
          Cost Center ฝ่ายผลิต: รับต้นทุนซ่อม
        </text>
        {box(392, 482, 312, 34, false)}
        <text x='548' y='504' textAnchor='middle' fontSize='11.5' fill={ink}>
          Cost Center ซ่อมบำรุง: เจ้าของชั่วโมงช่าง
        </text>
      </g>
    </svg>
  );
};
