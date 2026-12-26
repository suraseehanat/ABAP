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
    <svg viewBox='0 0 760 471' role='img' aria-label='ผลสอบเทียบตัดสินใน QM แต่กลับมาอัปเดตเครื่องมือวัดใน PM'>
      <defs>
        <marker id='calib-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        ผลสอบเทียบตัดสินใน QM แต่กลับมาอัปเดตเครื่องมือวัดใน PM
      </text>
      <rect x='24' y='48' width='712' height='44' rx='6' fill='var(--cds-chart-reference-tint)' />
      <g>
        <text x='142.7' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ผู้วางแผน
        </text>
        <text x='142.7' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          และหัวหน้างานซ่อม
        </text>
      </g>
      <g>
        <line x1='261.3' x2='261.3' y1='48' y2='457' stroke={rule} />
        <text x='380' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ระบบทำให้
        </text>
        <text x='380' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          SAP
        </text>
      </g>
      <g>
        <line x1='498.7' x2='498.7' y1='48' y2='457' stroke={rule} />
        <text x='617.3' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ผู้สอบเทียบ
        </text>
        <text x='617.3' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          Inspector
        </text>
      </g>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M269.3 138H254.3' markerEnd='url(#calib-arrow)' />
        <path d='M142.7 164V182H380V197' markerEnd='url(#calib-arrow)' />
        <path d='M490.7 224H505.7' markerEnd='url(#calib-arrow)' />
        <path d='M617.3 250V291.5' markerEnd='url(#calib-arrow)' />
        <path d='M506.7 318.5H491.7' markerEnd='url(#calib-arrow)' />
        <path d='M380 353V371H142.7V386' markerEnd='url(#calib-arrow)' />
      </g>
      <g>
        {box(269.3, 112, 221.3, 52, false)}
        <text x='380' y='133.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          1 แผน PM ถึงรอบ
        </text>
        <text x='380' y='150.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          เปิดใบสั่งงานสอบเทียบให้
        </text>
      </g>
      <g>
        {box(32, 112, 221.3, 52, false)}
        <text x='142.7' y='133.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          2 ปล่อยงาน
        </text>
        <text x='142.7' y='150.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          สถานะ REL
        </text>
      </g>
      <g>
        {box(269.3, 198, 221.3, 52, true)}
        <text x='380' y='219.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          3 สร้าง Inspection Lot
        </text>
        <text x='380' y='236.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          หัวข้อวัดมาจาก Task List
        </text>
      </g>
      <g>
        {box(506.7, 198, 221.3, 52, false)}
        <text x='617.3' y='219.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          4 วัดและบันทึกผล
        </text>
        <text x='617.3' y='236.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          QE51N
        </text>
      </g>
      <g>
        {box(506.7, 292.5, 221.3, 52, false)}
        <text x='617.3' y='314' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          5 ตัดสินว่าผ่านหรือไม่ผ่าน
        </text>
        <text x='617.3' y='331' textAnchor='middle' fontSize='11.5' fill={quiet}>
          Usage Decision QA11
        </text>
      </g>
      <g>
        {box(269.3, 284, 221.3, 69, false)}
        <text x='380' y='305.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          6 เสนอสถานะใหม่ของเครื่อง
        </text>
        <text x='380' y='322.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ไม่ผ่าน: ห้ามใช้
        </text>
        <text x='380' y='339.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ผู้สอบเทียบกดยืนยัน
        </text>
      </g>
      <g>
        {box(32, 387, 221.3, 52, false)}
        <text x='142.7' y='408.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          7 ปิดทางเทคนิค
        </text>
        <text x='142.7' y='425.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          รอบถัดไปเดินต่อ
        </text>
      </g>
    </svg>
  );
};
