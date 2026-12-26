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
    <svg viewBox='0 0 760 510' role='img' aria-label='สถานะของใบสั่งงานกำหนดว่าตอนนี้ทำอะไรได้'>
      <defs>
        <marker id='status-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        สถานะของใบสั่งงานกำหนดว่าตอนนี้ทำอะไรได้
      </text>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M218 134V173' markerEnd='url(#status-arrow)' />
        <path d='M218 222V261' markerEnd='url(#status-arrow)' />
        <path d='M218 310V349' markerEnd='url(#status-arrow)' />
        <path d='M218 398V437' markerEnd='url(#status-arrow)' />
        <path d='M132 364H104V286H131' strokeDasharray='5 4' markerEnd='url(#status-arrow)' />
        <path d='M132 462H104V384H131' strokeDasharray='5 4' markerEnd='url(#status-arrow)' />
      </g>
      <text x='352' y='68' fontSize='12.5' fontWeight='600' fill={ink}>
        ทำได้
      </text>
      <text x='560' y='68' fontSize='12.5' fontWeight='600' fill={ink}>
        ทำไม่ได้
      </text>
      <g>
        {box(132, 86, 172, 48, false)}
        <text x='218.0' y='107' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          CRTD
        </text>
        <text x='218.0' y='124' textAnchor='middle' fontSize='11.5' fill={quiet}>
          สร้างแล้ว
        </text>
        <text x='352' y='114' fontSize='11.5' fill={ink}>
          วางแผนงาน คน อะไหล่ วันที่
        </text>
        <text x='560' y='114' fontSize='11.5' fill={quiet}>
          เบิกอะไหล่ บันทึกชั่วโมง
        </text>
      </g>
      <text x='227.0' y='158' fontSize='11.5' fill={quiet}>
        Release
      </text>
      <line x1='352' x2='736' y1='154' y2='154' stroke={rule} />
      <g>
        {box(132, 174, 172, 48, true)}
        <text x='218.0' y='195' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          REL
        </text>
        <text x='218.0' y='212' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ปล่อยงานแล้ว
        </text>
        <text x='352' y='193.5' fontSize='11.5' fill={ink}>
          เบิกอะไหล่ บันทึกชั่วโมง
        </text>
        <text x='352' y='210.5' fontSize='11.5' fill={ink}>
          พิมพ์ใบงาน โอนต้นทุนสิ้นงวด
        </text>
        <text x='560' y='202' fontSize='11.5' fill={quiet}>
          แก้ต้นทุนประมาณการ
        </text>
      </g>
      <text x='227.0' y='246' fontSize='11.5' fill={quiet}>
        Final confirmation
      </text>
      <line x1='352' x2='736' y1='242' y2='242' stroke={rule} />
      <g>
        {box(132, 262, 172, 48, false)}
        <text x='218.0' y='283' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          CNF
        </text>
        <text x='218.0' y='300' textAnchor='middle' fontSize='11.5' fill={quiet}>
          บันทึกชั่วโมงครบแล้ว
        </text>
        <text x='352' y='290' fontSize='11.5' fill={ink}>
          ตรวจผล แล้วปิดทางเทคนิค
        </text>
        <text x='560' y='290' fontSize='11.5' fill={quiet}>
          เหมือนสถานะ REL
        </text>
      </g>
      <text x='227.0' y='334' fontSize='11.5' fill={quiet}>
        Technical completion
      </text>
      <line x1='352' x2='736' y1='330' y2='330' stroke={rule} />
      <g>
        {box(132, 350, 172, 48, false)}
        <text x='218.0' y='371' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          TECO
        </text>
        <text x='218.0' y='388' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ปิดทางเทคนิค
        </text>
        <text x='352' y='369.5' fontSize='11.5' fill={ink}>
          รับต้นทุนที่ตามมาทีหลัง
        </text>
        <text x='352' y='386.5' fontSize='11.5' fill={ink}>
          โอนต้นทุนที่เหลือ (Settlement)
        </text>
        <text x='560' y='378' fontSize='11.5' fill={quiet}>
          จองอะไหล่และขอซื้อเพิ่ม
        </text>
      </g>
      <text x='227.0' y='422' fontSize='11.5' fill={quiet}>
        Business completion
      </text>
      <line x1='352' x2='736' y1='418' y2='418' stroke={rule} />
      <g>
        {box(132, 438, 172, 48, false)}
        <text x='218.0' y='459' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          CLSD
        </text>
        <text x='218.0' y='476' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ปิดทางธุรกิจ
        </text>
        <text x='352' y='466' fontSize='11.5' fill={ink}>
          อ่านเป็นประวัติ
        </text>
        <text x='560' y='466' fontSize='11.5' fill={quiet}>
          ลงต้นทุนทุกชนิด
        </text>
      </g>
      <text x='96' y='321' textAnchor='end' fontSize='11.5' fill={quiet}>
        ยกเลิก
      </text>
      <text x='96' y='338' textAnchor='end' fontSize='11.5' fill={quiet}>
        TECO ได้
      </text>
      <text x='96' y='419' textAnchor='end' fontSize='11.5' fill={quiet}>
        ยกเลิก
      </text>
      <text x='96' y='436' textAnchor='end' fontSize='11.5' fill={quiet}>
        CLSD ได้
      </text>
    </svg>
  );
};
