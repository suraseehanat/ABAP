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
    <svg viewBox='0 0 760 394' role='img' aria-label='เริ่มจากใบสั่งงาน แล้วต่อไปตารางอื่นด้วยฟิลด์เดียว'>
      <defs>
        <marker id='tables-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        เริ่มจากใบสั่งงาน แล้วต่อไปตารางอื่นด้วยฟิลด์เดียว
      </text>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M294 84H221' markerEnd='url(#tables-arrow)' />
        <path d='M466 84H539' markerEnd='url(#tables-arrow)' />
        <path d='M294 162H221' markerEnd='url(#tables-arrow)' />
        <path d='M466 162H539' markerEnd='url(#tables-arrow)' />
        <path d='M294 240H221' markerEnd='url(#tables-arrow)' />
        <path d='M466 240H539' markerEnd='url(#tables-arrow)' />
        <path d='M294 318H221' markerEnd='url(#tables-arrow)' />
        <path d='M466 318H539' markerEnd='url(#tables-arrow)' />
      </g>
      <g>
        {box(24, 56, 196, 56, false)}
        <text x='38' y='79' fontSize='13' fontWeight='600' fill={ink}>
          QMEL
        </text>
        <text x='38' y='98' fontSize='11.5' fill={quiet}>
          ใบแจ้งซ่อม
        </text>
      </g>
      <g>
        {box(540, 56, 196, 56, false)}
        <text x='554' y='79' fontSize='13' fontWeight='600' fill={ink}>
          AFVC
        </text>
        <text x='554' y='98' fontSize='11.5' fill={quiet}>
          ขั้นตอนงาน (Operation)
        </text>
      </g>
      <text x='259' y='77' textAnchor='middle' fontSize='11.5' fill={quiet}>
        QMNUM
      </text>
      <text x='501' y='77' textAnchor='middle' fontSize='11.5' fill={quiet}>
        AUFPL
      </text>
      <g>
        {box(24, 134, 196, 56, false)}
        <text x='38' y='157' fontSize='13' fontWeight='600' fill={ink}>
          EQUI
        </text>
        <text x='38' y='176' fontSize='11.5' fill={quiet}>
          เครื่อง (Equipment)
        </text>
      </g>
      <g>
        {box(540, 134, 196, 56, false)}
        <text x='554' y='157' fontSize='13' fontWeight='600' fill={ink}>
          RESB
        </text>
        <text x='554' y='176' fontSize='11.5' fill={quiet}>
          อะไหล่ที่จองไว้
        </text>
      </g>
      <text x='259' y='155' textAnchor='middle' fontSize='11.5' fill={quiet}>
        EQUNR
      </text>
      <text x='501' y='155' textAnchor='middle' fontSize='11.5' fill={quiet}>
        RSNUM
      </text>
      <g>
        {box(24, 212, 196, 56, false)}
        <text x='38' y='235' fontSize='13' fontWeight='600' fill={ink}>
          ILOA
        </text>
        <text x='38' y='254' fontSize='11.5' fill={quiet}>
          ที่ตั้ง ต่อไป IFLOT ด้วย TPLNR
        </text>
      </g>
      <g>
        {box(540, 212, 196, 56, false)}
        <text x='554' y='235' fontSize='13' fontWeight='600' fill={ink}>
          AFRU
        </text>
        <text x='554' y='254' fontSize='11.5' fill={quiet}>
          การบันทึกชั่วโมง
        </text>
      </g>
      <text x='259' y='233' textAnchor='middle' fontSize='11.5' fill={quiet}>
        ILOAN
      </text>
      <text x='501' y='233' textAnchor='middle' fontSize='11.5' fill={quiet}>
        AUFNR
      </text>
      <g>
        {box(24, 290, 196, 56, false)}
        <text x='38' y='313' fontSize='13' fontWeight='600' fill={ink}>
          MPLA
        </text>
        <text x='38' y='332' fontSize='11.5' fill={quiet}>
          แผน PM ที่เปิดงานนี้
        </text>
      </g>
      <g>
        {box(540, 290, 196, 56, false)}
        <text x='554' y='313' fontSize='13' fontWeight='600' fill={ink}>
          JEST
        </text>
        <text x='554' y='332' fontSize='11.5' fill={quiet}>
          รหัสสถานะ เช่น I0002 คือ REL
        </text>
      </g>
      <text x='259' y='311' textAnchor='middle' fontSize='11.5' fill={quiet}>
        WARPL
      </text>
      <text x='501' y='311' textAnchor='middle' fontSize='11.5' fill={quiet}>
        OBJNR
      </text>
      <g>
        {box(294, 56, 172, 290, true)}
        <text x='380' y='101.333' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          AFIH
        </text>
        <text x='380' y='120.333' textAnchor='middle' fontSize='11.5' fill={ink}>
          ข้อมูล PM ของใบสั่งงาน
        </text>
        <text x='380' y='198' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          AUFK
        </text>
        <text x='380' y='217' textAnchor='middle' fontSize='11.5' fill={ink}>
          หัวใบสั่งงาน
        </text>
        <text x='380' y='294.667' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          AFKO
        </text>
        <text x='380' y='313.667' textAnchor='middle' fontSize='11.5' fill={ink}>
          วันที่และเลขเชื่อมขั้นตอน
        </text>
        <path d='M380 129.333V146.667M380 164.667V182' stroke={accent} strokeWidth='1.25' />
        <text x='380' y='159.667' textAnchor='middle' fontSize='11.5' fill={quiet}>
          AUFNR
        </text>
        <path d='M380 226V243.333M380 261.333V278.667' stroke={accent} strokeWidth='1.25' />
        <text x='380' y='256.333' textAnchor='middle' fontSize='11.5' fill={quiet}>
          AUFNR
        </text>
      </g>
      <text x='24' y='376' fontSize='11.5' fill={quiet}>
        ชื่อบนเส้นคือฟิลด์ที่ใช้เชื่อม ฟิลด์ด้านซ้ายอยู่ใน AFIH ส่วน AUFPL กับ RSNUM อยู่ใน AFKO และ OBJNR อยู่ใน AUFK
      </text>
    </svg>
  );
};
