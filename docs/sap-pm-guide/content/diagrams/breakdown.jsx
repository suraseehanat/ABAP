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
    <svg viewBox='0 0 760 625' role='img' aria-label='งานฉุกเฉิน: ทำให้ปลอดภัย ซ่อมให้เครื่องเดิน แล้วบันทึกให้ครบทีหลัง'>
      <defs>
        <marker id='bd-arrow' viewBox='0 0 10 10' refX='9' refY='5' markerWidth='6' markerHeight='6' orient='auto-start-reverse'>
          <path d='M0 0L10 5L0 10z' fill={edge} />
        </marker>
      </defs>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        งานฉุกเฉิน: ทำให้ปลอดภัย ซ่อมให้เครื่องเดิน แล้วบันทึกให้ครบทีหลัง
      </text>
      <rect x='24' y='48' width='712' height='44' rx='6' fill='var(--cds-chart-reference-tint)' />
      <g>
        <text x='95.2' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ฝ่ายผลิต
        </text>
        <text x='95.2' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          ผู้แจ้ง
        </text>
      </g>
      <g>
        <line x1='166.4' x2='166.4' y1='48' y2='611' stroke={rule} />
        <text x='237.6' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          หัวหน้างานซ่อม
        </text>
        <text x='237.6' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          Supervisor
        </text>
      </g>
      <g>
        <line x1='308.8' x2='308.8' y1='48' y2='611' stroke={rule} />
        <text x='380' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          คลัง
        </text>
        <text x='380' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          MM
        </text>
      </g>
      <g>
        <line x1='451.2' x2='451.2' y1='48' y2='611' stroke={rule} />
        <text x='522.4' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ช่าง
        </text>
        <text x='522.4' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          Technician
        </text>
      </g>
      <g>
        <line x1='593.6' x2='593.6' y1='48' y2='611' stroke={rule} />
        <text x='664.8' y='68' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          บัญชีต้นทุน
        </text>
        <text x='664.8' y='84' textAnchor='middle' fontSize='11' fill={quiet}>
          Controlling
        </text>
      </g>
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        <path d='M155.4 155H176.4' markerEnd='url(#bd-arrow)' />
        <path d='M237.6 189.5V216H380V231' markerEnd='url(#bd-arrow)' />
        <path d='M237.6 189.5V216H522.4V239.5' markerEnd='url(#bd-arrow)' />
        <path d='M440.2 266.5H461.2' markerEnd='url(#bd-arrow)' />
        <path d='M522.4 292.5V319H95.2V342.5' markerEnd='url(#bd-arrow)' />
        <path d='M522.4 292.5V334' markerEnd='url(#bd-arrow)' />
        <path d='M155.4 369.5H461.2' markerEnd='url(#bd-arrow)' />
        <path d='M522.4 404V422H237.6V445.5' markerEnd='url(#bd-arrow)' />
        <path d='M560.4 404V437' strokeDasharray='5 4' markerEnd='url(#bd-arrow)' />
        <path d='M237.6 498.5V525H664.8V540' markerEnd='url(#bd-arrow)' />
      </g>
      <g>
        {box(35, 112, 120.4, 86, false)}
        <text x='95.2' y='133.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          เครื่องหยุด
        </text>
        <text x='95.2' y='150.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ทำให้ปลอดภัย
        </text>
        <text x='95.2' y='167.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          แจ้ง ติ๊ก Breakdown
        </text>
        <text x='95.2' y='184.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          IW24
        </text>
      </g>
      <g>
        {box(177.4, 120.5, 120.4, 69, true)}
        <text x='237.6' y='142' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          เปิดและปล่อยงาน
        </text>
        <text x='237.6' y='159' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ทันทีในขั้นเดียว
        </text>
        <text x='237.6' y='176' textAnchor='middle' fontSize='11.5' fill={quiet}>
          สถานะ REL
        </text>
      </g>
      <g>
        {box(319.8, 232, 120.4, 69, false)}
        <text x='380' y='253.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          จ่ายอะไหล่
        </text>
        <text x='380' y='270.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ไม่ต้องจองก่อน
        </text>
        <text x='380' y='287.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          MIGO 261
        </text>
      </g>
      <g>
        {box(462.2, 240.5, 120.4, 52, false)}
        <text x='522.4' y='262' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ตัดแยกพลังงาน
        </text>
        <text x='522.4' y='279' textAnchor='middle' fontSize='11.5' fill={quiet}>
          แล้วซ่อมให้เครื่องเดิน
        </text>
      </g>
      <g>
        {box(35, 343.5, 120.4, 52, false)}
        <text x='95.2' y='365' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          เครื่องเดินแล้ว
        </text>
        <text x='95.2' y='382' textAnchor='middle' fontSize='11.5' fill={quiet}>
          แจ้งเวลาที่กลับมาเดิน
        </text>
      </g>
      <g>
        {box(462.2, 335, 120.4, 69, false)}
        <text x='522.4' y='356.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          บันทึกย้อนหลัง
        </text>
        <text x='522.4' y='373.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ชั่วโมงงาน สาเหตุ
        </text>
        <text x='522.4' y='390.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          เวลาเริ่ม เวลาสิ้นสุด
        </text>
      </g>
      <g>
        {box(177.4, 446.5, 120.4, 52, false)}
        <text x='237.6' y='468' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ปิดทางเทคนิค
        </text>
        <text x='237.6' y='485' textAnchor='middle' fontSize='11.5' fill={quiet}>
          สถานะ TECO
        </text>
      </g>
      <g>
        {box(604.6, 541, 120.4, 52, false)}
        <text x='664.8' y='562.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          โอนต้นทุน
        </text>
        <text x='664.8' y='579.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          KO88
        </text>
      </g>
      <g>
        {box(462.2, 438, 120.4, 69, false)}
        <text x='522.4' y='459.5' textAnchor='middle' fontSize='12.5' fontWeight='600' fill={ink}>
          ถ้ายังไม่ถาวร เปิด
        </text>
        <text x='522.4' y='476.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          Follow-on Order
        </text>
        <text x='522.4' y='493.5' textAnchor='middle' fontSize='11.5' fill={quiet}>
          ก่อนปิดงาน
        </text>
      </g>
    </svg>
  );
};
