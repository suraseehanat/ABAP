export default () => {
  const rows = [
    { key: 'plan', from: '2027-01-01', call: '2027-01-25', due: '2027-01-31', next: '2027-03-02' },
    { key: 's0', from: '2027-01-31', done: '2027-02-10', next: '2027-03-02' },
    { key: 's50', from: '2027-01-31', done: '2027-02-10', next: '2027-03-07' },
    { key: 's100', from: '2027-01-31', done: '2027-02-10', next: '2027-03-12' },
  ];
  const t = (d) => Date.parse(d) / 864e5,
    lo = t('2027-01-01'),
    hi = t('2027-03-15');
  const X = (d) => 190 + ((t(d) - lo) / (hi - lo)) * 526;
  const day = (d) => `${Number(d.slice(8))} ${['ม.ค.', 'ก.พ.', 'มี.ค.'].at(Number(d.slice(5, 7)) - 1)}`;
  const plan = rows.find((r) => r.key === 'plan'),
    late = rows.filter((r) => r.key !== 'plan');
  const Y = (k) => 262 + 44 * late.findIndex((r) => r.key === k);
  const slip = (r) => t(r.next) - t(plan.next);
  const edge = 'var(--cds-chart-axis)',
    grid = 'var(--cds-chart-grid)',
    accent = 'var(--cds-chart-categorical-1)',
    warn = 'var(--cds-chart-status-critical)',
    ink = 'var(--cds-text-primary)',
    quiet = 'var(--cds-text-secondary)';
  return (
    <svg viewBox='0 0 760 384' role='img' aria-label='งานเสร็จช้า 10 วัน รอบถัดไปเลื่อนตาม Shift Factor' fontSize='13'>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        งานเสร็จช้า 10 วัน รอบถัดไปเลื่อนตาม Shift Factor
      </text>
      <text x='24' y='50' fontSize='11.5' fill={quiet}>
        รอบ 30 วัน เริ่ม 1 ม.ค. 2027, Call Horizon 80%, ไม่ได้ตั้ง Tolerance
      </text>
      <g>
        <line x1={X(plan.from)} x2={X(plan.next)} y1='124' y2='124' stroke={edge} strokeWidth='1.25' />
        <circle cx={X(plan.from)} cy='124' r='5' fill={edge} />
        <rect x={X(plan.call) - 6} y='118' width='12' height='12' rx='2' fill={accent} />
        <path d={`M${X(plan.due)} 116l8 8l-8 8l-8 -8z`} fill={ink} />
        <path d={`M${X(plan.next)} 116l8 8l-8 8l-8 -8z`} fill={ink} />
        <text x='24' y='128' fontWeight='600' fill={ink}>
          ตามแผน
        </text>
        <text x={X(plan.from)} y='102' textAnchor='middle' fontSize='11.5' fill={quiet}>
          {day(plan.from)}
        </text>
        <text x={X(plan.from)} y='152' textAnchor='middle' fontSize='11.5' fill={quiet}>
          เริ่มรอบ
        </text>
        <text x={X(plan.call) - 6} y='102' textAnchor='end' fontSize='11.5' fontWeight='600' fill={ink}>
          {day(plan.call)}
        </text>
        <text x={X(plan.call) - 2} y='152' textAnchor='end' fontSize='11.5' fill={ink}>
          ระบบเปิดใบสั่งงาน
        </text>
        <text x={X(plan.due) + 6} y='102' fontSize='11.5' fontWeight='600' fill={ink}>
          {day(plan.due)}
        </text>
        <text x={X(plan.due) + 6} y='152' fontSize='11.5' fill={ink}>
          ครบกำหนด
        </text>
        <text x={X(plan.next)} y='102' textAnchor='middle' fontSize='11.5' fontWeight='600' fill={ink}>
          {day(plan.next)}
        </text>
        <text x={X(plan.next)} y='152' textAnchor='middle' fontSize='11.5' fill={ink}>
          รอบถัดไป
        </text>
      </g>
      <line x1='24' x2='736' y1='182' y2='182' stroke={grid} />
      <text x='24' y='212' fontSize='11.5' fill={quiet}>
        ถ้างานเสร็จช้า
      </text>
      <g>
        <line x1={X('2027-02-10')} x2={X('2027-02-10')} y1='222' y2='362' stroke={warn} strokeWidth='1.25' strokeDasharray='4 4' />
        <text
          x={X('2027-02-10')}
          y='212'
          textAnchor='middle'
          fontSize='11.5'
          fontWeight='600'
          fill={ink}
        >{`งานเสร็จจริง ${day(late.at(0).done)}`}</text>
      </g>
      {late.map((r) => (
        <g key={r.key}>
          <line x1={X(r.from)} x2={X(r.next)} y1={Y(r.key)} y2={Y(r.key)} stroke={edge} strokeWidth='1.25' />
          <path d={`M${X(r.from)} ${Y(r.key) - 8}l8 8l-8 8l-8 -8z`} fill={ink} fillOpacity='0.35' />
          <circle cx={X(r.done)} cy={Y(r.key)} r='5' fill={warn} />
          <path d={`M${X(r.next)} ${Y(r.key) - 8}l8 8l-8 8l-8 -8z`} fill={ink} />
          <text x={X(r.next) - 14} y={Y(r.key) - 9} textAnchor='end' fontSize='11.5' fontWeight='600' fill={ink}>
            {slip(r) ? `${day(r.next)} เลื่อน ${slip(r)} วัน` : `${day(r.next)} ไม่เลื่อน`}
          </text>
        </g>
      ))}
      <text x='24' y={Y('s0') + 4} fill={ink}>
        Shift Factor 0%
      </text>
      <text x='24' y={Y('s50') + 4} fill={ink}>
        Shift Factor 50%
      </text>
      <text x='24' y={Y('s100') + 4} fill={ink}>
        Shift Factor 100%
      </text>
    </svg>
  );
};
