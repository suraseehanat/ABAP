export default () => {
  const edge = 'var(--cds-chart-axis)',
    accent = 'var(--cds-chart-categorical-1)',
    ink = 'var(--cds-text-primary)',
    quiet = 'var(--cds-text-secondary)',
    card = 'var(--cds-surface-1)';
  const plan = (cx, w) => (
    <g>
      <rect x={cx - w / 2} y='112' width={w} height='34' rx='6' fill={card} />
      <rect x={cx - w / 2} y='112' width={w} height='34' rx='6' fill={accent} fillOpacity='0.12' stroke={accent} strokeWidth='2' />
    </g>
  );
  const plant = (cx, w) => <rect x={cx - w / 2} y='206' width={w} height='34' rx='6' fill='none' stroke={edge} strokeWidth='1.25' />;
  const link = (a, b) => <path d={`M${a} 146V176H${b}V206`} />;
  const pane = (x) => <rect x={x} y='52' width='228' height='250' rx='8' fill='var(--cds-chart-reference-tint)' />;
  return (
    <svg viewBox='0 0 760 344' role='img' aria-label='ใครวางแผนให้ใคร: Planning Plant หนึ่งแห่งดูแลได้หลายโรงงาน' fontSize='11.5'>
      <text x='24' y='28' fontSize='15' fontWeight='600' fill={ink}>
        ใครวางแผนให้ใคร: Planning Plant หนึ่งแห่งดูแลได้หลายโรงงาน
      </text>
      {pane(24)}
      {pane(266)}
      {pane(508)}
      <g fill='none' stroke={edge} strokeWidth='1.25'>
        {link(138, 66)}
        {link(138, 138)}
        {link(138, 210)}
        {link(308, 308)}
        {link(380, 380)}
        {link(452, 452)}
        {link(574, 532)}
        {link(574, 574)}
        {link(574, 616)}
        {link(679, 658)}
        {link(679, 700)}
      </g>
      <g>
        <text x='138' y='76' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          รวมศูนย์
        </text>
        <text x='138' y='95' textAnchor='middle' fill={quiet}>
          Centralized
        </text>
        {plan(138, 60)}
        <text x='138' y='133' textAnchor='middle' fontWeight='600' fill={ink}>
          0001
        </text>
        {plant(66, 56)}
        {plant(138, 56)}
        {plant(210, 56)}
        <text x='66' y='227' textAnchor='middle' fill={ink}>
          0001
        </text>
        <text x='138' y='227' textAnchor='middle' fill={ink}>
          0002
        </text>
        <text x='210' y='227' textAnchor='middle' fill={ink}>
          0003
        </text>
        <text x='138' y='268' textAnchor='middle' fill={ink}>
          โรงงานเดียววางแผน
        </text>
        <text x='138' y='286' textAnchor='middle' fill={ink}>
          ให้ทุกโรงงาน
        </text>
      </g>
      <g>
        <text x='380' y='76' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          กระจาย
        </text>
        <text x='380' y='95' textAnchor='middle' fill={quiet}>
          Decentralized
        </text>
        {plan(308, 56)}
        {plan(380, 56)}
        {plan(452, 56)}
        <text x='308' y='133' textAnchor='middle' fontWeight='600' fill={ink}>
          0001
        </text>
        <text x='380' y='133' textAnchor='middle' fontWeight='600' fill={ink}>
          0002
        </text>
        <text x='452' y='133' textAnchor='middle' fontWeight='600' fill={ink}>
          0003
        </text>
        {plant(308, 56)}
        {plant(380, 56)}
        {plant(452, 56)}
        <text x='308' y='227' textAnchor='middle' fill={ink}>
          0001
        </text>
        <text x='380' y='227' textAnchor='middle' fill={ink}>
          0002
        </text>
        <text x='452' y='227' textAnchor='middle' fill={ink}>
          0003
        </text>
        <text x='380' y='268' textAnchor='middle' fill={ink}>
          แต่ละโรงงาน
        </text>
        <text x='380' y='286' textAnchor='middle' fill={ink}>
          วางแผนงานของตัวเอง
        </text>
      </g>
      <g>
        <text x='622' y='76' textAnchor='middle' fontSize='13' fontWeight='600' fill={ink}>
          ผสม
        </text>
        <text x='622' y='95' textAnchor='middle' fill={quiet}>
          Partially centralized
        </text>
        {plan(574, 56)}
        {plan(679, 56)}
        <text x='574' y='133' textAnchor='middle' fontWeight='600' fill={ink}>
          0001
        </text>
        <text x='679' y='133' textAnchor='middle' fontWeight='600' fill={ink}>
          0004
        </text>
        {plant(532, 38)}
        {plant(574, 38)}
        {plant(616, 38)}
        {plant(658, 38)}
        {plant(700, 38)}
        <text x='532' y='227' textAnchor='middle' fontSize='11.5' fill={ink}>
          0001
        </text>
        <text x='574' y='227' textAnchor='middle' fontSize='11.5' fill={ink}>
          0002
        </text>
        <text x='616' y='227' textAnchor='middle' fontSize='11.5' fill={ink}>
          0003
        </text>
        <text x='658' y='227' textAnchor='middle' fontSize='11.5' fill={ink}>
          0004
        </text>
        <text x='700' y='227' textAnchor='middle' fontSize='11.5' fill={ink}>
          0005
        </text>
        <text x='622' y='268' textAnchor='middle' fill={ink}>
          มีที่วางแผนหลายแห่ง
        </text>
        <text x='622' y='286' textAnchor='middle' fill={ink}>
          บางแห่งดูแลโรงงานอื่นด้วย
        </text>
      </g>
      <g>
        <rect x='24' y='316' width='18' height='12' rx='3' fill={accent} fillOpacity='0.12' stroke={accent} strokeWidth='2' />
        <text x='50' y='326' fill={quiet}>
          Maintenance Planning Plant (ที่วางแผน)
        </text>
        <rect x='316' y='316' width='18' height='12' rx='3' fill='none' stroke={edge} strokeWidth='1.25' />
        <text x='342' y='326' fill={quiet}>
          Maintenance Plant (ที่ตั้งเครื่อง)
        </text>
      </g>
    </svg>
  );
};
