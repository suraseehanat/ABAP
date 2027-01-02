// node run.mjs list    the list of every version of the program
// node run.mjs test    the unit tests before and after the fix
// node run.mjs cross   the credit memos that refer to an invoice of another year
// node run.mjs trace   what READ TABLE gets and returns in the version with the error
const [, , command = 'list', version] = process.argv;
const { spawnSync } = await import('node:child_process');

if (version === undefined) {   // one process per version: each has its own ABAP runtime and database
  const versions = { list: ['1-before', '3-fixed'], test: ['2-moved', '3-fixed'], trace: ['trace'], cross: ['3-fixed'] }[command];
  for (const each of versions) {
    console.log(`\n== ${each}`);
    spawnSync(process.execPath, [import.meta.filename, command, each], { stdio: 'inherit' });
  }
  process.exit();
}

const output = `./build/${version}/output`;
const { initializeABAP } = await import(`${output}/init.mjs`);
await initializeABAP();
const name = command === 'cross' ? 'zfir_cm_cross_year' : 'zsim_credit_memo';
const program = await import(`${output}/project/${name}.prog.mjs`);

if (command === 'test') {
  const tests = ['invoice_of_same_year', 'invoice_of_last_year', 'same_number_in_both_years', 'memo_without_reference'];
  for (const name of tests) {
    const test = await new program.ltc_find_invoice().constructor_();
    const inside = test.FRIENDS_ACCESS_INSTANCE;
    await inside.setup();
    try {
      await inside[name]();
      console.log(`passed  ${name}`);
    } catch (error) {
      if (error.expected === undefined) throw error;   // not an assertion: the simulation itself is broken
      console.log(`FAILED  ${name}  expected [${error.expected.get()}] actual [${error.actual.get()}]`);
    }
  }
} else {
  const { zcl_sim_documents } = await import(`${output}/project/zcl_sim_documents.clas.mjs`);
  await zcl_sim_documents.insert_all();
  await program.$main();
  console.log(abap.Console?.get?.() ?? '');
}
