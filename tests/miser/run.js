// node run.js miser-worker.js world.mir: the suites on a WebAssembly VM.
const fs = require('fs');
const path = require('path');
const [vm, world] = process.argv.slice(2).map((file) => path.resolve(file));

require(vm)({ print: console.log, printErr: console.error }).then((miser) => {
  miser.boot(new Uint8Array(fs.readFileSync(world)));
  const result = miser.call('concurrency-protocol/miser-run:run-in-world', '');
  console.log(result);
  process.exit(result === 'passed' ? 0 : 1);
}).catch((error) => {
  console.error(error);
  process.exit(1);
});
