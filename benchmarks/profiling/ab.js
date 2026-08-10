// Interleave two optimized full-scene bundles in one Node process.
// Usage: node --expose-gc ab.js <before.js> <after.js> [steps] [trials]
const path = require('path');

function program(bundle) {
  return require(path.resolve(bundle)).Elm.ProfileRestingBoxes;
}

const before = program(process.argv[2]);
const after = program(process.argv[3]);
const steps = Number.parseInt(process.argv[4] || '2000', 10);
const trials = Number.parseInt(process.argv[5] || '20', 10);
const collectGarbage = global.gc || (() => {});

function run(module) {
  return new Promise((resolve) => {
    const started = process.hrtime.bigint();
    const app = module.init({ flags: steps });
    const finished = process.hrtime.bigint();
    app.ports.result.subscribe((stats) => {
      resolve({ milliseconds: Number(finished - started) / 1e6, stats });
    });
  });
}

const sorted = (values) => [...values].sort((left, right) => left - right);
const median = (values) => {
  const valuesSorted = sorted(values);
  const middle = valuesSorted.length / 2;
  return valuesSorted.length % 2
    ? valuesSorted[Math.floor(middle)]
    : (valuesSorted[middle - 1] + valuesSorted[middle]) / 2;
};

(async () => {
  const checkBefore = await run(before);
  const checkAfter = await run(after);
  const checksumsMatch = checkBefore.stats.checksum === checkAfter.stats.checksum;
  console.log(
    `checksum before=${checkBefore.stats.checksum.toFixed(3)} ` +
      `after=${checkAfter.stats.checksum.toFixed(3)} ${checksumsMatch ? '(match)' : '(DIFFER)'}`
  );

  const beforeTimes = [];
  const afterTimes = [];
  const differences = [];
  let beforeWins = 0;

  for (let index = 0; index < trials; index++) {
    collectGarbage();
    let beforeRun;
    let afterRun;
    if (index % 2 === 0) {
      beforeRun = await run(before);
      afterRun = await run(after);
    } else {
      afterRun = await run(after);
      beforeRun = await run(before);
    }
    beforeTimes.push(beforeRun.milliseconds);
    afterTimes.push(afterRun.milliseconds);
    differences.push(beforeRun.milliseconds - afterRun.milliseconds);
    if (beforeRun.milliseconds < afterRun.milliseconds) beforeWins++;
  }

  const difference = median(differences);
  console.log(`steps=${steps} trials=${trials}`);
  console.log(`before median=${median(beforeTimes).toFixed(1)}ms`);
  console.log(`after  median=${median(afterTimes).toFixed(1)}ms`);
  console.log(
    `paired before-after=${difference.toFixed(1)}ms; ` +
      `before faster in ${beforeWins}/${trials} trials`
  );
})();
