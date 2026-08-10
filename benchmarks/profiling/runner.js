// Run the headless ProfileRestingBoxes worker and time its synchronous init.
// Usage: node runner.js <bundle.js> [steps]
const path = require('path');

const bundle = process.argv[2];
if (!bundle) {
  console.error('Usage: node runner.js <bundle.js> [steps]');
  process.exit(2);
}

const steps = Number.parseInt(process.argv[3] || '2000', 10);
if (!Number.isFinite(steps) || steps < 0) {
  console.error(`Invalid step count: ${process.argv[3]}`);
  process.exit(2);
}

const { Elm } = require(path.resolve(bundle));
const started = process.hrtime.bigint();
const app = Elm.ProfileRestingBoxes.init({ flags: steps });
const finished = process.hrtime.bigint();

app.ports.result.subscribe((stats) => {
  const milliseconds = Number(finished - started) / 1e6;
  const millisecondsPerStep = steps > 0 ? milliseconds / steps : 0;
  console.error(
    `steps=${steps} checksum=${stats.checksum.toFixed(3)} ` +
      `avgContactPoints=${stats.contactPoints.toFixed(0)} avgPairs=${stats.pairs.toFixed(0)} ` +
      `residualSpeed=${stats.residualSpeed.toFixed(4)}m/s ` +
      `meanDrift=${(stats.meanDrift * 1000).toFixed(2)}mm ` +
      `maxDrift=${(stats.maxDrift * 1000).toFixed(2)}mm ` +
      `meanHorizDrift=${(stats.meanHorizDrift * 1000).toFixed(2)}mm ` +
      `pathPerBody=${(stats.pathPerBody * 1000).toFixed(1)}mm ` +
      `compute=${milliseconds.toFixed(1)}ms (${millisecondsPerStep.toFixed(3)} ms/step)`
  );
});
