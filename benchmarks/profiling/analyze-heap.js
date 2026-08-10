// Rank sampled V8 allocations in the compiled Elm bundle.
// Usage: node analyze-heap.js <profile.heapprofile> <compiled.js> [topN]
const fs = require('fs');
const path = require('path');
const { fileURLToPath } = require('url');

const profile = JSON.parse(fs.readFileSync(process.argv[2], 'utf8'));
const bundlePath = canonicalPath(path.resolve(process.argv[3]));
const sourceName = path.basename(bundlePath);
const sourceLines = fs.readFileSync(bundlePath, 'utf8').split('\n');
const topN = Number.parseInt(process.argv[4] || '30', 10);
const declaration = /^var (\$[\w$]+) =/;
const infrastructure = /^(\(anonymous|_Platform_|_Scheduler_|ew$|A[2-9]$|F[2-9]$)/;

function isElm(callFrame) {
  if (!callFrame.url) return false;
  try {
    const framePath = callFrame.url.startsWith('file:')
      ? fileURLToPath(callFrame.url)
      : path.resolve(callFrame.url);
    return canonicalPath(framePath) === bundlePath;
  } catch (_error) {
    return false;
  }
}

function canonicalPath(filePath) {
  try {
    return fs.realpathSync(filePath);
  } catch (_error) {
    return path.resolve(filePath);
  }
}

function pretty(raw) {
  if (!raw) return '(anonymous)';
  return raw
    .replace(/^\$author\$project\$/, '')
    .replace(/^\$elm\$/, 'elm/')
    .replace(/\$/g, '.');
}

function resolve(callFrame) {
  if (callFrame.functionName) return pretty(callFrame.functionName);
  if (isElm(callFrame)) {
    for (let line = callFrame.lineNumber; line >= 0 && line > callFrame.lineNumber - 400; line--) {
      const match = sourceLines[line] && sourceLines[line].match(declaration);
      if (match) return pretty(match[1]);
    }
  }
  return `(anonymous@${(callFrame.lineNumber | 0) + 1})`;
}

const byFunction = new Map();
const onStackByFunction = new Map();
const byModule = new Map();
let elmTotal = 0;
let simulationTotal = 0;
let otherTotal = 0;

(function walk(node, elmStack) {
  const bytes = node.selfSize || 0;
  const elmFrame = isElm(node.callFrame);
  let nextStack = elmStack;
  if (elmFrame) {
    const name = resolve(node.callFrame);
    nextStack = elmStack.concat(name);
    elmTotal += bytes;
  } else {
    otherTotal += bytes;
  }
  const inSimulation = nextStack.includes('ProfileRestingBoxes.run');
  if (bytes > 0 && elmFrame && inSimulation) {
    const name = resolve(node.callFrame);
    const location = `${sourceName}:${(node.callFrame.lineNumber | 0) + 1}`;
    const key = `${name} [${location}]`;
    const parts = name.split('.');
    const moduleName = parts.length > 1 ? parts.slice(0, -1).join('.') : '(runtime/anonymous)';
    simulationTotal += bytes;
    byFunction.set(key, (byFunction.get(key) || 0) + bytes);
    byModule.set(moduleName, (byModule.get(moduleName) || 0) + bytes);
    for (const name of new Set(nextStack)) {
      onStackByFunction.set(name, (onStackByFunction.get(name) || 0) + bytes);
    }
  }
  for (const child of node.children || []) walk(child, nextStack);
})(profile.head, []);

const percent = (bytes) => `${((100 * bytes) / simulationTotal).toFixed(1).padStart(5)}%`;
const kilobytes = (bytes) => `${(bytes / 1024).toFixed(0).padStart(9)}KB`;

console.log(
  `\nSimulation sampled allocation: ${(simulationTotal / 1024 / 1024).toFixed(1)}MB ` +
    `(excluding ${((elmTotal - simulationTotal) / 1024 / 1024).toFixed(1)}MB Elm setup ` +
    `and ${(otherTotal / 1024 / 1024).toFixed(1)}MB Node startup/loader)\n`
);

console.log('Inclusive allocation ownership (rows overlap):\n');
[...onStackByFunction.entries()]
  .filter(([name]) => !infrastructure.test(name))
  .sort((left, right) => right[1] - left[1])
  .slice(0, topN)
  .forEach(([name, bytes]) => console.log(`${percent(bytes)} ${kilobytes(bytes)}  ${name}`));

console.log('\nLeaf allocation sites:\n');
[...byFunction.entries()]
  .sort((left, right) => right[1] - left[1])
  .slice(0, topN)
  .forEach(([name, bytes]) => console.log(`${percent(bytes)} ${kilobytes(bytes)}  ${name}`));

console.log('\nAllocation by Elm module');
[...byModule.entries()]
  .sort((left, right) => right[1] - left[1])
  .slice(0, topN)
  .forEach(([name, bytes]) => console.log(`${percent(bytes)} ${kilobytes(bytes)}  ${name}`));
