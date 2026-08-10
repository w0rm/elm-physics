// Rank functions by V8 CPU self time and inclusive on-stack time, then
// attribute selected helpers to their nearest non-wrapper caller.
// Usage: node analyze-cpu.js <profile.cpuprofile> <compiled.js> [topN]
const fs = require('fs');
const path = require('path');
const { fileURLToPath } = require('url');

const profile = JSON.parse(fs.readFileSync(process.argv[2], 'utf8'));
const bundlePath = canonicalPath(path.resolve(process.argv[3]));
const sourceLines = fs.readFileSync(bundlePath, 'utf8').split('\n');
const topN = Number.parseInt(process.argv[4] || '30', 10);
const declaration = /^var ([$_][\w$]+) =/;
const wrapper = /^(_Utils_(cmp|compare|lt|le|gt|ge|eq)|A[2-9]|F[2-9])$/;
const synthetic = /^(\(root\)|\(program\)|\(idle\))$/;
const infrastructure = /^(\(anonymous|_Platform_|_Scheduler_|ew$)/;

function pretty(raw) {
  if (!raw) return raw;
  return raw
    .replace(/^\$author\$project\$/, '')
    .replace(/^\$elm\$/, 'elm/')
    .replace(/^\$ianmackenzie\$/, 'geometry/')
    .replace(/\$/g, '.');
}

function resolve(callFrame) {
  if (callFrame.functionName) return pretty(callFrame.functionName);
  if (!isBundleFrame(callFrame)) {
    return `(anonymous ${shortUrl(callFrame.url)}:${(callFrame.lineNumber | 0) + 1})`;
  }
  for (let line = callFrame.lineNumber; line >= 0 && line > callFrame.lineNumber - 400; line--) {
    const match = sourceLines[line] && sourceLines[line].match(declaration);
    if (match) return pretty(match[1]);
  }
  return `(anonymous@${(callFrame.lineNumber | 0) + 1})`;
}

function isBundleFrame(callFrame) {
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

function shortUrl(url) {
  if (!url) return 'unknown';
  if (url.startsWith('node:')) return url;
  try {
    return path.basename(url.startsWith('file:') ? fileURLToPath(url) : url);
  } catch (_error) {
    return url;
  }
}

const nodesById = new Map();
const parents = new Map();
for (const node of profile.nodes) {
  nodesById.set(node.id, node);
  for (const child of node.children || []) parents.set(child, node.id);
}

const selfByNode = new Map();
let total = 0;
for (let index = 0; index < profile.samples.length; index++) {
  const id = profile.samples[index];
  const microseconds = profile.timeDeltas[index] || 0;
  selfByNode.set(id, (selfByNode.get(id) || 0) + microseconds);
  total += microseconds;
}

const names = new Map();
function nameOf(id) {
  if (!names.has(id)) {
    const node = nodesById.get(id);
    names.set(id, node ? resolve(node.callFrame) : '(missing)');
  }
  return names.get(id);
}

const percent = (microseconds) => `${((100 * microseconds) / total).toFixed(1).padStart(5)}%`;
const milliseconds = (microseconds) => `${(microseconds / 1000).toFixed(1).padStart(8)}ms`;

const byFunction = new Map();
for (const [id, self] of selfByNode) {
  const name = nameOf(id);
  byFunction.set(name, (byFunction.get(name) || 0) + self);
}

// Inclusive aggregation by raw nodes over-counts recursive functions and a
// function reached through more than one optimized call-tree node. Walk each
// sampled stack and charge a function at most once for that sample instead.
const onStackByFunction = new Map();
for (let index = 0; index < profile.samples.length; index++) {
  const microseconds = profile.timeDeltas[index] || 0;
  const seenNames = new Set();
  const seenNodes = new Set();
  let id = profile.samples[index];
  while (id != null && !seenNodes.has(id)) {
    seenNodes.add(id);
    const node = nodesById.get(id);
    const name = nameOf(id);
    const belongsToBundle = node && isBundleFrame(node.callFrame);
    if ((belongsToBundle || name === '(garbage collector)') && !seenNames.has(name)) {
      seenNames.add(name);
      onStackByFunction.set(name, (onStackByFunction.get(name) || 0) + microseconds);
    }
    id = parents.get(id);
  }
}

console.log(`\nSampled time: ${(total / 1000).toFixed(0)}ms / ${profile.samples.length} samples`);
console.log('\nInclusive on-stack time (primary phase view; rows overlap):\n');
[...onStackByFunction.entries()]
  .filter(
    ([name]) =>
      !synthetic.test(name) && !wrapper.test(name) && !infrastructure.test(name)
  )
  .sort((left, right) => right[1] - left[1])
  .slice(0, topN)
  .forEach(([name, inclusive]) => console.log(`${percent(inclusive)} ${milliseconds(inclusive)}  ${name}`));

const solverPhases = [
  'Internal.Solver.velocityNonFrictionGroup',
  'Internal.Solver.solveVelocityNormals',
  'Internal.Solver.solvePointNormals',
  'Internal.Solver.velocityFrictionGroup',
  'Internal.Solver.solveVelocityFrictions',
];
if (solverPhases.some((name) => onStackByFunction.has(name))) {
  console.log('\nSolver attribution (self / inclusive on-stack):\n');
  for (const name of solverPhases) {
    const inclusive = onStackByFunction.get(name) || 0;
    if (inclusive === 0) continue;
    const self = byFunction.get(name) || 0;
    console.log(
      `${percent(self)} ${milliseconds(self)} self  ` +
        `${percent(inclusive)} ${milliseconds(inclusive)} inclusive  ${name}`
    );
  }
}

console.log('\nLeaf self hotspots (callee time excluded; inclusive value shown for context):\n');
[...byFunction.entries()]
  .sort((left, right) => right[1] - left[1])
  .slice(0, topN)
  .forEach(([name, self]) => {
    const inclusive = onStackByFunction.get(name) || self;
    console.log(
      `${percent(self)} ${milliseconds(self)} self  ` +
        `${percent(inclusive)} ${milliseconds(inclusive)} inclusive  ${name}`
    );
  });

function nearestCaller(id) {
  let current = parents.get(id);
  while (current != null && wrapper.test(nameOf(current))) current = parents.get(current);
  return current == null ? '(root)' : nameOf(current);
}

function attribute(helper) {
  const callers = new Map();
  let helperTotal = 0;
  for (const [id, self] of selfByNode) {
    if (nameOf(id) !== helper) continue;
    helperTotal += self;
    const caller = nearestCaller(id);
    callers.set(caller, (callers.get(caller) || 0) + self);
  }
  if (helperTotal === 0) return;
  console.log(`\n${helper}: ${milliseconds(helperTotal)} (${percent(helperTotal)})`);
  [...callers.entries()]
    .sort((left, right) => right[1] - left[1])
    .slice(0, 12)
    .forEach(([name, self]) => console.log(`  ${percent(self)} ${milliseconds(self)} <- ${name}`));
}

[
  '_Utils_update',
  '_Utils_cmp',
  '_Utils_eq',
  'A7',
  'Internal.Solver.applyVelocityBody1',
  'Internal.Solver.applyVelocityBody2',
  'Internal.Solver.coulombCaps',
  'Internal.Solver.solveRolling',
].forEach(attribute);

const garbageCollection = byFunction.get('(garbage collector)') || 0;
if (garbageCollection > 0) {
  console.log(
    '\nGC samples have no allocating JavaScript frame in a V8 CPU profile; ' +
      'use the heap profile and --trace-gc to investigate them.'
  );
}
