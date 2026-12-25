#!/usr/bin/env node
'use strict';
const fs = require('node:fs');
const path = require('node:path');
const Module = require('node:module');
const { spawnSync } = require('node:child_process');

const testsDir = __dirname;
const testFiles = fs.readdirSync(testsDir)
  .filter(name => name.endsWith('.test.cjs'))
  .sort()
  .map(name => path.join(testsDir, name));

if (!testFiles.length) {
  console.log('No test files found.');
  process.exit(0);
}

let hasNativeTest = false;
try {
  const major = Number(process.versions.node.split('.')[0]);
  if (major >= 18) {
    require('node:test');
    hasNativeTest = true;
  }
} catch {
  hasNativeTest = false;
}

if (hasNativeTest) {
  const result = spawnSync(process.execPath, ['--test', ...testFiles], { stdio: 'inherit' });
  process.exit(result.status ?? 1);
}

const queue = [];
const registerTest = (name, fn) => {
  queue.push({ name, fn });
};

const originalLoad = Module._load;
Module._load = function patchedLoad(request, parent, isMain) {
  if (request === 'node:test') return registerTest;
  return originalLoad.apply(this, arguments);
};

for (const file of testFiles) {
  require(file);
}

Module._load = originalLoad;

(async () => {
  let passed = 0;
  let failed = 0;
  for (const entry of queue) {
    try {
      await entry.fn();
      passed++;
      console.log(`PASS ${entry.name}`);
    } catch (error) {
      failed++;
      console.error(`FAIL ${entry.name}`);
      console.error(error && error.stack ? error.stack : String(error));
    }
  }
  console.log(`\nTests: ${passed} passed, ${failed} failed, ${queue.length} total`);
  process.exit(failed ? 1 : 0);
})();
