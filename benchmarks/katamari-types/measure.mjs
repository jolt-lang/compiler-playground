// Each invocation runs one fresh compiler output. Keep instrumentation out of
// the timed process, where the compiler has also minified the helper names.
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { performance } from "node:perf_hooks";

const mode = process.argv[2];
const source = readFileSync(0, "utf8");

function countCalls() {
  const hits = {
    isString: 0, countSite: 0, persistentBang: 0, arrayMapOfLiteral: 0, getSite: 0,
    bufToVector: 0, bufMapvInPlace: 0, bufFiltervInPlace: 0,
  };
  const js = source
    .replace(/\brt\$(countSite|isString|arrayMapOfLiteral|getSite)\(/g, (_, name) => "(hits." + name + "++, rt$" + name + ")(")
    .replace(
      /function (persistentBang|bufToVector|bufMapvInPlace|bufFiltervInPlace)\([^)]*\)\s*\{/g,
      (header, name) => header + " hits." + name + "++;",
    );
  new Function("hits", js)(hits);
  for (const name of Object.keys(hits)) hits[name] = 0;
  const result = globalThis.__ktBench();
  const observed = { ...hits };
  assert.equal(globalThis.__ktBenchSum(result), 48);
  return observed;
}

function median(values) {
  return values.sort((a, b) => a - b)[Math.floor(values.length / 2)];
}

function measure() {
  new Function(source)();
  const { __ktBench: bench, __ktBenchSum: sum, __ktOut: sample } = globalThis;
  if (mode === "pipeline") {
    assert.equal(sample, "[3 2 0]");
    assert.equal(globalThis.__ktBenchOut, "[3 2 0 5 1 4 0 8 1 3 2 0 5 1 4 0 8 1]");
  } else {
    assert.equal(mode, "visitor");
    assert.equal(sample, "[false true true false true false]");
  }
  // Observe one result per batch outside the timing interval, so reducing the
  // vector does not become part of the measured pipeline.
  const verify = mode === "pipeline"
    ? (v) => assert.equal(sum(v), 48)
    : (v) => assert.equal(v, 12);
  let last;
  for (let i = 0; i < 200; i++) last = bench();
  verify(last);
  const times = [];
  for (let r = 0; r < 7; r++) {
    const start = performance.now();
    for (let i = 0; i < 2000; i++) last = bench();
    times.push(performance.now() - start);
    verify(last);
  }

  // V8 may collect in this interval. This is a heap-growth proxy.
  const growth = [];
  for (let r = 0; r < 5; r++) {
    globalThis.gc();
    const before = process.memoryUsage().heapUsed;
    for (let i = 0; i < 200; i++) last = bench();
    growth.push((process.memoryUsage().heapUsed - before) / 200);
    verify(last);
  }
  return { ms: median(times), heapBytes: Math.round(median(growth)) };
}

console.log(JSON.stringify(mode === "counts" ? countCalls() : measure()));
