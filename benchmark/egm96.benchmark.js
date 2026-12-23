/*
 * Benchmarks of the built egm96-universal library.
 * Run with: npm run benchmark
 *
 * Timings are engine-dependent; run this on your target runtime (Node, browser
 * or Hermes) to get representative numbers.
 */

const cp = require('child_process')
const path = require('path')
const { performance } = require('perf_hooks')

const ROOT = path.join(__dirname, '..')
const DIST = './dist/egm96-universal.cjs.js'
const REPEATS = 10

const median = (values) => {
  const sorted = [...values].sort((a, b) => a - b)
  return sorted[Math.floor(sorted.length / 2)]
}

// Load in a fresh process each time so module caching does not hide decoding.
const loadCode = `
  const { performance } = require('perf_hooks')
  const start = performance.now()
  const egm96 = require('${DIST}')
  egm96.meanSeaLevel(50.7129201, 5.6688935)
  console.log((performance.now() - start).toString())
`
const loadTimes = []
for (let i = 0; i < REPEATS; i++) {
  loadTimes.push(parseFloat(cp.execFileSync(process.execPath, ['-e', loadCode], {
    cwd: ROOT,
    encoding: 'utf8'
  })))
}
console.log(`Module load + first meanSeaLevel call (lazy base64 decode), median of ${REPEATS} cold processes: ${median(loadTimes).toFixed(2)} ms`)

const egm96 = require(path.join(ROOT, DIST))

// 10,000 deterministic coordinates spread over the globe.
const samples = []
let seed = 42
for (let i = 0; i < 10000; i++) {
  seed = (seed * 1103515245 + 12345) & 0x7fffffff
  const lat = -89.9 + (seed / 0x7fffffff) * 179.8
  seed = (seed * 1103515245 + 12345) & 0x7fffffff
  const lon = -180 + (seed / 0x7fffffff) * 360
  samples.push([lat, lon])
}

const lookupTimes = []
for (let i = 0; i < REPEATS; i++) {
  const start = performance.now()
  for (const [lat, lon] of samples) {
    egm96.meanSeaLevel(lat, lon)
  }
  lookupTimes.push(performance.now() - start)
}
const lookupMs = median(lookupTimes)
console.log(`meanSeaLevel (${samples.length} calls), median of ${REPEATS} runs: ${lookupMs.toFixed(2)} ms (${(lookupMs / samples.length * 1000).toFixed(2)} us/call)`)
