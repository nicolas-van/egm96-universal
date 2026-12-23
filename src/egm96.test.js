
import * as egm96 from './egm96'

test('extremes', () => {
  expect(egm96.meanSeaLevel(-90, -180)).not.toBeNull()
  expect(egm96.meanSeaLevel(90, -180)).not.toBeNull()
  expect(egm96.meanSeaLevel(-90, 180)).not.toBeNull()
  expect(egm96.meanSeaLevel(90, 180)).not.toBeNull()
})

test('conversion', () => {
  expect(egm96.egm96ToEllipsoid(50.7129201, 5.6688935, 55.231)).toBeCloseTo(101.698, 3)
  expect(egm96.ellipsoidToEgm96(50.7129201, 5.6688935, 101.698)).toBeCloseTo(55.231, 3)
})

test('atob fallback when Uint8Array.fromBase64 is unavailable', () => {
  const fromBase64 = Uint8Array.fromBase64
  const expected = [
    egm96.meanSeaLevel(50.7129201, 5.6688935),
    egm96.meanSeaLevel(-90, -180),
    egm96.meanSeaLevel(90, 180)
  ]
  try {
    delete Uint8Array.fromBase64
    jest.resetModules()
    const fallback = require('./egm96')
    expect([
      fallback.meanSeaLevel(50.7129201, 5.6688935),
      fallback.meanSeaLevel(-90, -180),
      fallback.meanSeaLevel(90, 180)
    ]).toEqual(expected)
  } finally {
    Uint8Array.fromBase64 = fromBase64
    jest.resetModules()
  }
})

test('decodes base64 lazily by page and caches decoded pages', () => {
  const nativeFromBase64 = Uint8Array.fromBase64
  const nativeAtob = global.atob
  const data = require('./data').default
  const full = nativeFromBase64 ? nativeFromBase64(data) : Buffer.from(data, 'base64')
  const fullView = new DataView(full.buffer, full.byteOffset, full.byteLength)

  // Node < 25 has no Uint8Array.fromBase64 and uses the atob fallback instead.
  const spy = nativeFromBase64
    ? jest.fn((str) => nativeFromBase64(str))
    : jest.fn((str) => nativeAtob(str))
  if (nativeFromBase64) Uint8Array.fromBase64 = spy
  else global.atob = spy
  try {
    jest.resetModules()
    const lazy = require('./egm96')

    expect(spy).toHaveBeenCalledTimes(0)
    expect(lazy.meanSeaLevel(50.7129201, 5.6688935)).toBeCloseTo(46.467, 3)
    const decodedOnFirstCall = spy.mock.calls.length
    expect(decodedOnFirstCall).toBeGreaterThan(0)
    expect(decodedOnFirstCall).toBeLessThan(10)

    for (let i = 0; i < 10; i++) {
      lazy.meanSeaLevel(50.7129201, 5.6688935)
    }
    expect(spy).toHaveBeenCalledTimes(decodedOnFirstCall)

    // Check the first and last value of every decoded page against a full decode.
    const numValues = full.length / 2
    const valuesPerPage = 240
    for (let page = 0; page < Math.ceil(numValues / valuesPerPage); page++) {
      for (const id of [page * valuesPerPage, Math.min((page + 1) * valuesPerPage - 1, numValues - 1)]) {
        const lat = 90 - Math.floor(id / 1440) * 0.25
        const lon = (id % 1440) * 0.25
        const expected = fullView.getInt16(id * 2, false) / 100
        expect(lazy.meanSeaLevel(lat, lon)).toBeCloseTo(expected, 6)
      }
    }
  } finally {
    if (nativeFromBase64) Uint8Array.fromBase64 = nativeFromBase64
    else global.atob = nativeAtob
    jest.resetModules()
  }
})
