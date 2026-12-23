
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
