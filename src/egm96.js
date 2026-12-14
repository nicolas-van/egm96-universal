
import data from './data'

// The grid is read from the base64 text on demand: decoding all of it up front takes several
// hundred ms on a phone, and a lookup needs only 4 values. The text has no padding, so byte b
// is in the 4 characters of group floor(b / 3).
const SEXTETS = new Uint8Array(128)
'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/'
  .split('')
  .forEach((char, index) => { SEXTETS[char.charCodeAt(0)] = index })

const getByte = (byteIndex) => {
  const group = Math.floor(byteIndex / 3)
  const at = group * 4
  const bits = (SEXTETS[data.charCodeAt(at)] << 18) | (SEXTETS[data.charCodeAt(at + 1)] << 12) |
    (SEXTETS[data.charCodeAt(at + 2)] << 6) | SEXTETS[data.charCodeAt(at + 3)]

  return (bits >> (16 - 8 * (byteIndex - group * 3))) & 0xff
}

// Big-endian signed 16-bit value number `id`, with the same RangeError as DataView off the grid.
const getData = (id) => {
  if (id < 0 || id >= NUM_ROWS * NUM_COLS) {
    throw new RangeError('Offset is outside the bounds of the DataView')
  }

  return ((getByte(id * 2) << 24) | (getByte(id * 2 + 1) << 16)) >> 16
}

const getValue = (row, col) => {
  const k = row * NUM_COLS + col

  return getData(k) / 100
}

const degreesToRadians = (degrees) => {
  return degrees * (Math.PI / 180)
}

const normalizeRadians = (rads, center = 0) => {
  return rads - (2 * Math.PI) * Math.floor((rads + Math.PI - center) / (2 * Math.PI))
}

const INTERVAL = degreesToRadians(15 / 60)
const NUM_ROWS = 721
const NUM_COLS = 1440

/**
 * Gets the mean sea level according to the EGM96.
 *
 * @param {number} latitude The latitude in degrees
 * @param {number} longitude The longitude in degrees
 * @returns {number} The mean sea level in meters, relative to the WGS84 ellipsoid.
 */
export function meanSeaLevel (latitude, longitude) {
  const lat = normalizeRadians(degreesToRadians(latitude))
  if (lat > Math.PI || lat < -Math.PI) {
    throw new Error('Invalid latitude')
  }
  const lon = normalizeRadians(degreesToRadians(longitude))

  let topRow = Math.floor(((Math.PI / 2) - lat) / INTERVAL)
  topRow = topRow === NUM_ROWS - 1 ? topRow - 1 : topRow
  const bottomRow = topRow + 1

  const leftCol = Math.floor(normalizeRadians(lon, Math.PI) / INTERVAL)
  const rightCol = (leftCol + 1) % NUM_COLS

  const topLeft = getValue(topRow, leftCol)
  const bottomLeft = getValue(bottomRow, leftCol)
  const bottomRight = getValue(bottomRow, rightCol)
  const topRight = getValue(topRow, rightCol)

  const lonLeft = normalizeRadians(leftCol * INTERVAL)
  const latTop = (Math.PI / 2) - (topRow * INTERVAL)

  const leftProp = (lon - lonLeft) / INTERVAL
  const topProp = (latTop - lat) / INTERVAL

  return bilinearInterpolation(topLeft, bottomLeft, bottomRight, topRight, leftProp, topProp)
}

const bilinearInterpolation = (topLeft, bottomLeft, bottomRight, topRight, x, y) => {
  const top = linearInterpolation(topLeft, topRight, x)
  const bottom = linearInterpolation(bottomLeft, bottomRight, x)

  return linearInterpolation(top, bottom, y)
}

const linearInterpolation = (a, b, prop) => {
  return a + ((b - a) * prop)
}

/**
 * Converts a WGS84's ellipsoid-relative altitude to an EGM96-relative
 * altitude.
 *
 * @param {number} latitude The latitude in degrees
 * @param {number} longitude The longitude in degrees
 * @param {number} altitude The altitude relative to the WGS84's ellipsoid in meters
 * @returns {number} The altitude relative to EGM96 in meters
 */
export function ellipsoidToEgm96 (latitude, longitude, altitude) {
  const ms = meanSeaLevel(latitude, longitude)
  return altitude - ms
}

/**
 * Converts an EGM96-relative altitude to a WGS84's ellipsoid-relative
 * altitude.
 *
 * @param {number} latitude The latitude in degrees
 * @param {number} longitude The longitude in degrees
 * @param {number} altitude The altitude relative to EGM96 in meters
 * @returns {number} The altitude relative to the WGS84's ellipsoid in meters
 */
export function egm96ToEllipsoid (latitude, longitude, altitude) {
  const ms = meanSeaLevel(latitude, longitude)
  return altitude + ms
}
