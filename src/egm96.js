
import data from './data'

const decodeBase64 = (str) => {
  if (typeof Uint8Array.fromBase64 === 'function') {
    return Uint8Array.fromBase64(str)
  }
  // Fallback for runtimes without Uint8Array.fromBase64 (older browsers, Node and Hermes).
  const binary = atob(str)
  const bytes = new Uint8Array(binary.length)
  for (let i = 0; i < binary.length; i++) {
    bytes[i] = binary.charCodeAt(i)
  }
  return bytes
}

// Decode the base64 grid lazily in pages instead of all at once at module load.
// A page is 640 base64 chars = 480 bytes = 240 Int16 values, which divides the
// grid exactly (4,326 pages) and aligns with both 4-char base64 groups and
// 2-byte values.
const CHARS_PER_PAGE = 640
const VALUES_PER_PAGE = 240
const NUM_ROWS = 721
const NUM_COLS = 1440

// Cache of decoded pages, keyed by page index. Each entry is a DataView over
// its own Uint8Array; pages are decoded once, on first access.
const pageCache = {}

const getData = (id) => {
  if (id < 0 || id >= NUM_ROWS * NUM_COLS) {
    throw new RangeError('Offset is outside the bounds of the DataView')
  }
  const page = Math.floor(id / VALUES_PER_PAGE)
  let dt = pageCache[page]
  if (dt === undefined) {
    const start = page * CHARS_PER_PAGE
    const bytes = decodeBase64(data.slice(start, start + CHARS_PER_PAGE))
    dt = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength)
    pageCache[page] = dt
  }
  return dt.getInt16((id - page * VALUES_PER_PAGE) * 2, false)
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
