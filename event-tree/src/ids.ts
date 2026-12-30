const LETTERS = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789'

/** A random ID of 8 letters and digits. */
export const newId = () => Array.from(crypto.getRandomValues(new Uint32Array(8)), (n) => LETTERS[n % 62]).join('')
