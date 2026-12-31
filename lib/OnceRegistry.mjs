export { OnceRegistry }

class OnceRegistry {
  constructor(max_keys) {
    if (!Number.isInteger(max_keys) || max_keys < 1) {
      throw new TypeError(`Expected argument max_keys to be a positive integer, got: ${max_keys}`);
    }

    this.max_keys = max_keys;
    this.keys = new Set();
  }

  claim(key) {
    if (this.is_full() || this.keys.has(key)) return false;
    this.keys.add(key);
    return true;
  }

  is_full() {
    return this.keys.size >= this.max_keys;
  }
}
