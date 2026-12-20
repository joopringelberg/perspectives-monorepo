const transactionBundles = new WeakMap();

export const lookupTransactionBundle = scope => key => () =>
  transactionBundles.get(scope)?.get(key) ?? null;

export const rememberTransactionBundle = scope => key => bundle => () => {
  let bundles = transactionBundles.get(scope);
  if (!bundles) {
    bundles = new Map();
    transactionBundles.set(scope, bundles);
  }
  bundles.delete(key);
  bundles.set(key, bundle);
  if (bundles.size > 8) bundles.delete(bundles.keys().next().value);
};

export function sameAttachment(left) {
  return function (right) {
    return async function () {
      const bytes = async value => {
        if (value instanceof Uint8Array) return value;
        if (value instanceof ArrayBuffer) return new Uint8Array(value);
        if (typeof value?.arrayBuffer === "function") return new Uint8Array(await value.arrayBuffer());
        throw new Error("Unsupported model attachment body");
      };
      const a = await bytes(left);
      const b = await bytes(right);
      return a.length === b.length && a.every((value, index) => value === b[index]);
    };
  };
}

export function sameDocument(left) {
  return function (right) {
    const equal = (a, b) => {
      if (a === b) return true;
      if (!a || !b || typeof a !== "object" || typeof b !== "object") return false;
      if (Array.isArray(a) !== Array.isArray(b)) return false;
      const keys = Object.keys(a);
      return keys.length === Object.keys(b).length &&
        keys.every(key => Object.prototype.hasOwnProperty.call(b, key) && equal(a[key], b[key]));
    };
    return equal(JSON.parse(left), JSON.parse(right));
  };
}
