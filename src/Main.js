// FFI do ARA 386: apenas entrada/saída e primitivas de Array/String.
// Toda a matemática das tranças vive em Main.purs.
export const argv = () => process.argv.slice(2);
export const printStr = (s) => () => {
  process.stdout.write(s);
};
export const setExitCode = (n) => () => {
  process.exitCode = n;
};
export const bindIO = (m) => (f) => () => f(m())();
export const pureIO = (a) => () => a;
export const mapIO = (f) => (m) => () => f(m());

export const arrLength = (xs) => xs.length;
export const arrIndex = (xs) => (i) => xs[i];
export const arrSlice = (xs) => (a) => (b) => xs.slice(a, b);
export const arrCons = (x) => (xs) => [x].concat(xs);
export const arrSnoc = (xs) => (x) => xs.concat([x]);
export const arrReverse = (xs) => xs.slice().reverse();

export const strLength = (s) => s.length;
export const strSlice = (s) => (a) => (b) => s.slice(a, b);
export const strIndexOf = (s) => (sub) => s.indexOf(sub);
export const strSplit = (s) => (sep) => (s === "" ? [] : s.split(sep));
export const strReplaceAll = (s) => (a) => (b) => s.split(a).join(b);
export const parseIntOr = (s) => (fallback) => {
  if (!/^[+-]?\d+$/.test(s.trim())) return fallback;
  const n = Number.parseInt(s.trim(), 10);
  return Number.isSafeInteger(n) ? n : fallback;
};
export const intToNumber = (n) => n;
export const formatFixed = (x) => (digits) => x.toFixed(digits);
