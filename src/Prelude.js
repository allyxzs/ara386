// Primitivas do Prelude mínimo do ARA 386 (ver Prelude.purs).
export const unit = undefined;

export const primStringAppend = (a) => (b) => a + b;
export const primArrayAppend = (a) => (b) => a.concat(b);

export const primIntAdd = (a) => (b) => (a + b) | 0;
export const primIntMul = (a) => (b) => Math.imul(a, b);
export const primIntSub = (a) => (b) => (a - b) | 0;
export const primIntDiv = (a) => (b) => (b === 0 ? 0 : Math.trunc(a / b)) | 0;
export const primIntMod = (a) => (b) => {
  if (b === 0) return 0;
  const r = Math.abs(a) % Math.abs(b);
  return (a < 0 ? -r : r) | 0;
};
export const primIntDegree = (a) => Math.min(Math.abs(a), 2147483647);

export const primNumberAdd = (a) => (b) => a + b;
export const primNumberMul = (a) => (b) => a * b;
export const primNumberSub = (a) => (b) => a - b;
export const primNumberDiv = (a) => (b) => a / b;

export const primIntEq = (a) => (b) => a === b;
export const primNumberEq = (a) => (b) => a === b;
export const primStringEq = (a) => (b) => a === b;
export const primBooleanEq = (a) => (b) => a === b;
export const primCharEq = (a) => (b) => a === b;

export const primIntLt = (a) => (b) => a < b;
export const primNumberLt = (a) => (b) => a < b;
export const primStringLt = (a) => (b) => a < b;

export const primShowInt = (a) => String(a);
export const primShowNumber = (a) => String(a);
export const primShowString = (a) => JSON.stringify(a);
export const primShowBoolean = (a) => (a ? "true" : "false");
