/** A number as the simulator shows it: integers as they are, others with about four digits. */
export function formatNumber(value: number) {
  if (value === Infinity) return "∞";
  if (value === -Infinity) return "-∞";
  if (!Number.isFinite(value)) return "n/a";
  if (Number.isInteger(value) && Math.abs(value) < 100000) return String(value);
  if (Math.abs(value) >= 1000 || Math.abs(value) < 0.001) return value.toExponential(2);
  return Number(value.toFixed(4)).toString();
}

/** A number on an axis or in a label, with a true minus sign. */
export function minus(text: string | number) {
  return String(text).replace(/^-/, "−");
}

/** A count with its thousands separated by a narrow space, as `10 000`. */
export function thin(count: number) {
  return count.toLocaleString("en-US").replaceAll(",", " ");
}

/** A statistic as the simulator shows it: four decimals, or three digits with an exponent. */
export function formatStat(value: number) {
  if (Number.isNaN(value)) return "–";
  if (value === 0) return "0";
  if (!Number.isFinite(value)) return value > 0 ? "∞" : "−∞";
  const size = Math.abs(value);
  const text = size >= 1e-3 && size < 1e5 ? value.toFixed(4) : value.toExponential(2);
  return minus(text);
}

/** A mean or a variance of `n` returned numbers, as Lean's CLI prints one that isn't finite. */
export function cliStat(value: number, n: number) {
  if (n === 0) return "–";
  return Number.isFinite(value) ? formatStat(value) : "unavailable (floating-point overflow)";
}
