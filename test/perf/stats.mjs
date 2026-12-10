/* Statistics for the perf tools in this directory. Pure functions, no I/O.
 *
 * Every interval here is a 95% interval. Two kinds are used, and the difference matters:
 *   - batch_means_ci: for a mean (or a rate) over requests that ran under load. Requests that
 *     overlap in time are not independent (one slow request delays its neighbours), so the naive
 *     sd/sqrt(n) interval is too narrow. Batch means splits the run into consecutive batches and
 *     uses the spread between the batch averages, which absorbs that correlation.
 *   - quantile_ci: for a percentile. Distribution-free (order statistics + the binomial), so it
 *     makes no assumption about the shape of the latency distribution. It does assume independent
 *     samples, so under load read it as a lower bound on the real uncertainty.
 */

export {
  mean, variance, stddev, quantile, t_crit_95, batch_means_ci, batch_count, quantile_ci,
  eta_squared, wilson_ci, samples_for_margin, samples_for_margin_iid, Z_95
};

const Z_95 = 1.959964;

// Two-sided 95% Student's t critical values, df 1..30.
const _T_95 = [
  12.706, 4.303, 3.182, 2.776, 2.571, 2.447, 2.365, 2.306, 2.262, 2.228,
  2.201, 2.179, 2.160, 2.145, 2.131, 2.120, 2.110, 2.101, 2.093, 2.086,
  2.080, 2.074, 2.069, 2.064, 2.060, 2.056, 2.052, 2.048, 2.045, 2.042
];

function mean(xs) {
  if (xs.length === 0) return NaN;
  let sum = 0;
  for (const x of xs) sum += x;
  return sum / xs.length;
}

// Sample variance (n - 1 denominator).
function variance(xs) {
  if (xs.length < 2) return NaN;
  const m = mean(xs);
  let ss = 0;
  for (const x of xs) ss += (x - m) * (x - m);
  return ss / (xs.length - 1);
}

function stddev(xs) {
  return Math.sqrt(variance(xs));
}

// Linear-interpolated quantile (the "type 7" definition numpy and R default to). Expects the
// values already sorted ascending.
function quantile(sorted, p) {
  const n = sorted.length;
  if (n === 0) return NaN;
  const h = (n - 1) * p;
  const lo = Math.floor(h);
  const hi = Math.min(n - 1, lo + 1);
  return sorted[lo] + (h - lo) * (sorted[hi] - sorted[lo]);
}

function t_crit_95(df) {
  if (df < 1) return NaN;
  if (df <= 30) return _T_95[df - 1];
  return Z_95 + 2.4 / df; // within 0.003 of the exact value for every df > 30
}

/* How many batches to cut n samples into. Each batch needs enough samples for its average to
 * mean something, and there need to be enough batches to estimate their spread, so below 32
 * samples there is no honest interval to give and this returns 0. */
function batch_count(n) {
  const batches = Math.min(10, Math.floor(n / 8));
  return batches >= 4 ? batches : 0;
}

/* 95% interval for the mean of the batch values (each one a batch average, or a per-slice rate).
 * `relative` is the half-width as a fraction of the mean. */
function batch_means_ci(batch_values) {
  const b = batch_values.length;
  if (b < 2) return null;
  const m = mean(batch_values);
  const half = t_crit_95(b - 1) * stddev(batch_values) / Math.sqrt(b);
  return { mean: m, half: half, lo: m - half, hi: m + half, relative: m !== 0 ? half / Math.abs(m) : NaN, batches: b };
}

/* Distribution-free 95% interval for the p-quantile, from the order statistics: the number of
 * samples at or below the true quantile is Binomial(n, p), so [x_(l), x_(u)] covers it with
 * probability CDF(u - 1) - CDF(l - 1). A bound is null when no order statistic can provide it:
 * with too few samples the upper bound of a high percentile lies beyond the largest value seen
 * (a p99 has no upper bound until n >= 368). */
function quantile_ci(sorted, p) {
  const n = sorted.length;
  if (n === 0 || p <= 0 || p >= 1) return { lo: null, hi: null };
  const alpha = 0.05;
  const log_odds = Math.log(p) - Math.log1p(-p);
  let log_pmf = n * Math.log1p(-p); // log P(N = 0)
  let cdf = 0;
  let l = 0;
  let u = 0;
  for (let k = 0; k < n; k++) {
    cdf += Math.exp(log_pmf); // P(N <= k)
    if (cdf <= alpha / 2) l = k + 1;
    if (u === 0 && cdf >= 1 - alpha / 2) u = k + 1;
    log_pmf += Math.log((n - k) / (k + 1)) + log_odds;
  }
  return { lo: l > 0 ? sorted[l - 1] : null, hi: u > 0 ? sorted[u - 1] : null };
}

/* Share of the total variance that lies between groups rather than within them (eta squared,
 * from a one-way decomposition). `groups` is an iterable of arrays. Near 1: the groups differ and
 * repeats of one group agree, so more distinct groups is what buys precision. Near 0: the noise
 * is within a group, so more repeats is. */
function eta_squared(groups) {
  const all = [];
  for (const g of groups) all.push(...g);
  if (all.length < 2) return NaN;
  const grand = mean(all);
  let ss_total = 0;
  for (const x of all) ss_total += (x - grand) * (x - grand);
  if (ss_total === 0) return NaN;
  let ss_between = 0;
  for (const g of groups) {
    if (g.length === 0) continue;
    const d = mean(g) - grand;
    ss_between += g.length * d * d;
  }
  return ss_between / ss_total;
}

// Wilson 95% interval for a proportion (k of n). Behaves at k = 0, unlike the normal interval.
function wilson_ci(k, n) {
  if (n === 0) return { lo: NaN, hi: NaN };
  const z2 = Z_95 * Z_95;
  const p = k / n;
  const centre = (p + z2 / (2 * n)) / (1 + z2 / n);
  const half = (Z_95 / (1 + z2 / n)) * Math.sqrt(p * (1 - p) / n + z2 / (4 * n * n));
  return { lo: Math.max(0, centre - half), hi: Math.min(1, centre + half) };
}

/* Samples needed to bring a relative margin down to `target`, given the margin this run achieved
 * with n samples. A margin shrinks as 1/sqrt(n), so this needs no assumption beyond "more of the
 * same": it inherits whatever correlation the achieved margin already accounts for. */
function samples_for_margin(n, achieved_relative, target) {
  return Math.ceil(n * (achieved_relative / target) ** 2);
}

// The textbook version, for when there is no achieved margin to scale from: independent samples
// with coefficient of variation cv.
function samples_for_margin_iid(cv, target) {
  return Math.ceil((Z_95 * cv / target) ** 2);
}
