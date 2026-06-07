-- | ignore

import "base"

-- Moments on a symmetric sample: forces m1 = m3 = mu1 = 0 and a known
-- excess kurtosis, exercising the fused single-pass (d2, d2*d, d2*d2) rewrite.
-- ==
-- entry: test_moments_symmetric
-- input { [-2.0, -1.0, 0.0, 1.0, 2.0] }
-- output { 0.0 2.0 0.0 6.8 1.4142135623730951 0.0 -1.3000000000000005 }
entry test_moments_symmetric (v: []f64): (f64,f64,f64,f64,f64,f64,f64) = moments v

-- Moments on an asymmetric sample: nonzero skew (mu1) and excess kurtosis
-- (mu2), so every component is pinned independently.
-- ==
-- entry: test_moments_asymmetric
-- input { [0.0, 0.0, 0.0, 0.0, 3.0] }
-- output { 0.6 1.44 2.5919999999999996 6.739199999999999 1.2 1.4999999999999998 0.25 }
entry test_moments_asymmetric (v: []f64): (f64,f64,f64,f64,f64,f64,f64) = moments v

-- Rolling population stddev (Annex IV, 10): pins the O(n) prefix-sum rewrite.
-- t = 0.5 selects the window-21 / quantile-0.99 path. The per-window stddevs
-- were cross-checked against a naive O(n*w) reference.
-- ==
-- entry: test_sigma_strs
-- input { [1.0, 1.55, 1.05, 1.6, 1.1, 1.9, 1.15, 1.95, 1.2, 2.0, 1.5, 2.05, 1.55, 0.8, 1.6, 1.1, 1.65, 1.15, 1.7, 1.2, 2.0, 1.25, 2.05, 1.3, 2.1]
--          0.5 }
-- output { 0.3812498838332976 }
entry test_sigma_strs (v: []f64) (t: f64): f64 = sigma_strs t v

-- Log returns (Annex II, 22a): consecutive ratios of e^k give unit returns.
-- ==
-- entry: test_returns
-- input { [1.0, 2.718281828459045, 7.38905609893065] }
-- output { [1.0, 1.0] }
entry test_returns (v: []f64): []f64 = returns v

-- Market Risk Measure (Annex II, 2): walks every bucket boundary, checking
-- the < vs <= edges at 0.005/0.05/0.12/0.2/0.3/0.8.
-- ==
-- entry: test_mrm
-- input  { [0.004, 0.005, 0.0499, 0.05, 0.119, 0.12, 0.199, 0.2, 0.299, 0.3, 0.799, 0.8, 1.0] }
-- output { [1i64, 2i64, 2i64, 3i64, 3i64, 4i64, 4i64, 5i64, 5i64, 6i64, 6i64, 7i64, 7i64] }
entry test_mrm (vs: []f64): []i64 = map market_risk_measure vs
