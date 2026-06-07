-- | ignore

import "base"
import "category2"

--
-- Example from the document, page 8:
-- https://esas-joint-committee.europa.eu/Publications/Technical%20Standards/JC%202017%2049%20(PRIIPs_flow_diagram_risk_reward).pdf
-- Moments (Trading days per year 256, under paragraph 10 of Annex II)
-- M0:  1280          Number of observations in the period 256*5=1280
-- M1:  0,0003389     Mean of all the observed returns in the sample (daily)
-- M2:  0,000149905   Second Moment Volatility 0,01224357
-- M3: -6,44479E-07   Third Moment Skew -0,351143435
-- M4:  1,46705E-07   Fourth Moment Excess Kurtosis
-- # Market Risk
-- RHP (Recommended Holding Period expressed in years): 1
-- Number of Days:      256
-- VaR (Return Space): -0,4053
-- VEV Return Space:    0,1969

-- ==
-- entry: test_moments
-- compiled input @ data_SX5E.in
-- output { 3027.870319209062 133007.38828307952 -1.590255977359295e7 4.950404188643979e10 364.70177992858703 -0.3278335435110392 -0.20173314791222907 }

entry test_moments (v: []f64): (f64, f64, f64, f64, f64, f64, f64) = moments v
-- ==

-- ==
-- entry: test_category2
-- compiled input @ data_SX5E.in
-- output { -0.411746 0.199975 4i64 1i64 [1.384678,1.073437,0.832576,0.335831] }
entry test_category2 (v: []f64): (f64, f64, i64, i64, [4]f64) =
  let (var, vev, mrm, sce) = category2 1.0 v
   in (var, vev, mrm, length sce, sce[0])
-- ==

-- t = 2: t <= 3 branch, two scenario arrays (1 year + RHP).
-- ==
-- entry: test_category2_t2
-- compiled input @ data_SX5E.in
-- output { -0.5929182853075882 0.1996047782994258 4i64 2i64 }
entry test_category2_t2 (v: []f64): (f64, f64, i64, i64) =
  let (var, vev, mrm, sce) = category2 2.0 v
   in (var, vev, mrm, length sce)
-- ==

-- t = 5: t > 3 branch, three scenario arrays (1 year + half RHP + RHP).
-- ==
-- entry: test_category2_t5
-- compiled input @ data_SX5E.in
-- output { -0.9725357608960852 0.19929326550832113 4i64 3i64 }
entry test_category2_t5 (v: []f64): (f64, f64, i64, i64) =
  let (var, vev, mrm, sce) = category2 5.0 v
   in (var, vev, mrm, length sce)
-- ==
