# Simulated Auto Insurance Frequency Data (zz_auto_sim_freq)

Simulated data to imitate some aspects of frequency rating for auto insurance, with known ground truth relativities.

## Overview

- **1,000,000 rows** × 93 columns
- Base frequency: 5%, with age/gender relativities (e.g. 4.65× for 17-year-old male)
- 20 uncorrelated noise features (only `noncor_1` has a true effect)
- 20 correlated noise features (pairwise r=0.8, only `cor_1` has a true effect)
- Ground truth columns (`gt_*`) allow direct comparison of model output to truth
- Claims simulated from Poisson; severity from Gamma

## Purpose

Designed for teaching GLM model selection and performance metric evaluation as part of CAS Monograph 16 case studies. When the ground truth is known, students can evaluate how well their models recover the true relativities.

## Installation

```r
# install.packages("devtools")
devtools::install_github("alanchalk/zz_auto_sim_freq")
```

## Usage

```r
library(zz.auto.sim.freq)
data(dt_sims)
str(dt_sims)
```

## License

MIT
