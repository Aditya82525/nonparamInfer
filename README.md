# nonparamInfer

> A clean, consistent R package for non-parametric statistical inference and kernel density estimation.

---

## Features

| Function | Test | When to Use |
|---|---|---|
| `wilcoxon_rank_sum()` | Wilcoxon Rank-Sum (Mann-Whitney U) | Two independent samples — non-parametric alternative to two-sample *t*-test |
| `wilcoxon_signed_rank()` | Wilcoxon Signed-Rank | One-sample or paired samples — alternative to one-sample / paired *t*-test |
| `kruskal_wallis()` | Kruskal-Wallis | ≥ 3 independent groups — alternative to one-way ANOVA |
| `friedman_test()` | Friedman | Repeated measures / blocked design — alternative to repeated-measures ANOVA |
| `ks_test()` | Kolmogorov-Smirnov | Goodness-of-fit (one-sample) or distribution comparison (two-sample) |
| `spearman_cor()` | Spearman's ρ | Monotonic association, robust to outliers |
| `kendall_cor()` | Kendall's τ | Monotonic association with ties or small *n* |
| `kde_plot()` | KDE Visualization | Density estimation with Gaussian / Epanechnikov / Uniform kernels |

---

## Installation

### Step 1 — Install build tools (once)

```r
install.packages(c("devtools", "roxygen2", "usethis"))
```

### Step 2 — Build and install `nonparamInfer`

```r
# From within R, with the nonparamInfer/ folder in your working directory:
source("nonparamInfer/install_package.R")
```

**Or manually:**

```r
library(devtools)
pkg <- "path/to/nonparamInfer"   # <-- set this
document(pkg)
install(pkg)
```

### Step 3 — Load

```r
library(nonparamInfer)
```

---

## Quick Start

```r
library(nonparamInfer)
set.seed(42)

# ── Wilcoxon Rank-Sum ──────────────────────────────────────────────────────
group_a <- c(12, 15, 14, 10, 13, 17)
group_b <- c(20, 22, 18, 25, 19, 23)
wilcoxon_rank_sum(group_a, group_b)
#>
#>   Wilcoxon Rank-Sum Test (Mann-Whitney U)
#>
#> data: group_a and group_b
#> W = 0,  p-value = 0.002165
#> alternative hypothesis: two.sided

# ── Wilcoxon Signed-Rank (paired) ─────────────────────────────────────────
before <- c(200, 220, 215, 198, 230)
after  <- c(185, 200, 210, 190, 215)
wilcoxon_signed_rank(before, after)

# ── Kruskal-Wallis ─────────────────────────────────────────────────────────
scores <- c(2.1, 2.5, 1.8, 2.3,  3.1, 3.5, 2.9, 3.3,  4.0, 4.5, 3.8, 4.2)
groups <- factor(rep(c("A", "B", "C"), each = 4))
kruskal_wallis(scores, groups)

# ── Friedman ───────────────────────────────────────────────────────────────
mat <- matrix(c(6,5,3, 8,7,5, 9,8,6, 5,4,2, 7,6,4),
              nrow = 5, byrow = TRUE)
friedman_test(mat)

# ── Kolmogorov-Smirnov ─────────────────────────────────────────────────────
x <- rnorm(200, mean = 5, sd = 2)
ks_test(x, "norm", mean = 5, sd = 2)     # one-sample
ks_test(rnorm(100), rnorm(100, 1))       # two-sample

# ── Spearman & Kendall ─────────────────────────────────────────────────────
hours  <- 1:10
scores <- c(45, 55, 60, 65, 72, 78, 85, 90, 92, 95)
spearman_cor(hours, scores)
kendall_cor(hours, scores)
```

---

## KDE Visualization

```r
set.seed(1)

# Single sample
bimodal <- c(rnorm(80, -2), rnorm(60, 2))
kde_plot(bimodal, kernel = "gaussian")

# Compare kernels
par(mfrow = c(1, 3))
for (k in c("gaussian", "epanechnikov", "uniform"))
  kde_plot(bimodal, kernel = k, main = k, legend_pos = NULL)
par(mfrow = c(1, 1))

# Multiple groups
groups <- list(
  Control   = rnorm(100, 0,   1),
  Treatment = rnorm(100, 1.5, 1.2),
  Placebo   = rnorm(100, 0.5, 0.9)
)
kde_plot(groups, kernel = "epanechnikov")
```

### Kernel Equations

| Kernel | K(u) | Notes |
|---|---|---|
| Gaussian | φ(u) | Infinitely smooth; most common |
| Epanechnikov | ¾(1−u²)·𝟏(|u|≤1) | MSE-optimal; compact support |
| Uniform | ½·𝟏(|u|≤1) | Rectangular / Naïve estimator |

---

## All Return Values

Every test function returns a `nonparam_result` list with named fields:

```r
res <- wilcoxon_rank_sum(group_a, group_b)
res$statistic    # named numeric — the test statistic
res$p_value      # numeric — the p-value
res$method       # character — human-readable test name
res$alternative  # character — alternative hypothesis string
res$data_name    # character — description of the input data
```

`kde_plot()` invisibly returns the `density` object(s) for custom post-processing.

---

## Dependencies

- **R** ≥ 4.0.0
- **Imports**: `stats`, `graphics`, `grDevices` (all base R — no external dependencies)
- **Suggests**: `devtools`, `roxygen2` (build time only)

---

## License

MIT — see `LICENSE` file.
