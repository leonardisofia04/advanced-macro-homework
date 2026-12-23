# Homework 2: Firm productivity and misallocation


> **About this file.** My solution to Homework 2 of Advanced
> Macroeconomics (RoME Master’s in Economics, LUISS - EIEF, 2026/2027),
> taught by Prof. Thomas Bourany. The assignment questions and the
> data-loading code were provided (marked in the code); the rest of the
> code and the written answers are mine. The data (Compustat, via WRDS)
> are licensed and not included in this repository. Written in R (4.5.2)
> instead of Python, using data.table, fixest and ggplot2.

# Setup

``` r
# Packages used in this file
library(data.table)  # grouped operations on the panel
library(fixest)      # regressions with fixed effects
library(ggplot2)     # figures
library(knitr)       # tables

# Figure size, a quiet common style and a colour-blind-safe palette (fixed order)
opts_chunk$set(fig.width = 7.5, fig.height = 4.2, dpi = 110)
pal <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac")
theme_set(theme_minimal(base_size = 11) +
  theme(plot.title = element_text(colour = "#191919", face = "bold"),
        axis.title = element_text(colour = "#666666"),
        axis.text = element_text(colour = "#666666"),
        strip.text = element_text(colour = "#191919"),
        legend.position = "top", legend.title = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "#e7e7e7", linewidth = 0.3)))
setFixest_notes(FALSE)
dir.create("../output", showWarnings = FALSE)
```

``` r
# Provided by the instructor (ported to R)
panel <- read.csv("../data/compustat_clean.csv", colClasses = c(gvkey = "character"))
panel$datadate <- as.Date(panel$datadate)
```

# Part 1: Firm-level TFP with Compustat

## 1.1 Loading the data

``` r
# Unique key check
setDT(panel)
setkey(panel, gvkey, fyear)

# Table helper: thousands separators, years printed as text
kbl <- function(x, digits = 2, ...) {
  x <- copy(as.data.table(x))
  yr <- intersect(names(x), c("fyear", "Year"))
  if (length(yr)) x[, (yr) := lapply(.SD, as.character), .SDcols = yr]
  setnames(x, "fyear", "Year", skip_absent = TRUE)
  kable(x, digits = digits, format.args = list(big.mark = ","), ...)
}

# Check: gvkey and fyear identify the observations
stopifnot(anyDuplicated(panel, by = c("gvkey", "fyear")) == 0)
# Check: the file has the 192,167 firm-years of the last step in the assignment's table
stopifnot(nrow(panel) == 192167L)

kbl(data.table(`Firm-years` = nrow(panel),
               Firms = uniqueN(panel$gvkey),
               `Fiscal years` = paste(range(panel$fyear), collapse = "-"),
               `Duplicated (gvkey, fyear) pairs` = sum(duplicated(panel, by = c("gvkey", "fyear")))))
```

| Firm-years |  Firms | Fiscal years | Duplicated (gvkey, fyear) pairs |
|-----------:|-------:|:-------------|--------------------------------:|
|    192,167 | 20,496 | 1987-2025    |                               0 |

**Answer.** The file has 192,167 firm-years for 20,496 firms over
1987-2025, the count in the last row of the assignment’s table, and no
(gvkey, fyear) pair appears twice. Compustat can hold the same firm-year
twice: once in the industrial format (INDL) and once in the
financial-services format (FS), and for some North American firms once
in USD and once in CAD. These rows describe the same accounts in another
layout or currency, so keeping both would double count the firm in
totals, shares and growth rates.

## 1.2 Data dictionary

**Answer.** Definitions from the Compustat and BEA documentation.

| Variable | Definition | Stock or flow | Units |
|:---|:---|:---|:---|
| EXCHG | Code of the stock exchange where the firm’s shares are listed. | Label | Code |
| FIC | Country where the firm is incorporated (USA for the firms kept here). | Label | Code |
| SIC | Four-digit Standard Industrial Classification code of the firm’s main activity, as assigned today. | Label | Code |
| SICH | Historical SIC code, as recorded for that fiscal year. | Label | Code |
| PPEGT | Gross property, plant and equipment: cost of tangible fixed assets before accumulated depreciation. | Stock (end of year) | Millions of current USD |
| PPENT | Net PP&E: PPEGT minus accumulated depreciation, depletion and amortization. | Stock (end of year) | Millions of current USD |
| AQC | Cash paid during the year to acquire other businesses (cash-flow statement). | Flow | Millions of current USD |
| AT | Total assets: book value of all assets at the balance-sheet date. | Stock (end of year) | Millions of current USD |
| SALE | Net sales: gross sales minus returns, discounts and allowances. | Flow | Millions of current USD |
| EMP | Employees reported to shareholders, including foreign subsidiaries; usually a year-end count. | Stock | Thousands of employees |
| COGS | Cost of goods sold: direct costs of the goods and services sold (materials, labor, overhead), without depreciation and SG&A. | Flow | Millions of current USD |
| GDP deflator | Implicit price deflator for GDP, NIPA Table 1.1.9, line 1. | Price index | 2017 = 1 in the file |
| Investment deflator | Implicit price deflator for nonresidential fixed investment, NIPA Table 1.1.9, line 9. | Price index | 2017 = 1 in the file |

## 1.3 Sample selection and capital

``` r
# Sample filters, capital checks and sample description

# (a) Exclude financial firms; the other filters were applied by the instructor
nonfin <- panel[!between(sic4, 6000, 6999)]
setkey(nonfin, gvkey, fyear)
# Check: no financial firms and no utilities are left
stopifnot(!any(between(nonfin$sic4, 6000, 6999)), !any(between(nonfin$sic4, 4900, 4999)))
# Note: the file has no FIC or currency field, so filters (a)i and (a)iv cannot be re-checked here

kbl(data.table(Step = c("Supplied file", "Excluding financial firms (SIC 6000-6999)"),
               `Firm-years` = c(nrow(panel), nrow(nonfin)),
               Firms = c(uniqueN(panel$gvkey), uniqueN(nonfin$gvkey))))
```

| Step                                      | Firm-years |  Firms |
|:------------------------------------------|-----------:|-------:|
| Supplied file                             |    192,167 | 20,496 |
| Excluding financial firms (SIC 6000-6999) |    153,144 | 17,118 |

``` r
# (b) Perpetual inventory: opening capital of t+1 = opening capital of t + real net investment in t
acc <- nonfin[, .(fyear, k_open = k_homework_open, net_inv = net_invest_real,
                  k_next = shift(k_homework_open, type = "lead"),
                  year_next = shift(fyear, type = "lead")), by = gvkey]
acc <- acc[year_next == fyear + 1L & !is.na(k_open + net_inv + k_next)]
acc[, gap := k_next - (k_open + net_inv)]
# CHOICE: the assignment gives no tolerance for this check; we require a relative error below 1e-6
# Check: the accumulation equation holds between consecutive years
stopifnot(all(abs(acc$gap) <= 1e-6 * pmax(abs(acc$k_next), 1)))
kbl(data.table(`Consecutive pairs checked` = nrow(acc), Firms = uniqueN(acc$gvkey),
               `Largest absolute gap (m 2017 USD)` = sprintf("%.1e", max(abs(acc$gap)))))
```

| Consecutive pairs checked |  Firms | Largest absolute gap (m 2017 USD) |
|--------------------------:|-------:|:----------------------------------|
|                   117,230 | 14,313 | 8.7e-10                           |

``` r
# Investment deflator = nominal / real net investment, one value per year
# CHOICE: use firm-years with |real net investment| > 1 million to avoid dividing by values near zero
defl <- nonfin[abs(net_invest_real) > 1 & !is.na(ppent) & !is.na(ppent_open),
               .(ratio = (ppent - ppent_open) / net_invest_real, gdp_price), by = fyear]
defl <- defl[, .(inv_price = median(ratio), spread = max(abs(ratio - median(ratio))),
                 gdp_price = gdp_price[1]), keyby = fyear]
# Check: one deflator per year, equal to 1 in 2017
stopifnot(max(defl$spread) < 1e-6, abs(defl[fyear == 2017, inv_price] - 1) < 1e-6)
kbl(defl[fyear %in% c(1987, 2007, 2017, 2024),
         .(fyear, `GDP deflator` = gdp_price, `Investment deflator` = inv_price,
           `Relative price of investment` = inv_price / gdp_price)], digits = 3)
```

| Year | GDP deflator | Investment deflator | Relative price of investment |
|:-----|-------------:|--------------------:|-----------------------------:|
| 1987 |        0.531 |               0.857 |                        1.614 |
| 2007 |        0.863 |               0.976 |                        1.131 |
| 2017 |        1.000 |               1.000 |                        1.000 |
| 2024 |        1.256 |               1.147 |                        0.913 |

``` r
ggplot(melt(defl, id.vars = "fyear", measure.vars = c("gdp_price", "inv_price")),
       aes(fyear, value, colour = variable)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = pal[1:2],
                      labels = c("GDP deflator", "Nonresidential investment deflator (recovered)")) +
  labs(title = "Price deflators", x = "Fiscal year", y = "Price index (2017 = 1)")
```

![](hw2_solution_files/figure-commonmark/q1-3-1.png)

``` r
# CHOICE: "large firms with a long history" = positive capital in all 39 years and the largest
# median capital; the two firms are shown without identifiers
long <- nonfin[k_homework_open > 0, .(years = .N, med_k = median(k_homework_open)), by = gvkey]
long <- long[years == 39][order(-med_k)][1:2]
two <- merge(nonfin[gvkey %in% long$gvkey], defl[, .(fyear, inv_price)], by = "fyear")
two[, `:=`(firm = fifelse(gvkey == long$gvkey[1], "Firm A", "Firm B"),
           k_end = k_homework_open + net_invest_real,   # constructed capital, end of year
           ppe_real = ppent / inv_price)]                # net PP&E in 2017 prices, end of year
kbl(two[, .(`Capital / deflated net PP&E, 1987` = (k_end / ppe_real)[fyear == 1987],
            `Capital / deflated net PP&E, 2007` = (k_end / ppe_real)[fyear == 2007],
            `Capital / deflated net PP&E, 2024` = (k_end / ppe_real)[fyear == 2024],
            `Largest ratio, 1987-2025` = max(k_end / ppe_real),
            `Year of the largest ratio` = as.character(fyear[which.max(k_end / ppe_real)])), keyby = firm])
```

| firm | Capital / deflated net PP&E, 1987 | Capital / deflated net PP&E, 2007 | Capital / deflated net PP&E, 2024 | Largest ratio, 1987-2025 | Year of the largest ratio |
|:---|---:|---:|---:|---:|:---|
| Firm A | 1.90 | 1.79 | 1.70 | 3.14 | 2009 |
| Firm B | 1.33 | 1.14 | 1.26 | 1.52 | 1995 |

``` r
ggplot(melt(two[, .(firm, fyear, `Constructed capital stock` = k_end / 1000,
                    `Net PP&E deflated by investment prices` = ppe_real / 1000)],
            id.vars = c("firm", "fyear")),
       aes(fyear, value, colour = variable)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~firm, scales = "free_y") +
  scale_colour_manual(values = pal[1:2]) +
  labs(title = "Constructed capital and deflated net PP&E, two large firms",
       x = "Fiscal year", y = "Billions of 2017 USD")
```

![](hw2_solution_files/figure-commonmark/q1-3-2.png)

``` r
# (c) Check: no acquisitions above 5% of assets, positive sales and employment
stopifnot(all(nonfin$acquisition_share <= 0.05, na.rm = TRUE),
          all(nonfin$sale > 0), all(nonfin$emp > 0))
# CHOICE: firm-years with an unknown acquisition ratio are kept, as in the supplied file
kbl(nonfin[, .(`Unknown acquisition ratio` = sum(is.na(acquisition_share)),
               `Share of firm-years (%)` = 100 * mean(is.na(acquisition_share)),
               `Negative ratio (divestitures or data errors)` = sum(acquisition_share < 0, na.rm = TRUE))],
    digits = 1)
```

| Unknown acquisition ratio | Share of firm-years (%) | Negative ratio (divestitures or data errors) |
|---:|---:|---:|
| 6,849 | 4.5 | 3,332 |

``` r
# (d) TFP sample: positive opening capital, and firms with at least two such years
tfp <- nonfin[k_homework_open > 0][, if (.N >= 2) .SD, by = gvkey]
setkey(tfp, gvkey, fyear)
# CHOICE: real sales = nominal sales / GDP deflator; sector = first two digits of sic4
tfp[, `:=`(sic2 = sic4 %/% 100L,
           ly = log(sale / gdp_price),     # real sales, millions of 2017 USD
           lk = log(k_homework_open),      # opening capital, millions of 2017 USD
           ln = log(emp))]                 # employment, thousands

firms_year <- tfp[, .(firms = .N), keyby = fyear]
peak <- firms_year[which.max(firms)]
trough <- firms_year[which.min(firms)]
kbl(data.table(
  Statistic = c("Firm-years", "Firms", "Average firms per year",
                paste0("Fewest firms in a year (", trough$fyear, ")"),
                paste0("Most firms in a year (", peak$fyear, ")"), "SIC2 sectors",
                "Average firms per sector (whole period)", "Average firms per sector-year",
                "Median years per firm", "Median employment (thousands)",
                "Median real sales (m 2017 USD)", "Median opening capital (m 2017 USD)",
                "Firm-years with a fallback SIC code (%)"),
  Value = prettyNum(round(c(
    nrow(tfp), uniqueN(tfp$gvkey), mean(firms_year$firms), trough$firms,
    peak$firms, uniqueN(tfp$sic2), tfp[, uniqueN(gvkey), by = sic2][, mean(V1)],
    tfp[, .N, by = .(sic2, fyear)][, mean(N)], median(tfp[, .N, by = gvkey]$N),
    median(tfp$emp), median(tfp$sale / tfp$gdp_price), median(tfp$k_homework_open),
    100 * mean(tfp$sic_source == "sic_fallback")), 2), big.mark = ",")),
  align = "lr")
```

| Statistic                               |    Value |
|:----------------------------------------|---------:|
| Firm-years                              |  144,718 |
| Firms                                   |   14,593 |
| Average firms per year                  | 3,710.72 |
| Fewest firms in a year (2025)           |    2,349 |
| Most firms in a year (1997)             |    5,240 |
| SIC2 sectors                            |       64 |
| Average firms per sector (whole period) |   272.56 |
| Average firms per sector-year           |    60.48 |
| Median years per firm                   |        7 |
| Median employment (thousands)           |      0.6 |
| Median real sales (m 2017 USD)          |   158.98 |
| Median opening capital (m 2017 USD)     |    30.78 |
| Firm-years with a fallback SIC code (%) |     0.27 |

``` r
ggplot(firms_year, aes(fyear, firms)) +
  geom_line(colour = pal[1], linewidth = 0.8) +
  labs(title = "Firms per year in the TFP sample", x = "Fiscal year", y = "Number of firms")
```

![](hw2_solution_files/figure-commonmark/q1-3-3.png)

**Answer.** **(a)** Dropping financial firms (SIC 6000-6999) leaves
153,144 firm-years and 17,118 firms.

**(b)** The accumulation equation holds on all 117,230 consecutive pairs
(largest gap 8.7e-10 million). From 1987 to 2024 the recovered
investment deflator rises by 34% and the GDP deflator by 137%, so the
relative price of investment falls from 1.61 to 0.91. For both firms the
constructed stock stays above deflated net PP&E, because it starts from
gross PP&E and the initial gap never disappears. The ratio is not
constant: it peaks at 3.14 for firm A in 2009, when its net PP&E
collapses, and at 1.52 for firm B in 1995.

**(c)** Both filters hold. 6,849 firm-years (4.5%) have an unknown
acquisition ratio; we keep them, since a missing AQC or AT is not
evidence of a large acquisition, but a few large ones may remain.

**(d)** The TFP sample has 144,718 firm-years and 14,593 firms, 3,711
per year on average. The count rises from 3,997 in 1987 to 5,240 in
1997, then falls by more than half to 2,349 in 2025. There are 64 SIC2
sectors, with 273 firms each over the whole period (firms that change
sector count in both) and 60 per sector-year. The median firm-year has
600 employees, and the median firm is observed for 7 years.

## 1.4 Estimating firm TFP

``` r
# Production function with firm and year fixed effects
# One elasticity of capital and one of labor per SIC2 sector; SEs clustered by firm
# Integer firm id for the fixed effect: fixef() drops the leading zeros of gvkey in its names
tfp[, firm_id := .GRP, by = gvkey]
m_tfp <- feols(ly ~ i(sic2, lk) + i(sic2, ln) | firm_id + fyear, data = tfp, cluster = ~firm_id)
stopifnot(nobs(m_tfp) == nrow(tfp))   # no observation dropped

# Residual (firm TFP) and firm fixed effect, used again in 1.5 and 1.8
tfp[, eps := resid(m_tfp)]
fe_firm <- fixef(m_tfp)$firm_id
tfp[, mu_i := fe_firm[as.character(firm_id)]]
stopifnot(!anyNA(tfp$mu_i))           # every firm gets its fixed effect

kbl(data.table(Statistic = c("Observations", "Firms", "Years", "SIC2 sectors", "Estimated elasticities",
                             "Collinear terms dropped", "R2", "Within R2 (net of firm and year effects)",
                             "R2 of the firm and year effects alone (implied)", "SD of the residual"),
               Value = prettyNum(round(c(nobs(m_tfp), uniqueN(tfp$gvkey), uniqueN(tfp$fyear),
                                         uniqueN(tfp$sic2), length(coef(m_tfp)),
                                         length(m_tfp$collin.var), r2(m_tfp, "r2"),
                                         r2(m_tfp, "wr2"),
                                         # within R2 = 1 - (1 - R2) / (1 - R2 of the fixed effects alone)
                                         1 - (1 - r2(m_tfp, "r2")) / (1 - r2(m_tfp, "wr2")),
                                         sd(tfp$eps)), 3), big.mark = ",")),
    align = "lr")
```

| Statistic                                       |   Value |
|:------------------------------------------------|--------:|
| Observations                                    | 144,718 |
| Firms                                           |  14,593 |
| Years                                           |      39 |
| SIC2 sectors                                    |      64 |
| Estimated elasticities                          |     128 |
| Collinear terms dropped                         |       0 |
| R2                                              |    0.96 |
| Within R2 (net of firm and year effects)        |   0.521 |
| R2 of the firm and year effects alone (implied) |   0.916 |
| SD of the residual                              |   0.555 |

``` r
# Sector elasticities in a table: one row per sector
el <- data.table(term = names(coef(m_tfp)), coef = coef(m_tfp), se = se(m_tfp))
el[, `:=`(sic2 = as.integer(sub("^sic2::(\\d+):.*$", "\\1", term)), input = sub("^.*:", "", term))]
el <- dcast(el, sic2 ~ input, value.var = c("coef", "se"))
el <- merge(el, tfp[, .(obs = .N, firms = uniqueN(gvkey)), by = sic2], by = "sic2")
el[, rts := coef_lk + coef_ln]
fwrite(el, "../output/tfp_sector_elasticities.csv")

# Average elasticities across sectors
kbl(el[, .(Average = c("Unweighted mean", "Weighted by firm-years", "Median"),
           `alpha_k` = c(mean(coef_lk), weighted.mean(coef_lk, obs), median(coef_lk)),
           `alpha_n` = c(mean(coef_ln), weighted.mean(coef_ln, obs), median(coef_ln)),
           `alpha_k + alpha_n` = c(mean(rts), weighted.mean(rts, obs), median(rts)))], digits = 3)
```

| Average                | alpha_k | alpha_n | alpha_k + alpha_n |
|:-----------------------|--------:|--------:|------------------:|
| Unweighted mean        |   0.245 |   0.675 |             0.920 |
| Weighted by firm-years |   0.244 |   0.719 |             0.963 |
| Median                 |   0.242 |   0.688 |             0.930 |

``` r
kbl(el[, .(`Sectors` = .N, `alpha_k < 0` = sum(coef_lk < 0),
           `alpha_k + alpha_n < 0.8` = sum(rts < 0.8), `alpha_k + alpha_n > 1.1` = sum(rts > 1.1))])
```

| Sectors | alpha_k \< 0 | alpha_k + alpha_n \< 0.8 | alpha_k + alpha_n \> 1.1 |
|--------:|-------------:|-------------------------:|-------------------------:|
|      64 |            1 |                       10 |                        2 |

``` r
# The ten largest sectors
kbl(el[order(-obs)][1:10, .(SIC2 = sic2, `Firm-years` = obs, Firms = firms,
                            `alpha_k (SE)` = sprintf("%.3f (%.3f)", coef_lk, se_lk),
                            `alpha_n (SE)` = sprintf("%.3f (%.3f)", coef_ln, se_ln),
                            `alpha_k + alpha_n` = rts)], digits = 3)
```

| SIC2 | Firm-years | Firms | alpha_k (SE)  | alpha_n (SE)  | alpha_k + alpha_n |
|-----:|-----------:|------:|:--------------|:--------------|------------------:|
|   73 |     18,661 | 2,762 | 0.211 (0.012) | 0.754 (0.018) |             0.965 |
|   28 |     15,896 | 1,734 | 0.271 (0.016) | 0.814 (0.026) |             1.086 |
|   36 |     12,797 | 1,320 | 0.220 (0.012) | 0.751 (0.019) |             0.971 |
|   38 |     11,265 | 1,247 | 0.225 (0.013) | 0.791 (0.022) |             1.016 |
|   35 |     10,143 | 1,193 | 0.236 (0.012) | 0.746 (0.018) |             0.982 |
|   13 |      6,036 |   688 | 0.331 (0.018) | 0.800 (0.028) |             1.131 |
|   48 |      4,909 |   660 | 0.268 (0.016) | 0.697 (0.030) |             0.965 |
|   50 |      4,085 |   579 | 0.290 (0.015) | 0.575 (0.028) |             0.865 |
|   20 |      3,750 |   392 | 0.274 (0.024) | 0.630 (0.040) |             0.904 |
|   37 |      3,629 |   394 | 0.249 (0.021) | 0.730 (0.045) |             0.978 |

``` r
# Year fixed effects, relative to 1987
mu_t <- fixef(m_tfp)$fyear
mu_t <- data.table(fyear = as.integer(names(mu_t)), mu = mu_t - mu_t[["1987"]])
ggplot(mu_t, aes(fyear, mu)) +
  geom_hline(yintercept = 0, colour = "#c2c2c2") +
  geom_line(colour = pal[1], linewidth = 0.8) +
  labs(title = "Year fixed effects of the production function",
       x = "Fiscal year", y = "Log points relative to 1987")
```

![](hw2_solution_files/figure-commonmark/q1-4-1.png)

**Answer.** *Results* (144,718 firm-years, 14,593 firms). The R² is
0.960, but firm and year effects alone already give 0.916; capital and
labor explain 52% of the remaining variance. Across the 64 sectors the
mean α^k is 0.245 and the mean α^n is 0.675, so returns to scale are
slightly below one (0.92, or 0.96 weighted by firm-years); one sector
has a negative α^k. The year effects rise by 0.40 log points from 1987
to 2011 (1.7% per year), then stay between 0.23 and 0.38, with dips
around 2001-02, 2009, 2015-16 and 2020. This is plausible, but they also
capture relative prices and markups, because output is deflated sales.

*Worries about ε as productivity.* Inputs react to productivity the firm
knows (simultaneity), and only surviving firms are observed (selection).
Sales are not value added, materials are omitted, and firm prices and
markups enter ε. Capital is a book value and labor a headcount, and
these errors bias the elasticities, especially α^k, toward zero.
Finally, elasticities are fixed over time and ε is only the deviation
from each firm’s own mean.

## 1.5 Persistence of TFP, hiring and investment

``` r
# AR(1) for TFP; links to hiring and investment
years3 <- c(1987L, 2007L, 2024L)

# (a) Lagged TFP, only when the previous fiscal year is in the sample
tfp[, eps_lag := fifelse(shift(fyear) == fyear - 1L, shift(eps), NA_real_), by = gvkey]
# CHOICE: pooled OLS without a constant (the residuals have mean zero), SEs clustered by firm
m_ar1 <- feols(eps ~ -1 + eps_lag, data = tfp, cluster = ~gvkey)
tfp[, omega := resid(m_ar1, na.rm = FALSE)]
rho <- coef(m_ar1)[["eps_lag"]]
kbl(data.table(rho = rho, SE = se(m_ar1)[["eps_lag"]],
               `Var(omega)` = var(tfp$omega, na.rm = TRUE), `SD(omega)` = sd(tfp$omega, na.rm = TRUE),
               `Var(eps)` = var(tfp$eps), `Observations` = nobs(m_ar1),
               Firms = uniqueN(tfp[!is.na(omega), gvkey])), digits = 3)
```

|   rho |    SE | Var(omega) | SD(omega) | Var(eps) | Observations |  Firms |
|------:|------:|-----------:|----------:|---------:|-------------:|-------:|
| 0.493 | 0.009 |       0.21 |     0.458 |    0.309 |      117,105 | 14,308 |

``` r
# Dispersion of TFP in three years
kbl(tfp[fyear %in% years3, .(Firms = .N, SD = sd(eps), `P75-P25` = IQR(eps),
                              `P90-P10` = diff(quantile(eps, c(0.1, 0.9)))), keyby = fyear], digits = 3)
```

| Year | Firms |    SD | P75-P25 | P90-P10 |
|:-----|------:|------:|--------:|--------:|
| 1987 | 3,997 | 0.482 |   0.301 |   0.778 |
| 2007 | 3,446 | 0.595 |   0.349 |   0.956 |
| 2024 | 2,548 | 0.644 |   0.374 |   0.996 |

``` r
ggplot(tfp[fyear %in% years3], aes(eps, colour = factor(fyear))) +
  geom_density(linewidth = 0.8) +
  coord_cartesian(xlim = c(-2, 2)) +
  scale_colour_manual(values = pal[1:3]) +
  labs(title = "Distribution of firm TFP (production function residual)",
       x = "TFP residual (log points)", y = "Density")
```

![](hw2_solution_files/figure-commonmark/q1-5-1.png)

``` r
# (b) Hiring and investment, in levels and in rates
winsor <- function(x, p = 0.01) {
  q <- quantile(x, c(p, 1 - p), na.rm = TRUE)
  pmin(pmax(x, q[1]), q[2])
}
tfp[, `:=`(hire = emp - emp_open,                                  # net hiring, thousands
           net_inv = net_invest_real,                              # millions of 2017 USD
           gross_inv = net_invest_real + 0.03 * k_homework_open)]  # adds back delta k, delta = 0.03
# CHOICE: rates are winsorized at the 1st and 99th percentiles (pooled); levels are not
tfp[, `:=`(hire_rate = winsor(fifelse(emp_open > 0, hire / emp_open, NA_real_)),
           net_rate = winsor(net_inv / k_homework_open))]
tfp[, gross_rate := net_rate + 0.03]

cor_n <- function(x, y) {
  ok <- !is.na(x) & !is.na(y)
  c(cor(x[ok], y[ok]), sum(ok))
}
outcomes <- c(`Net hiring (thousands)` = "hire", `Net investment (m 2017 USD)` = "net_inv",
              `Gross investment (m 2017 USD)` = "gross_inv", `Hiring rate h / n(t-1)` = "hire_rate",
              `Net investment rate` = "net_rate", `Gross investment rate` = "gross_rate")
corr_tab <- rbindlist(lapply(names(outcomes), function(lab) {
  y <- tfp[[outcomes[[lab]]]]
  a <- cor_n(y, tfp$eps); b <- cor_n(y, tfp$omega); c <- cor_n(y, tfp$eps_lag)
  data.table(Outcome = lab, `Corr with eps(t)` = a[1], `N (eps)` = a[2],
             `Corr with omega(t)` = b[1], `N (omega)` = b[2],
             `Corr with eps(t-1)` = c[1], `N (eps lag)` = c[2])
}))
kbl(corr_tab, digits = 3)
```

| Outcome | Corr with eps(t) | N (eps) | Corr with omega(t) | N (omega) | Corr with eps(t-1) | N (eps lag) |
|:---|---:|---:|---:|---:|---:|---:|
| Net hiring (thousands) | -0.008 | 138,695 | -0.016 | 117,105 | 0.013 | 117,105 |
| Net investment (m 2017 USD) | 0.007 | 144,710 | 0.006 | 117,099 | 0.004 | 117,099 |
| Gross investment (m 2017 USD) | 0.007 | 144,710 | 0.005 | 117,099 | 0.004 | 117,099 |
| Hiring rate h / n(t-1) | -0.090 | 138,532 | -0.093 | 117,105 | 0.027 | 117,105 |
| Net investment rate | 0.021 | 144,710 | 0.056 | 117,099 | 0.016 | 117,099 |
| Gross investment rate | 0.021 | 144,710 | 0.056 | 117,099 | 0.016 | 117,099 |

``` r
# Binned scatter: rates against lagged TFP (20 bins of equal size)
bin_means <- function(x, y, n_bins = 20) {
  d <- data.table(x, y)[!is.na(x) & !is.na(y)]
  d[, bin := ceiling(n_bins * frank(x, ties.method = "first") / .N)]
  d[, .(x = mean(x), y = mean(y)), keyby = bin]
}
bs <- rbind(tfp[, bin_means(eps_lag, hire_rate)][, outcome := "Hiring rate"],
            tfp[, bin_means(eps_lag, net_rate)][, outcome := "Net investment rate"])
ggplot(bs, aes(x, y, colour = outcome)) +
  geom_hline(yintercept = 0, colour = "#c2c2c2") +
  geom_line(linewidth = 0.8) + geom_point(size = 2.5) +
  scale_colour_manual(values = pal[1:2]) +
  labs(title = "Hiring and investment rates by lagged TFP",
       x = "Lagged TFP residual eps(t-1), mean of 20 equal-size bins",
       y = "Mean rate in the bin (winsorized)")
```

![](hw2_solution_files/figure-commonmark/q1-5-2.png)

**Answer.** **(a)** ρ = 0.493 (SE 0.009) and Var(ω) = 0.21, on 117,105
firm-years. The persistence is low compared with many models (Khan and
Thomas, 2008, use 0.859 per year), partly because ε is demeaned within
short histories (median 7 years) and contains transitory errors, which
both bias ρ down. The innovations look too large to be productivity
shocks: one SD is 46 log points. Extreme firm-years matter: in 1987 the
P90-P10 gap is 0.78, against 1.24 for a normal with the same SD.
Dispersion has risen: the SD of ε is 0.48 in 1987, 0.60 in 2007 and 0.64
in 2024, and the P75-P25 gap rises too.

**(b)** The correlations use 138,532 to 144,710 firm-years with ε_t and
117,099 to 117,105 with ω_t and ε\_{t-1}. In levels all correlations are
below 0.02 in absolute value, because levels mostly reflect size. In
rates the prediction holds only weakly: investment is positively
correlated with ε_t (0.021), ω_t (0.056) and ε\_{t-1} (0.016), and
hiring with ε\_{t-1} (0.027). Hiring is negatively correlated with ε_t
(-0.090) and ω_t (-0.093), partly mechanically: n_t raises hiring and
lowers measured TFP, so errors in n_t push the correlation down. Gross
and net investment *rates* give identical correlations, since they
differ by the constant δ, and the levels almost identical ones.

The binned scatter (20 bins of about 5,850 firm-years each) shows why
the linear correlations are small: the relation is U-shaped. Above the
median, investment rises from about 7% to 25% and hiring from about 3%
to 14%, but the lowest bin also has high rates (22% and 10%), possibly
small firms that build capacity before their sales arrive.

## 1.6 Firm size distribution

``` r
# Size distribution, top shares and tail index
# Sample of 1.3(a)-(c): non-financial firms with positive sales and employment (nonfin)

# (a) Median size and share of very small firms (EMP is in thousands)
kbl(nonfin[fyear %in% years3, .(Firms = .N, `Median employment` = 1000 * median(emp),
                                `Mean employment` = 1000 * mean(emp),
                                `Fewer than 10 employees (%)` = 100 * mean(round(1000 * emp) < 10)),
           keyby = fyear], digits = 1)
```

| Year | Firms | Median employment | Mean employment | Fewer than 10 employees (%) |
|:-----|------:|------------------:|----------------:|----------------------------:|
| 1987 | 4,688 |             409.0 |         5,360.7 |                         4.9 |
| 2007 | 3,600 |             559.5 |         8,429.8 |                         5.0 |
| 2024 | 2,650 |           1,012.5 |        13,058.2 |                         3.9 |

``` r
# (b) Shares of the largest firms
# CHOICE: the top 1% are the round(N/100) largest firms of the year, ranked by the variable shown
top_share <- function(x, n_top) sum(sort(x, decreasing = TRUE)[seq_len(n_top)]) / sum(x)
conc <- nonfin[, .(firms = .N,
                   top1_emp = 100 * top_share(emp, round(.N / 100)),
                   top100_emp = 100 * top_share(emp, 100),
                   top1_sale = 100 * top_share(sale, round(.N / 100)),
                   top100_sale = 100 * top_share(sale, 100)), keyby = fyear]
fwrite(conc, "../output/concentration_by_year.csv")
kbl(conc[fyear %in% years3, .(fyear, Firms = firms, `Firms in top 1%` = as.integer(round(firms / 100)),
                              `Employment, top 1% (%)` = top1_emp, `Employment, top 100 (%)` = top100_emp,
                              `Sales, top 1% (%)` = top1_sale, `Sales, top 100 (%)` = top100_sale)],
    digits = 1)
```

| Year | Firms | Firms in top 1% | Employment, top 1% (%) | Employment, top 100 (%) | Sales, top 1% (%) | Sales, top 100 (%) |
|:---|---:|---:|---:|---:|---:|---:|
| 1987 | 4,688 | 47 | 34.5 | 48.6 | 37.9 | 52.6 |
| 2007 | 3,600 | 36 | 38.3 | 56.6 | 41.5 | 60.0 |
| 2024 | 2,650 | 26 | 34.5 | 57.8 | 40.2 | 64.3 |

``` r
# (c) Counter-cumulative distribution and tail index
ccdf <- nonfin[fyear %in% years3][order(fyear, -emp),
                                  .(employees = 1000 * emp, prob = seq_len(.N) / .N), by = fyear]
ggplot(ccdf, aes(employees, prob, colour = factor(fyear))) +
  geom_line(linewidth = 0.8) +
  scale_x_log10(labels = scales::label_comma()) +
  scale_y_log10() +
  scale_colour_manual(values = pal[1:3]) +
  labs(title = "Counter-cumulative distribution of employment",
       x = "Employment x (log scale)", y = "Pr(employment >= x) (log scale)")
```

![](hw2_solution_files/figure-commonmark/q1-6-1.png)

``` r
# Rank-size regression of log(rank - 1/2) on log size among the largest firms
tail_index <- function(x, n_top) {
  s <- sort(x, decreasing = TRUE)[seq_len(n_top)]
  -unname(coef(lm(log(seq_len(n_top) - 0.5) ~ log(s)))[2])
}
cutoffs <- c(200L, 500L, 1000L)
zeta <- nonfin[fyear %in% years3,
               .(cutoff = cutoffs, zeta = sapply(cutoffs, function(n) tail_index(emp, n))), keyby = fyear]
zeta[, se := zeta * sqrt(2 / cutoff)]   # Gabaix-Ibragimov standard error
zeta[, cutoff := factor(paste("Top", cutoff), levels = paste("Top", cutoffs))]
kbl(dcast(zeta[, .(fyear, cutoff, est = sprintf("%.3f (%.3f)", zeta, se))], fyear ~ cutoff,
          value.var = "est"))
```

| Year | Top 200       | Top 500       | Top 1000      |
|:-----|:--------------|:--------------|:--------------|
| 1987 | 1.516 (0.152) | 1.141 (0.072) | 0.927 (0.041) |
| 2007 | 1.297 (0.130) | 1.066 (0.067) | 0.883 (0.039) |
| 2024 | 1.312 (0.131) | 1.086 (0.069) | 0.827 (0.037) |

``` r
# (d) Employment shares of the largest firms over time
ggplot(melt(conc, id.vars = "fyear", measure.vars = c("top1_emp", "top100_emp")),
       aes(fyear, value, colour = variable)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = pal[1:2], labels = c("Top 1% of firms", "Top 100 firms")) +
  labs(title = "Employment share of the largest listed firms",
       x = "Fiscal year", y = "Share of Compustat employment (%)")
```

![](hw2_solution_files/figure-commonmark/q1-6-2.png)

**Answer.** **(a)** The median listed firm has 409 employees in 1987,
560 in 2007 and 1,013 in 2024 (4,688, 3,600 and 2,650 firms), and only
3.9-5.0% have fewer than 10, against about 75% of all US employer firms
(74.8% in 2016, SBA Office of Advocacy). Entry is a listing (IPO,
spin-off) and exit a delisting (merger, bankruptcy, going private), not
birth and death. We can study the upper tail of the size distribution,
Gibrat’s law and reallocation among continuing firms, but not startups,
firm age or true entry and exit.

**(b)** Out of 4,688, 3,600 and 2,650 firms, the top 1% (47, 36 and 26
firms) hold 34.5%, 38.3% and 34.5% of employment and 37.9%, 41.5% and
40.2% of sales. The top 100 hold 48.6%, 56.6% and 57.8% of employment
and 52.6%, 60.0% and 64.3% of sales.

**(c)** With 500 firms ζ is 1.141, 1.066 and 1.086 (SE about 0.07), not
significantly different from Axtell’s 1.059. It is sensitive to the
cutoff: 1.30-1.52 with 200 firms and 0.83-0.93 with 1,000. ζ falls as
smaller firms are added because the log-log plot is concave: small and
mid-sized firms are mostly unlisted, so only the upper tail is close to
a power law.

**(d)** The top-100 share rises from 48.6% to 57.8%, while the top-1%
share moves between 30% and 39% without a trend. The number of firms
falls from 4,688 to 2,650, so the top 1% shrinks from 47 to 26 firms
while the top 100 goes from 2.1% to 3.8% of all firms. Much of the rise
in the top-100 share therefore reflects the shrinking population:
concentration relative to the number of firms is not clearly rising, and
these data say nothing about unlisted firms.

## 1.7 Firm growth and Gibrat’s law

``` r
# DHS growth rates and Gibrat regressions
# CHOICE: previous-year employment is emp_open (EMP of t-1 in the accounts); firm-years with
# emp_open missing or zero are left out, so only firms present in t-1 and t count
gro <- nonfin[emp_open > 0]
gro[, nbar := (emp + emp_open) / 2]
gro[, g := (emp - emp_open) / nbar]
stopifnot(all(abs(gro$g) < 2))

# (a) Distribution of g, unweighted and weighted by average employment
hist_dt <- rbind(gro[, .(g, w = 1 / .N, panel = "Unweighted (firms)")],
                 gro[, .(g, w = nbar / sum(nbar), panel = "Weighted by average employment")])
norm_dt <- hist_dt[, .(m = sum(w * g)), by = panel]
norm_dt <- hist_dt[norm_dt, on = "panel"][, .(m = m[1], s = sqrt(sum(w * (g - m)^2))), by = panel]
norm_dt <- norm_dt[, .(x = seq(-1, 1, by = 0.005)), by = .(panel, m, s)][, dens := dnorm(x, m, s)]
ggplot(hist_dt, aes(g)) +
  geom_histogram(aes(y = after_stat(density), weight = w, fill = "DHS growth rate"),
                 binwidth = 0.025, center = 0) +     # one bin centred on g = 0
  geom_line(data = norm_dt, aes(x, dens, colour = "Normal with the same mean and SD"),
            linewidth = 0.8) +
  facet_wrap(~panel) +
  coord_cartesian(xlim = c(-1, 1)) +
  scale_fill_manual(values = pal[1]) + scale_colour_manual(values = pal[2]) +
  labs(title = "Distribution of employment growth, all years pooled",
       x = "DHS growth rate g (range -1 to 1 shown)", y = "Density")
```

![](hw2_solution_files/figure-commonmark/q1-7-1.png)

``` r
# Shares near zero and in the tails, with the normal benchmark
nb <- norm_dt[, .(m = m[1], s = s[1]), by = panel]
kbl(data.table(
  Weights = c("Firms", "Employment", "Normal, SD of firms", "Normal, SD of employment"),
  `SD of g` = c(nb$s[1], nb$s[2], nb$s[1], nb$s[2]),
  `abs(g) < 2.5% (%)` = 100 * c(mean(abs(gro$g) < 0.025), weighted.mean(abs(gro$g) < 0.025, gro$nbar),
                                 nb[, pnorm(0.025, m, s) - pnorm(-0.025, m, s)]),
  `abs(g) > 20% (%)` = 100 * c(mean(abs(gro$g) > 0.2), weighted.mean(abs(gro$g) > 0.2, gro$nbar),
                                nb[, 1 - pnorm(0.2, m, s) + pnorm(-0.2, m, s)]),
  `g = 0 exactly (%)` = c(100 * mean(gro$g == 0), 100 * weighted.mean(gro$g == 0, gro$nbar), NA, NA))
  [, N := c(nrow(gro), nrow(gro), NA, NA)], digits = 3)
```

| Weights | SD of g | abs(g) \< 2.5% (%) | abs(g) \> 20% (%) | g = 0 exactly (%) | N |
|:---|---:|---:|---:|---:|---:|
| Firms | 0.316 | 19.266 | 27.680 | 6.977 | 140,789 |
| Employment | 0.156 | 31.222 | 8.356 | 7.172 | 140,789 |
| Normal, SD of firms | 0.316 | 6.303 | 52.696 | NA | NA |
| Normal, SD of employment | 0.156 | 12.733 | 19.978 | NA | NA |

``` r
# (b) Gibrat regressions with year effects, SEs clustered by firm
# CHOICE: size thresholds are applied to initial size n(t-1); selecting on n(t) would bias beta
gib_samples <- list(`All firms` = gro, `n(t-1) >= 500` = gro[emp_open >= 0.5],
                    `n(t-1) >= 10,000` = gro[emp_open >= 10])
gib <- rbindlist(lapply(names(gib_samples), function(s) {
  m <- feols(log(emp) ~ log(emp_open) | fyear, data = gib_samples[[s]], cluster = ~gvkey)
  b <- coef(m)[[1]]; se <- se(m)[[1]]
  data.table(Sample = s, beta = b, SE = se, `t-stat (beta = 1)` = (b - 1) / se,
             `p-value` = 2 * pnorm(-abs((b - 1) / se)), N = nobs(m),
             Firms = uniqueN(gib_samples[[s]]$gvkey))
}))
kbl(gib, digits = 4)
```

| Sample            |   beta |     SE | t-stat (beta = 1) | p-value |       N |  Firms |
|:------------------|-------:|-------:|------------------:|--------:|--------:|-------:|
| All firms         | 0.9878 | 0.0006 |          -20.3216 |   0.000 | 140,789 | 16,071 |
| n(t-1) \>= 500    | 0.9955 | 0.0007 |           -6.0131 |   0.000 |  74,063 |  8,095 |
| n(t-1) \>= 10,000 | 0.9977 | 0.0019 |           -1.1849 |   0.236 |  19,148 |  1,758 |

``` r
# (c) Mean and SD of g by size decile, sorting on initial or on average size (each year)
# CHOICE: ties in employment share the same average rank
decile <- function(x) pmin(10L, as.integer(ceiling(10 * frank(x, ties.method = "average") / length(x))))
gro[, `:=`(dec_init = decile(emp_open), dec_avg = decile(nbar)), by = fyear]
dec <- rbind(gro[, .(sorting = "Initial size n(t-1)", Mean = mean(g), SD = sd(g), N = .N),
                 keyby = .(decile = dec_init)],
             gro[, .(sorting = "Average size (n(t-1) + n(t)) / 2", Mean = mean(g), SD = sd(g), N = .N),
                 keyby = .(decile = dec_avg)])
dec_wide <- dcast(dec, decile ~ sorting, value.var = c("Mean", "SD"))
setnames(dec_wide, c("Decile", "Mean g, average size", "Mean g, initial size",
                     "SD g, average size", "SD g, initial size"))
kbl(dec_wide, digits = 3)
```

| Decile | Mean g, average size | Mean g, initial size | SD g, average size | SD g, initial size |
|---:|---:|---:|---:|---:|
| 1 | -0.014 | 0.088 | 0.485 | 0.521 |
| 2 | 0.010 | 0.016 | 0.433 | 0.414 |
| 3 | 0.022 | 0.011 | 0.371 | 0.357 |
| 4 | 0.029 | 0.013 | 0.330 | 0.329 |
| 5 | 0.030 | 0.009 | 0.296 | 0.289 |
| 6 | 0.026 | 0.013 | 0.267 | 0.262 |
| 7 | 0.019 | 0.006 | 0.238 | 0.231 |
| 8 | 0.012 | 0.002 | 0.216 | 0.208 |
| 9 | 0.010 | -0.003 | 0.195 | 0.194 |
| 10 | 0.004 | -0.008 | 0.161 | 0.163 |

``` r
ggplot(melt(dec, id.vars = c("decile", "sorting"), measure.vars = c("Mean", "SD")),
       aes(decile, value, colour = sorting)) +
  geom_hline(yintercept = 0, colour = "#c2c2c2") +
  geom_line(linewidth = 0.8) + geom_point(size = 2.5) +
  facet_wrap(~variable, scales = "free_y", labeller = as_labeller(c(Mean = "Mean of g", SD = "SD of g"))) +
  scale_x_continuous(breaks = 1:10) +
  scale_colour_manual(values = pal[1:2]) +
  labs(title = "Employment growth by size decile", x = "Size decile (1 = smallest)",
       y = "DHS growth rate")
```

![](hw2_solution_files/figure-commonmark/q1-7-2.png)

**Answer.** **(a)** Growth has a tall peak at zero, thin shoulders and
fat extreme tails (N = 140,789): 19.3% of firms (31.2% of employment)
have \|g\| \< 2.5%, against 6.3% (12.7%) under a normal with the same
SD, and 7.0% of firms report no change. Only 27.7% of firms (8.4% of
employment) have \|g\| \> 20%, against 52.7% (20.0%) under the normal,
because a few very large changes inflate the SD (0.316, or 0.156
weighted by employment).

**(b)** β is 0.9878 for all firms (N = 140,789), 0.9955 above 500
employees (N = 74,063) and 0.9977 above 10,000 (N = 19,148). We reject β
= 1 in the first two samples (t = -20.3 and -6.0) but not for the
largest firms (p = 0.24). The departure is precise but small: in the
full sample, a firm ten times larger grows about 2.8 log points less per
year.

**(c)** The deciles are formed each year from the 140,789 firm-years,
about 14,000 per decile. Sorting on initial size, mean growth falls from
8.8% in the smallest decile to 1.6% in the second and -0.8% in the
largest. Sorting on average size it is hump-shaped (-1.4%, 3.0% and 0.4%
in deciles 1, 5 and 10). Firms with a temporary drop (or a reporting
error) in t-1 land in low initial-size deciles and then recover: this is
regression to the mean, which average size largely removes. The SD falls
with size in both cases, from about 0.5 to 0.16.

**(d)** Volatility falls strongly with size, whatever the sorting; mean
growth falls with initial size, mostly because of the smallest decile.
The evidence on all US firms is similar: the negative size-growth
relation largely disappears once age is controlled for (Haltiwanger,
Jarmin and Miranda, 2013), but we do not observe age. Selection biases β
down: small firms with bad shocks are more likely to delist, so the
small firms we see are the ones that did well. Missing exits also
understate the volatility of small firms.

## 1.8 Job reallocation

``` r
# Job flows, growth dispersion and responsiveness
# (a) Job creation and destruction among firms present in t-1 and t (sample of 1.7)
flows <- gro[, .(JC = sum(pmax(emp - emp_open, 0)) / sum(nbar),
                 JD = sum(pmax(emp_open - emp, 0)) / sum(nbar), firms = .N), keyby = fyear]
flows[, `:=`(realloc = JC + JD, net = JC - JD)]
flows[, excess := realloc - abs(net)]

recessions <- data.table(start = c(1990, 2001, 2008, 2020), end = c(1991, 2001, 2009, 2020))
ggplot(melt(flows, id.vars = "fyear", measure.vars = c("JC", "JD", "realloc"))) +
  geom_rect(data = recessions, aes(xmin = start - 0.5, xmax = end + 0.5, ymin = -Inf, ymax = Inf),
            fill = "#efefef") +
  geom_line(aes(fyear, 100 * value, colour = variable), linewidth = 0.8) +
  scale_colour_manual(values = pal[1:3],
                      labels = c("Job creation", "Job destruction", "Job reallocation")) +
  labs(title = "Job flows among continuing listed firms (grey: recessions)",
       x = "Fiscal year", y = "Percent of employment")
```

![](hw2_solution_files/figure-commonmark/q1-8-1.png)

``` r
flows[, period := cut(fyear, c(1986, 1989, 1999, 2009, 2019, 2025),
                      labels = c("1987-1989", "1990-1999", "2000-2009", "2010-2019", "2020-2025"))]
by_decade <- flows[, c(lapply(.SD, function(x) 100 * mean(x)), .(`Firm-years` = sum(firms))),
                   by = period, .SDcols = c("JC", "JD", "realloc", "net", "excess")]
setnames(by_decade, c("Period", "Creation (%)", "Destruction (%)", "Reallocation (%)",
                      "Net growth (%)", "Excess reallocation (%)", "Firm-years"))
kbl(by_decade, digits = 1)
```

| Period | Creation (%) | Destruction (%) | Reallocation (%) | Net growth (%) | Excess reallocation (%) | Firm-years |
|:---|---:|---:|---:|---:|---:|---:|
| 1987-1989 | 4.6 | 3.9 | 8.5 | 0.7 | 7.6 | 12,641 |
| 1990-1999 | 5.6 | 4.5 | 10.0 | 1.1 | 8.2 | 45,555 |
| 2000-2009 | 4.3 | 4.4 | 8.6 | -0.1 | 6.4 | 40,039 |
| 2010-2019 | 3.8 | 2.9 | 6.7 | 0.9 | 5.4 | 27,329 |
| 2020-2025 | 3.7 | 3.8 | 7.5 | 0.0 | 6.3 | 15,225 |

``` r
# Recession years
kbl(flows[fyear %in% c(1990, 1991, 2001, 2008, 2009, 2020),
          .(fyear, `Creation (%)` = 100 * JC, `Destruction (%)` = 100 * JD,
            `Net growth (%)` = 100 * net, Firms = firms)], digits = 1)
```

| Year | Creation (%) | Destruction (%) | Net growth (%) | Firms |
|:-----|-------------:|----------------:|---------------:|------:|
| 1990 |          3.5 |             3.6 |           -0.2 | 4,195 |
| 1991 |          3.2 |             4.6 |           -1.4 | 4,211 |
| 2001 |          4.9 |             6.5 |           -1.6 | 4,828 |
| 2008 |          2.7 |             4.8 |           -2.1 | 3,312 |
| 2009 |          1.5 |             6.3 |           -4.8 | 3,363 |
| 2020 |          4.9 |             7.0 |           -2.0 | 2,473 |

``` r
# (b) Weighted 90-10 gap of g each year
wquantile <- function(x, w, probs) {
  o <- order(x)
  cw <- cumsum(w[o]) / sum(w)
  x[o][findInterval(probs, cw, left.open = TRUE) + 1L]
}
flows <- flows[gro[, .(p90_p10 = diff(wquantile(g, nbar, c(0.1, 0.9)))), keyby = fyear], on = "fyear"]
fwrite(flows, "../output/job_flows_by_year.csv")
ggplot(flows, aes(fyear, p90_p10)) +
  geom_rect(data = recessions, aes(xmin = start - 0.5, xmax = end + 0.5, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = "#efefef") +
  geom_line(colour = pal[1], linewidth = 0.8) +
  labs(title = "Dispersion of employment growth, weighted by average employment",
       x = "Fiscal year", y = "P90 - P10 of the DHS growth rate")
```

![](hw2_solution_files/figure-commonmark/q1-8-2.png)

``` r
# Start, peak and end of the window seen in class, and linear trends
kbl(rbind(
  flows[fyear <= 1989, .(Window = "1987-1989", `Reallocation (%)` = 100 * mean(realloc),
                         `P90-P10 of g` = mean(p90_p10))],
  flows[between(fyear, 1997, 1999), .(Window = "1997-1999", `Reallocation (%)` = 100 * mean(realloc),
                                      `P90-P10 of g` = mean(p90_p10))],
  flows[between(fyear, 2011, 2013), .(Window = "2011-2013", `Reallocation (%)` = 100 * mean(realloc),
                                      `P90-P10 of g` = mean(p90_p10))],
  flows[, .(Window = "Linear trend per decade, 1987-2025",
            `Reallocation (%)` = 10 * coef(lm(100 * realloc ~ fyear))[[2]],
            `P90-P10 of g` = 10 * coef(lm(p90_p10 ~ fyear))[[2]])]), digits = 3)
```

| Window                             | Reallocation (%) | P90-P10 of g |
|:-----------------------------------|-----------------:|-------------:|
| 1987-1989                          |            8.457 |        0.228 |
| 1997-1999                          |           11.937 |        0.322 |
| 2011-2013                          |            6.070 |        0.159 |
| Linear trend per decade, 1987-2025 |           -0.861 |       -0.024 |

``` r
# (c) Shocks or responses? Productivity a = mu_i + eps from 1.4, lagged one year
tfp[, a := mu_i + eps]
tfp[, a_lag := fifelse(shift(fyear) == fyear - 1L, shift(a), NA_real_), by = gvkey]
resp <- tfp[!is.na(a_lag) & emp_open > 0]
resp[, g := (emp - emp_open) / ((emp + emp_open) / 2)]
resp[, period := cut(fyear, c(1986, 1999, 2009, 2019, 2025),
                     labels = c("1987-1999", "2000-2009", "2010-2019", "2020-2025"))]
# CHOICE: dispersion = SD of a(t-1) around its sector-year (SIC2) mean, pooling the
# sector-years of each period that have at least two firms
resp[, `:=`(a_dev = a_lag - mean(a_lag), n_st = .N), by = .(sic2, fyear)]
resp_tab <- resp[, {
  m <- feols(g ~ a_lag + log(emp_open) | sic2^fyear, data = .SD, cluster = ~gvkey)
  list(`SD of a(t-1) within sector-year` = sd(a_dev[n_st >= 2]),
       beta = coef(m)[["a_lag"]], `SE beta` = se(m)[["a_lag"]],
       gamma = coef(m)[["log(emp_open)"]], `SE gamma` = se(m)[["log(emp_open)"]],
       N = nobs(m), Firms = uniqueN(gvkey))
}, keyby = period]
resp_tab[, `beta x SD (growth after a 1-SD gap)` := beta * `SD of a(t-1) within sector-year`]
kbl(resp_tab, digits = 3)
```

| period | SD of a(t-1) within sector-year | beta | SE beta | gamma | SE gamma | N | Firms | beta x SD (growth after a 1-SD gap) |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|
| 1987-1999 | 0.773 | 0.039 | 0.003 | -0.010 | 0.001 | 46,499 | 8,874 | 0.030 |
| 2000-2009 | 0.923 | 0.021 | 0.003 | -0.005 | 0.001 | 34,233 | 7,160 | 0.019 |
| 2010-2019 | 0.994 | 0.017 | 0.003 | -0.002 | 0.001 | 23,322 | 4,774 | 0.017 |
| 2020-2025 | 1.097 | 0.013 | 0.003 | -0.006 | 0.001 | 12,930 | 3,457 | 0.014 |

**Answer.** **(a)** By decade (140,789 firm-years, from 12,641 in
1987-1989 to 45,555 in 1990-1999), creation is 3.7-5.6% and destruction
2.9-4.5% of employment, so reallocation is 6.7-10.0% while net growth is
between -0.1% and 1.1%: gross flows dwarf net growth. In recessions
(2,473 to 4,828 firms per year) destruction jumps (4.6% in 1991, 6.5% in
2001, 6.3% in 2009, 7.0% in 2020) and net growth turns negative, down to
-4.8% in 2009. Creation usually falls (1.5% in 2009), but in 2020 it
rises to 4.9%: the Covid shock also moved jobs across firms.

**(b)** The yearly series use the same 140,789 firm-years. Between
1987-1989 and 2011-2013 reallocation falls from 8.5% to 6.1% (-28%,
close to the -29% implied by 35% to 25% for all US firms) and the
weighted 90-10 gap from 0.228 to 0.159. The path is different, though:
both first *rise*, to 11.9% and 0.322 in 1997-1999, so among listed
firms the decline starts only around 2000. The level is much lower
because listed firms are large and old, entry, exit and large
acquisitions are excluded, and firm-level data net out reallocation
across the establishments of a firm.

**(c)** The within sector-year SD of productivity rises from 0.77
(1987-1999) to 1.10 (2020-2025), while β falls from 0.039 to 0.013 (SE
0.003, N = 116,984 in total), mostly between the first two periods. The
growth gap after a one-SD productivity difference falls from 3.0% to
1.4%. This supports weaker responses, not smaller shocks, as in Decker
et al. (2020); adjustment costs, market power or intangible capital
could explain it.

Two cautions: a includes the permanent firm effect, so its SD is not
only new shocks; and rising measurement error, or the changing
composition of Compustat, would raise the SD and attenuate β. As a rough
bound, if all the extra variance were noise, β would fall to 0.039 ×
(0.773/1.097)² = 0.019, against 0.013 in the data, so noise could
explain much of the fall.

## 1.9 Lumpy investment (optional)

``` r
# Investment rate distribution and spikes
inv <- nonfin[k_homework_open > 0 & !is.na(net_invest_real)]
setkey(inv, gvkey, fyear)
inv[, ik := (net_invest_real + 0.03 * k_homework_open) / k_homework_open]   # gross rate, delta = 0.03
inv[, ik_lag := fifelse(shift(fyear) == fyear - 1L, shift(ik), NA_real_), by = gvkey]

kbl(inv[, .(`Firm-years` = .N, `Inaction, abs(i/k) < 1% (%)` = 100 * mean(abs(ik) < 0.01),
            `Spike, i/k > 20% (%)` = 100 * mean(ik > 0.2),
            `Negative, i/k < -1% (%)` = 100 * mean(ik < -0.01), `Median i/k` = median(ik),
            `Outside [-0.5, 1] (%)` = 100 * mean(ik < -0.5 | ik > 1))], digits = 3)
```

| Firm-years | Inaction, abs(i/k) \< 1% (%) | Spike, i/k \> 20% (%) | Negative, i/k \< -1% (%) | Median i/k | Outside \[-0.5, 1\] (%) |
|---:|---:|---:|---:|---:|---:|
| 146,683 | 6.984 | 21.51 | 29.875 | 0.04 | 6.483 |

``` r
# CHOICE: serial correlation reported raw, winsorized at 1/99 percent, and as a rank correlation
kbl(inv[!is.na(ik_lag), .(`Pearson` = cor(ik, ik_lag),
                          `Pearson, winsorized 1/99` = cor(winsor(ik), winsor(ik_lag)),
                          `Spearman` = cor(ik, ik_lag, method = "spearman"), `Pairs` = .N)], digits = 3)
```

| Pearson | Pearson, winsorized 1/99 | Spearman |   Pairs |
|--------:|-------------------------:|---------:|--------:|
|   0.002 |                    0.243 |    0.376 | 117,099 |

``` r
ggplot(inv[between(ik, -0.5, 1)], aes(ik)) +
  geom_histogram(binwidth = 0.01, boundary = 0, fill = pal[1]) +
  geom_vline(xintercept = c(-0.01, 0.01, 0.2), colour = "#666666", linetype = "dashed") +
  labs(title = "Gross investment rate, all firm-years (dashed: 1% and 20% thresholds)",
       x = "Gross investment rate i/k (range -0.5 to 1 shown)", y = "Firm-years")
```

![](hw2_solution_files/figure-commonmark/q1-9-1.png)

**Answer.** On 146,683 firm-years, spikes occur in 21.5% of observations
(18.6% in Cooper and Haltiwanger), inaction in 7.0% and negative
investment in 29.9%. The serial correlation is 0.002 in raw data, where
a few extreme rates dominate, 0.243 after winsorizing and 0.376 for
ranks (117,099 pairs), against their 0.06. Higher persistence is what
aggregation predicts: a firm adds up many plants that invest at
different times.

Aggregation alone would also give *fewer* spikes, so ours must have
other sources: fast-growing listed firms with little initial capital
(6.5% of rates lie outside \[-0.5, 1\]), and investment measured as a
change in net PP&E, which includes disposals, write-downs and small
acquisitions. δ matters too: the histogram peaks just below 0.03, where
net investment is zero, and a larger δ would turn many negative rates
into positive ones.

# Part 2: Misallocation (Hsieh–Klenow)

## 2.1 Manufacturing sample

``` r
# Manufacturing sample and counts (Part 2 starts again from the supplied panel)
s1 <- panel[between(sic4, 2000, 3999)]
s2 <- s1[sic_source == "sich"]
s3 <- s2[k_homework_open > 0]
s4 <- s3[, if (.N >= 10) .SD, by = .(industry, fyear)]
steps2 <- list(panel, s1, s2, s3, s4)
kbl(data.table(Step = c("Supplied panel", "Manufacturing (SIC 2000-3999)", "Historical SIC code (sich)",
                        "Positive capital stock", "Industry-years with at least 10 firms"),
               `Firm-years` = sapply(steps2, nrow),
               Firms = sapply(steps2, function(d) uniqueN(d$gvkey)),
               `Industry-years` = sapply(steps2, function(d) uniqueN(d, by = c("industry", "fyear")))))
```

| Step                                  | Firm-years |  Firms | Industry-years |
|:--------------------------------------|-----------:|-------:|---------------:|
| Supplied panel                        |    192,167 | 20,496 |          9,830 |
| Manufacturing (SIC 2000-3999)         |     79,465 |  8,532 |          4,544 |
| Historical SIC code (sich)            |     79,118 |  8,433 |          4,544 |
| Positive capital stock                |     76,334 |  8,187 |          4,536 |
| Industry-years with at least 10 firms |     65,033 |  7,545 |          1,734 |

``` r
# Variables of the model: revenue = nominal sales, capital = k_homework_open, labor = employment
base <- s4[, .(gvkey, fyear, industry, sic2 = sic4 %/% 100L,
               py = sale, k = k_homework_open, l = emp, ppent, ppent_open)]

# Firms and industries per year
count2 <- base[, .(Firms = .N, Industries = uniqueN(industry)), keyby = fyear]
kbl(count2[fyear %in% c(1987, 1997, 2007, 2017, 2024)][, `Firms per industry` := Firms / Industries],
    digits = 1)
```

| Year | Firms | Industries | Firms per industry |
|:-----|------:|-----------:|-------------------:|
| 1987 | 2,096 |         64 |               32.8 |
| 1997 | 2,440 |         61 |               40.0 |
| 2007 | 1,545 |         38 |               40.7 |
| 2017 | 1,096 |         29 |               37.8 |
| 2024 | 1,050 |         25 |               42.0 |

``` r
ggplot(melt(count2, id.vars = "fyear"), aes(fyear, value)) +
  geom_line(colour = pal[1], linewidth = 0.8) +
  facet_wrap(~variable, scales = "free_y") +
  labs(title = "Manufacturing sample of Part 2", x = "Fiscal year", y = "Number per year")
```

![](hw2_solution_files/figure-commonmark/q2-1-1.png)

``` r
# Names of the three-digit SIC industries, for tables
sic3_names <- c(
  `201` = "Meat products", `202` = "Dairy products", `203` = "Preserved fruits and vegetables",
  `204` = "Grain mill products", `205` = "Bakery products", `206` = "Sugar and confectionery",
  `208` = "Beverages", `209` = "Miscellaneous food", `211` = "Cigarettes",
  `221` = "Cotton fabric mills", `225` = "Knitting mills", `227` = "Carpets and rugs",
  `232` = "Men's clothing", `233` = "Women's clothing", `242` = "Sawmills",
  `245` = "Wood buildings and mobile homes", `251` = "Household furniture", `252` = "Office furniture",
  `262` = "Paper mills", `265` = "Paperboard containers", `267` = "Converted paper",
  `271` = "Newspapers", `272` = "Periodicals", `273` = "Books", `275` = "Commercial printing",
  `281` = "Industrial inorganic chemicals", `282` = "Plastics and synthetics", `283` = "Drugs",
  `284` = "Soaps, cleaners and cosmetics", `285` = "Paints", `286` = "Industrial organic chemicals",
  `287` = "Agricultural chemicals", `289` = "Miscellaneous chemicals", `291` = "Petroleum refining",
  `301` = "Tires", `306` = "Fabricated rubber products", `308` = "Miscellaneous plastics products",
  `314` = "Footwear", `322` = "Glass and glassware", `324` = "Cement", `327` = "Concrete and gypsum",
  `331` = "Steel works", `333` = "Primary nonferrous metals", `335` = "Nonferrous rolling and drawing",
  `341` = "Metal cans", `342` = "Cutlery, handtools and hardware", `344` = "Fabricated structural metal",
  `346` = "Metal forgings and stampings", `349` = "Miscellaneous fabricated metal",
  `351` = "Engines and turbines", `352` = "Farm and garden machinery",
  `353` = "Construction and mining machinery", `354` = "Metalworking machinery",
  `355` = "Special industry machinery", `356` = "General industrial machinery",
  `357` = "Computer and office equipment", `358` = "Refrigeration and service machinery",
  `359` = "Miscellaneous industrial machinery", `361` = "Electric distribution equipment",
  `362` = "Electrical industrial apparatus", `363` = "Household appliances",
  `364` = "Electric lighting and wiring", `365` = "Household audio and video",
  `366` = "Communications equipment", `367` = "Electronic components", `369` = "Miscellaneous electrical",
  `371` = "Motor vehicles and equipment", `372` = "Aircraft and parts", `373` = "Ships and boats",
  `374` = "Railroad equipment", `375` = "Motorcycles and bicycles", `376` = "Guided missiles and space",
  `379` = "Miscellaneous transportation", `381` = "Navigation and guidance instruments",
  `382` = "Measuring and control instruments", `384` = "Medical instruments and supplies",
  `385` = "Ophthalmic goods", `386` = "Photographic equipment", `391` = "Jewelry",
  `394` = "Toys and sporting goods", `399` = "Miscellaneous manufacturing")
ind_label <- function(code) {
  nm <- unname(sic3_names[as.character(code)])
  paste(code, fifelse(is.na(nm), "", nm))
}
```

**Answer.** **(a)** Manufacturing leaves 79,465 of the 192,167
firm-years, a historical SIC code 79,118, positive capital 76,334 and
the 10-firm rule 65,033 (7,545 firms, 1,734 industry-years). The sample
shrinks from 2,096 firms in 64 industries in 1987 to 1,050 firms in 25
industries in 2024, with 33-42 firms per industry in the years of the
table.

**(b)** *Sales*: firms that use many materials have high sales relative
to K and L, so they appear to have a high TFPR and output wedge; value
added would remove this. *Employment*: a firm with skilled workers has
high sales per head, so its output wedge is overstated and its capital
wedge understated; the wage bill would correct both. *Listed firms*:
averaging over plants lowers dispersion, but mixing activities of
several industries raises it, and small private firms are missing.

**(c)** All firms of an industry-year share the same deflators.
Multiplying sales or capital by a common factor shifts each log measure
and its industry benchmark by the same amount, so it cancels in the
wedges, in TFPR and TFPQ relative to the industry, and in E_s.

## 2.2 TFPR, TFPQ and wedges

``` r
# Function for productivity and wedges; tests
sigma0 <- 3
alpha0 <- 1 / 3

# log(sum(exp(x))) without overflow
logsumexp <- function(x) {
  m <- max(x)
  m + log(sum(exp(x - m)))
}

# Productivity and wedges in logs. d has one row per firm with industry, fyear, py (revenue),
# k (capital) and l (labor). alpha is a number or one value per row (constant within industry).
hk_measures <- function(d, sigma = sigma0, alpha = alpha0) {
  f <- copy(d)
  set(f, j = "alpha_s", value = rep_len(alpha, nrow(f)))
  # (a) Firm level
  f[, `:=`(lpy = log(py), lk = log(k), ll = log(l))]
  f[, lx := alpha_s * lk + (1 - alpha_s) * ll]       # log K^alpha L^(1-alpha)
  f[, ltfpr := lpy - lx]                             # log TFPR
  f[, la := sigma / (sigma - 1) * lpy - lx]          # log TFPQ, kappa_s = 1
  # (b) Industry totals and benchmarks
  f[, `:=`(M = .N, lpy_s = log(sum(py)), lk_s = log(sum(k)), ll_s = log(sum(l)),
           la_bar = logsumexp((sigma - 1) * la) / (sigma - 1)),
    by = .(industry, fyear)]
  f[, ltfpr_bar := lpy_s - alpha_s * lk_s - (1 - alpha_s) * ll_s]
  # (c) Wedges relative to the industry (w and R cancel)
  f[, `:=`(tau_y = (lpy - ll) - (lpy_s - ll_s),      # log MRPL / MRPL_s
           tau_k = (ll - lk) - (ll_s - lk_s))]       # log (MRPK / MRPL) / (MRPK_s / MRPL_s)
  # Industry efficiency E_s = TFP_s / A_bar_s (closed form of 2.6(a))
  f[, log_E := ltfpr_bar + lpy_s / (sigma - 1) - la_bar]
  # Deviations from industry-year means, used for dispersion
  f[, `:=`(d_tfpq = la - mean(la), d_tfpr = ltfpr - mean(ltfpr),
           d_ty = tau_y - mean(tau_y), d_tk = tau_k - mean(tau_k)), by = .(industry, fyear)]
  f[]
}

# Numerical checks of 2.2(d) and 2.6(a)
hk_check <- function(f, sigma = sigma0) {
  # (d) log(TFPR / TFPR_bar) = tau_y + alpha tau_k
  stopifnot(max(abs((f$ltfpr - f$ltfpr_bar) - (f$tau_y + f$alpha_s * f$tau_k))) < 1e-8)
  # E_s from the sum over firms equals the closed form
  e <- f[, .(closed = log_E[1],
             sum_form = logsumexp((sigma - 1) * (la - la_bar + ltfpr_bar - ltfpr)) / (sigma - 1)),
         by = .(industry, fyear)]
  stopifnot(max(abs(e$closed - e$sum_form)) < 1e-8)
  invisible(TRUE)
}

# (e) Two-firm example: alpha = 0, sigma = 3, A = (2, 1), L = (1/2, 1/2), PY = (A L)^(2/3)
toy <- data.table(industry = 1L, fyear = 1L, A = c(2, 1), l = c(0.5, 0.5), k = 1)
toy[, py := (A * l)^(2 / 3)]
toy_hk <- hk_measures(toy, sigma = 3, alpha = 0)
hk_check(toy_hk, sigma = 3)
toy_res <- c(A_ratio = exp(toy_hk$la[1] - toy_hk$la[2]),
             TFPR_ratio = exp(toy_hk$ltfpr[1] - toy_hk$ltfpr[2]),
             TFP_gap = 100 * (1 - exp(toy_hk$log_E[1])))
# CHOICE: no tolerance is given; we allow the rounding of the expected values
# Check: A1/A2 = 2, TFPR1/TFPR2 = 1.59, industry TFP 7% below its efficient level
stopifnot(abs(toy_res[["A_ratio"]] - 2) < 1e-10,
          abs(toy_res[["TFPR_ratio"]] - 1.59) < 0.005,
          abs(toy_res[["TFP_gap"]] - 7) < 0.5)
kbl(data.table(Statistic = c("A1 / A2", "TFPR1 / TFPR2", "TFP below efficient level (%)"),
               Computed = toy_res, Expected = c(2, 1.59, 7)), digits = 4)
```

| Statistic                     | Computed | Expected |
|:------------------------------|---------:|---------:|
| A1 / A2                       |   2.0000 |     2.00 |
| TFPR1 / TFPR2                 |   1.5874 |     1.59 |
| TFP below efficient level (%) |   6.9362 |     7.00 |

``` r
# Apply to the sample of 2.1 (before trimming)
hk_raw <- hk_measures(base)
hk_check(hk_raw)
kbl(hk_raw[, .(`Firm-years` = .N, `SD log TFPQ` = sd(d_tfpq), `SD log TFPR` = sd(d_tfpr),
               `SD output wedge` = sd(d_ty), `SD capital wedge` = sd(d_tk))], digits = 3)
```

| Firm-years | SD log TFPQ | SD log TFPR | SD output wedge | SD capital wedge |
|-----------:|------------:|------------:|----------------:|-----------------:|
|     65,033 |       1.952 |       1.003 |            1.02 |            0.994 |

**Answer.** **(c)** The first-order conditions give log MRPL_si = log
w - log(1 - τ^Y_si) and log(MRPK_si / MRPL_si) = log(R/w) + log(1 +
τ^K_si). Subtracting the industry values, which are common to all its
firms, gives τ̂^Y_si = -log(1 - τ^Y_si) + constant_s and τ̂^K_si = log(1 +
τ^K_si) + constant_s. A positive τ̂^Y acts like a higher tax on output
than in the rest of the industry (the firm is too small); a positive τ̂^K
acts like a higher tax on capital (too little capital per worker).

**(d)** log TFPR_si = log(P_siY_si / L_si) + α log(L_si / K_si).
Subtracting the same expression for the industry gives τ̂^Y_si + α
τ̂^K_si; the code checks this to 1e-8.

**(e)** The function gives A_1/A_2 = 2.0000, TFPR_1/TFPR_2 = 1.5874 and
an industry TFP 6.94% below its efficient level, matching 2, 1.59 and
7%. TFPQ is inferred from revenue with κ_s = 1, while the true κ_s
depends on the industry’s price and demand. This unknown factor is
common within an industry and cancels there, but not across industries.

## 2.3 Trimming outliers

``` r
# Trimming and recomputed benchmarks
# Each year, pooling industries: drop the 1% tails of log(TFPR/TFPR_bar) and of log(A/A_bar),
# apply the 10-firm rule again and recompute everything on the remaining firms
# CHOICE: firms exactly at the 1st or 99th percentile are kept; one pass, no iteration
hk_pipeline <- function(d, sigma = sigma0, alpha = alpha0, p = 0.01) {
  f <- hk_measures(d, sigma, alpha)
  f[, `:=`(r_dev = ltfpr - ltfpr_bar, q_dev = la - la_bar)]
  f[, keep := between(r_dev, quantile(r_dev, p), quantile(r_dev, 1 - p)) &
              between(q_dev, quantile(q_dev, p), quantile(q_dev, 1 - p)), by = fyear]
  kept <- d[f$keep][, if (.N >= 10) .SD, by = .(industry, fyear)]
  out <- hk_measures(kept, sigma, alpha)
  setattr(out, "n_trimmed", sum(!f$keep))
  out
}
hk <- hk_pipeline(base)
hk_check(hk)
n_trim <- attr(hk, "n_trimmed")
kbl(data.table(Step = c("Sample of 2.1", "Dropped in the 1% tails", "Dropped by the 10-firm rule",
                        "Trimmed sample"),
               `Firm-years` = c(nrow(hk_raw), n_trim, nrow(hk_raw) - n_trim - nrow(hk), nrow(hk)),
               `Industry-years` = c(uniqueN(hk_raw, by = c("industry", "fyear")), NA, NA,
                                    uniqueN(hk, by = c("industry", "fyear")))))
```

| Step                        | Firm-years | Industry-years |
|:----------------------------|-----------:|---------------:|
| Sample of 2.1               |     65,033 |          1,734 |
| Dropped in the 1% tails     |      2,048 |             NA |
| Dropped by the 10-firm rule |        891 |             NA |
| Trimmed sample              |     62,094 |          1,634 |

``` r
# (b) Change in the industry benchmark TFPR_bar after trimming
bench <- merge(unique(hk_raw[, .(industry, fyear, M_before = M, before = ltfpr_bar)]),
               unique(hk[, .(industry, fyear, M_after = M, after = ltfpr_bar)]),
               by = c("industry", "fyear"))
bench[, change := after - before]
kbl(bench[, .(`Industry-years` = .N, `Median abs change` = median(abs(change)),
              `P90 abs change` = quantile(abs(change), 0.9), `Max abs change` = max(abs(change)))],
    digits = 3)
```

| Industry-years | Median abs change | P90 abs change | Max abs change |
|---------------:|------------------:|---------------:|---------------:|
|          1,634 |                 0 |          0.191 |          1.201 |

``` r
kbl(bench[order(-abs(change))][1:5, .(Industry = ind_label(industry), fyear, `Firms before` = M_before,
                                      `Firms after` = M_after, `Change in log TFPR_bar` = change)],
    digits = 3)
```

| Industry | Year | Firms before | Firms after | Change in log TFPR_bar |
|:---|:---|---:|---:|---:|
| 366 Communications equipment | 2022 | 43 | 42 | -1.201 |
| 366 Communications equipment | 2021 | 41 | 40 | -1.200 |
| 366 Communications equipment | 2017 | 41 | 40 | -1.156 |
| 366 Communications equipment | 2018 | 43 | 42 | -1.146 |
| 366 Communications equipment | 2015 | 50 | 47 | -1.125 |

``` r
# Firms dropped in the industry-year whose benchmark changes the most (no identifiers)
top_iy <- bench[which.max(abs(change)), .(industry, fyear)]
gone <- hk_raw[top_iy, on = c("industry", "fyear")][!hk, on = c("gvkey", "fyear")]
kbl(gone[, .(Industry = ind_label(industry), fyear,
             `Share of industry sales (%)` = 100 * py / exp(lpy_s),
             `Share of employment (%)` = 100 * l / exp(ll_s),
             `log(TFPR / TFPR_bar)` = ltfpr - ltfpr_bar,
             `log TFPR, deviation from industry mean` = d_tfpr, `log(A / A_bar)` = la - la_bar)], digits = 2)
```

| Industry | Year | Share of industry sales (%) | Share of employment (%) | log(TFPR / TFPR_bar) | log TFPR, deviation from industry mean | log(A / A_bar) |
|:---|:---|---:|---:|---:|---:|---:|
| 366 Communications equipment | 2022 | 91.68 | 64.79 | 0.26 | 1.36 | -0.01 |

**Answer.** **(a)** Trimming drops 2,048 firm-years in the 1% tails and
891 more in industry-years that fall below 10 firms. The sample goes
from 65,033 to 62,094 firm-years (4.5% lost) and from 1,734 to 1,634
industry-years.

**(b)** The benchmarks are built from industry totals, so without
recomputing them the wedges and E_s would be measured against firms that
are no longer in the sample. At least half of the benchmarks change by
less than 0.001, but log TFPR_bar of Communications equipment (SIC 366)
falls by 1.20 in 2022 when a single firm is dropped (43 to 42 firms).
The five largest changes are all in this industry, between 2015 and
2022.

**(c)** Trimming can also remove real extremes: very productive or very
distorted firms, and young firms with almost no sales. The SIC 366 case
shows this: the firm dropped in 2022 has 92% of the industry’s sales and
65% of its employment. It is dropped for being too productive
(log(A/Ā_s) = -0.01, so Ā_s is almost its own TFPQ), not because of an
extreme TFPR (0.26 above the benchmark). This is a dominant firm rather
than a data error, so trimming can understate both dispersion and the
gains.

## 2.4 Distributions of productivity and wedges

``` r
# Distributions, dispersion table, variance decomposition
# (a) TFPQ and TFPR relative to the industry, as in HK Figures I and II
dist <- hk[fyear %in% years3,
           .(fyear, `TFPQ: log(A M^(1/(sigma-1)) / A_bar)` = la + log(M) / (sigma0 - 1) - la_bar,
             `TFPR: log(TFPR / TFPR_bar)` = ltfpr - ltfpr_bar)]
ggplot(melt(dist, id.vars = "fyear"), aes(value, colour = factor(fyear))) +
  geom_density(linewidth = 0.8) +
  facet_wrap(~variable, scales = "free") +
  scale_colour_manual(values = pal[1:3]) +
  labs(title = "Distribution of TFPQ and TFPR within industries", x = "Log deviation", y = "Density")
```

![](hw2_solution_files/figure-commonmark/q2-4-1.png)

``` r
# (b) The two wedges
wedges <- hk[fyear %in% years3, .(fyear, `Output wedge tau_Y` = tau_y, `Capital wedge tau_K` = tau_k)]
ggplot(melt(wedges, id.vars = "fyear"), aes(value, colour = factor(fyear))) +
  geom_density(linewidth = 0.8) +
  facet_wrap(~variable, scales = "free") +
  scale_colour_manual(values = pal[1:3]) +
  labs(title = "Distribution of the wedges relative to the industry", x = "Log wedge", y = "Density")
```

![](hw2_solution_files/figure-commonmark/q2-4-2.png)

``` r
# (c) Dispersion in deviation from industry-year means
disp_stats <- function(x) list(SD = sd(x), `P75-P25` = IQR(x), `P90-P10` = diff(quantile(x, c(0.1, 0.9))))
disp <- melt(hk[fyear %in% years3, .(fyear, `log TFPQ` = d_tfpq, `log TFPR` = d_tfpr,
                                     `Output wedge` = d_ty, `Capital wedge` = d_tk)],
             id.vars = "fyear")[, c(disp_stats(value), .(Firms = .N)), keyby = .(variable, fyear)]
setnames(disp, "variable", "Measure")
kbl(disp, digits = 3)
```

| Measure       | Year |    SD | P75-P25 | P90-P10 | Firms |
|:--------------|:-----|------:|--------:|--------:|------:|
| log TFPQ      | 1987 | 1.220 |   1.423 |   2.931 | 1,986 |
| log TFPQ      | 2007 | 1.873 |   2.092 |   4.372 | 1,487 |
| log TFPQ      | 2024 | 2.463 |   2.649 |   5.925 | 1,000 |
| log TFPR      | 1987 | 0.499 |   0.569 |   1.135 | 1,986 |
| log TFPR      | 2007 | 0.912 |   0.899 |   1.984 | 1,487 |
| log TFPR      | 2024 | 1.299 |   1.057 |   3.067 | 1,000 |
| Output wedge  | 1987 | 0.500 |   0.546 |   1.113 | 1,986 |
| Output wedge  | 2007 | 0.942 |   0.905 |   2.148 | 1,487 |
| Output wedge  | 2024 | 1.288 |   1.134 |   2.945 | 1,000 |
| Capital wedge | 1987 | 0.844 |   1.003 |   1.981 | 1,986 |
| Capital wedge | 2007 | 1.053 |   1.261 |   2.508 | 1,487 |
| Capital wedge | 2024 | 1.052 |   1.267 |   2.553 | 1,000 |

``` r
# (d) Variance decomposition of log TFPR within industries
vd_stats <- function(ty, tk, tfpr) {
  list(`Var(log TFPR)` = var(tfpr), `Var(tau_Y)` = var(ty), `alpha^2 Var(tau_K)` = alpha0^2 * var(tk),
       `2 alpha Cov(tau_Y, tau_K)` = 2 * alpha0 * cov(ty, tk), `Corr(tau_Y, tau_K)` = cor(ty, tk),
       Firms = length(ty))
}
vd <- rbind(hk[fyear %in% years3, vd_stats(d_ty, d_tk, d_tfpr), keyby = .(Years = as.character(fyear))],
            hk[, c(.(Years = "All years pooled"), vd_stats(d_ty, d_tk, d_tfpr))])
# Check: the decomposition adds up
stopifnot(all(abs(vd[[2]] - (vd[[3]] + vd[[4]] + vd[[5]])) < 1e-10))
kbl(vd, digits = 3)
```

| Years | Var(log TFPR) | Var(tau_Y) | alpha^2 Var(tau_K) | 2 alpha Cov(tau_Y, tau_K) | Corr(tau_Y, tau_K) | Firms |
|:---|---:|---:|---:|---:|---:|---:|
| 1987 | 0.249 | 0.250 | 0.079 | -0.081 | -0.286 | 1,986 |
| 2007 | 0.832 | 0.888 | 0.123 | -0.179 | -0.270 | 1,487 |
| 2024 | 1.688 | 1.660 | 0.123 | -0.095 | -0.105 | 1,000 |
| All years pooled | 0.700 | 0.737 | 0.105 | -0.142 | -0.256 | 62,094 |

**Answer.** **(a)-(b)** TFPR and the output wedge peak near zero and
TFPQ slightly below it. All three become wider between 1987 and 2024,
mostly through a long *left* tail of firms with very low revenue for
their inputs. The capital wedge is more symmetric and changes much less.

**(c)** The SD of log TFPQ is 1.22, 1.87 and 2.46 in 1987, 2007 and 2024
(1,986, 1,487 and 1,000 firms), and the SD of log TFPR is 0.50, 0.91 and
1.30. For the output wedge it is 0.50, 0.94 and 1.29, for the capital
wedge 0.84, 1.05 and 1.05. In 1987 TFPR dispersion is just above HK’s
range (0.41-0.49) and TFPQ well above theirs (0.80-0.85); later both are
far above. The tails drive the rise: for TFPR the 90-10 gap grows from
1.14 to 3.07, the 75-25 gap only from 0.57 to 1.06.

**(d)** The output wedge matters most (1,986, 1,487 and 1,000 firms in
the three years; 62,094 firm-years pooled): Var(τ̂^Y) is 0.250 of a total
of 0.249 in 1987 and 1.660 of 1.688 in 2024. α² Var(τ̂^K) adds 0.08-0.12
and the covariance term subtracts 0.08-0.18. The negative covariance
(correlation -0.29 to -0.11) means that firms with a high output wedge
tend to have a low capital wedge. This can be mechanical: employment
enters the two wedges with opposite signs, so errors in L move them in
opposite directions.

## 2.5 Wedges and productivity

``` r
# Correlations with TFPQ and simulation
# (a) Scatter plots for 2024, with bin means
sc <- melt(hk[fyear == 2024, .(d_tfpq, `log TFPR` = d_tfpr, `Output wedge` = d_ty,
                               `Capital wedge` = d_tk)], id.vars = "d_tfpq")
sc_bins <- sc[, bin_means(d_tfpq, value), by = variable]
ggplot(sc, aes(d_tfpq, value)) +
  geom_point(aes(colour = "Firms"), alpha = 0.3, size = 0.8) +
  geom_point(data = sc_bins, aes(x, y, colour = "Bin means (20 bins of TFPQ)"), size = 2.5) +
  facet_wrap(~variable, scales = "free_y") +
  scale_colour_manual(values = c(Firms = pal[1], `Bin means (20 bins of TFPQ)` = pal[2])) +
  labs(title = "Revenue productivity and wedges against TFPQ, 2024",
       x = "log TFPQ, deviation from industry mean", y = "Deviation from industry mean")
```

![](hw2_solution_files/figure-commonmark/q2-5-1.png)

``` r
corr5 <- hk[fyear %in% years3, .(`Corr(TFPQ, TFPR)` = cor(d_tfpq, d_tfpr),
                                 `Corr(TFPQ, output wedge)` = cor(d_tfpq, d_ty),
                                 `Corr(TFPQ, capital wedge)` = cor(d_tfpq, d_tk),
                                 b = cov(d_tfpr, d_tfpq) / var(d_tfpq), Firms = .N), keyby = fyear]
# (c) Implied elasticity of inputs with respect to productivity
corr5[, `Input elasticity (sigma-1) - sigma b` := (sigma0 - 1) - sigma0 * b]
kbl(corr5, digits = 3)
```

| Year | Corr(TFPQ, TFPR) | Corr(TFPQ, output wedge) | Corr(TFPQ, capital wedge) | b | Firms | Input elasticity (sigma-1) - sigma b |
|:---|---:|---:|---:|---:|---:|---:|
| 1987 | 0.610 | 0.659 | -0.090 | 0.250 | 1,986 | 1.251 |
| 2007 | 0.834 | 0.852 | -0.120 | 0.406 | 1,487 | 0.782 |
| 2024 | 0.905 | 0.905 | 0.028 | 0.477 | 1,000 | 0.568 |

``` r
# (d) Simulated industry: M = 100,000 firms, log A ~ N(0, 0.85^2), sigma = 3, alpha = 1/3
set.seed(2027)
sim_case <- function(case, M = 1e5, sigma = sigma0, alpha = alpha0, sd_a = 0.85) {
  if (case == 5) {                                  # firm knows only a1 when it chooses inputs
    a1 <- rnorm(M, 0, sd_a / sqrt(2))
    la <- a1 + rnorm(M, 0, sd_a / sqrt(2))
  } else {
    la <- rnorm(M, 0, sd_a)
  }
  ty <- tk <- rep(0, M)
  if (case == 2) { ty <- rnorm(M, 0, 0.3); tk <- rnorm(M, 0, 0.5) }
  if (case == 3) ty <-  0.3 * la + rnorm(M, 0, 0.3)
  if (case == 4) ty <- -0.3 * la + rnorm(M, 0, 0.3)
  # Inputs from 2.5(c): log X = (sigma-1) log A - sigma log TFPR, with log TFPR = tau_Y + alpha tau_K
  lx <- if (case == 5) (sigma - 1) * a1 else (sigma - 1) * la - sigma * (ty + alpha * tk)
  # K / L = exp(-tau_K) and K^alpha L^(1-alpha) = X; revenue PY = (A X)^((sigma-1)/sigma)
  true <- data.table(industry = 1L, fyear = 1L,
                     k = exp(lx - (1 - alpha) * tk), l = exp(lx + alpha * tk),
                     py = exp((sigma - 1) / sigma * (la + lx)))
  obs <- copy(true)                                 # data with measurement error (cases 6-8)
  if (case == 6) obs[, py := py * exp(rnorm(M, 0, 0.5))]
  if (case == 7) obs[, k := k * exp(rnorm(M, 0, 0.8))]
  if (case == 8) obs[, l := l * exp(rnorm(M, 0, 0.5))]
  m <- hk_measures(obs, sigma, alpha)
  tr <- hk_measures(true, sigma, alpha)
  safe_cor <- function(x, y) if (sd(x) < 1e-8 || sd(y) < 1e-8) NA_real_ else cor(x, y)
  data.table(Case = case,
             `SD log TFPR` = sd(m$ltfpr),
             b = cov(m$ltfpr, m$la) / var(m$la),
             `Corr(TFPQ, TFPR)` = safe_cor(m$la, m$ltfpr),
             `Corr(TFPQ, tau_Y)` = safe_cor(m$la, m$tau_y),
             `Corr(TFPQ, tau_K)` = safe_cor(m$la, m$tau_k),
             `Measured gain (%)` = 100 * (exp(-m$log_E[1]) - 1),
             `True gain (%)` = 100 * (exp(-tr$log_E[1]) - 1))
}
# CHOICE: the "true" gain applies the same formula to the error-free data of the simulation
sim <- rbindlist(lapply(1:8, sim_case))
sim[, Description := c("No wedges, exact data", "Independent wedges", "tau_Y = 0.3 log A + noise",
                       "tau_Y = -0.3 log A + noise", "Inputs chosen on a1 only", "Sales measured with error",
                       "Capital measured with error", "Employment measured with error")]
setcolorder(sim, c("Case", "Description"))
kbl(sim, digits = 3)
```

| Case | Description | SD log TFPR | b | Corr(TFPQ, TFPR) | Corr(TFPQ, tau_Y) | Corr(TFPQ, tau_K) | Measured gain (%) | True gain (%) |
|---:|:---|---:|---:|---:|---:|---:|---:|---:|
| 1 | No wedges, exact data | 0.000 | 0.000 | NA | NA | NA | 0.000 | 0.000 |
| 2 | Independent wedges | 0.343 | 0.001 | 0.003 | 0.002 | 0.002 | 21.724 | 21.724 |
| 3 | tau_Y = 0.3 log A + noise | 0.393 | 0.301 | 0.647 | 0.647 | NA | 25.497 | 25.497 |
| 4 | tau_Y = -0.3 log A + noise | 0.393 | -0.298 | -0.647 | -0.647 | NA | 26.629 | 26.629 |
| 5 | Inputs chosen on a1 only | 0.400 | 0.333 | 0.705 | 0.705 | NA | 27.942 | 27.942 |
| 6 | Sales measured with error | 0.499 | 0.293 | 0.662 | 0.662 | NA | 47.141 | 0.000 |
| 7 | Capital measured with error | 0.267 | 0.090 | 0.301 | NA | 0.301 | 19.187 | 0.000 |
| 8 | Employment measured with error | 0.333 | 0.130 | 0.356 | 0.356 | -0.356 | 21.785 | 0.000 |

**Answer.** **(a)** In 2024 TFPR and the output wedge rise steeply with
TFPQ, by about half a log point per log point (b = 0.48), while the
capital wedge is flat. In 1987, 2007 and 2024 the correlation of TFPQ
with TFPR is 0.61, 0.83 and 0.91, with the output wedge 0.66, 0.85 and
0.91, and with the capital wedge -0.09, -0.12 and 0.03; b is 0.25, 0.41
and 0.48 (N = 1,986, 1,487 and 1,000).

**(b)** log A = (σ/(σ-1)) log PY - log X = log TFPR + (1/(σ-1)) log PY,
up to a constant. Hence Cov(log A, log TFPR) = Var(log TFPR) + Cov(log
PY, log TFPR)/(σ-1), which is zero if the slope of log PY on log TFPR is
-(σ-1). In the model log PY = (σ-1)(log A - log TFPR) + constant, so
this holds when wedges are independent of A (case 2 gives a correlation
of 0.003). The correlation is therefore not mechanical in exact data,
but errors in the three variables do create one (cases 6-8).

**(c)** From PY ∝ (AX)^((σ-1)/σ), log TFPR = ((σ-1)/σ) log A - (1/σ) log
X, so log X = (σ-1) log A - σ log TFPR and the input elasticity is
(σ-1) - σb. With b = 0 inputs respond as in the efficient allocation;
with b = (σ-1)/σ they do not respond at all; with b \< 0 they respond
too much. Our b implies elasticities of 1.25, 0.78 and 0.57 instead of
2: productive firms look too small, increasingly so.

**(d)** Independent wedges (case 2) give b = 0 and a gain of 21.7%;
wedges correlated with A (cases 3-4) give b = ±0.30 and gains of 25.5%
and 26.6%, because the correlation adds to the variance of TFPR. Inputs
chosen before a_2 is known (case 5) give b = 0.33 and 27.9% with no
policy wedge: this gain is relative to a planner who knows a_2.
Measurement error creates gains that do not exist: 47.1% (sales), 19.2%
(capital) and 21.8% (employment), against a true gain of 0.

**(e)** Our pattern (b \> 0, TFPQ correlated with TFPR and τ̂^Y but not
with τ̂^K) fits cases 3, 5 and 6; case 7 gives a correlation with τ̂^K
(0.30) but none with τ̂^Y, and case 8 a negative one. The 1987 values are
close to these cases, but in 2024 b (0.48) and the correlation (0.91)
exceed all of them, so the forces must be stronger or combined. To
separate them we would need physical output and prices, a second measure
of sales or inputs, and the panel: noise is not persistent, and in case
5 inputs catch up with productivity later.

## 2.6 Gains from reallocation

``` r
# Efficient allocation and gains
# (a) Efficient share of capital and labor of each firm in its industry
hk[, q := exp((sigma0 - 1) * (la - la_bar))]
# Check: the efficient shares add up to one in each industry
stopifnot(max(abs(hk[, sum(q), by = .(industry, fyear)]$V1 - 1)) < 1e-8)

# (b) Aggregate gain: industries weighted by their share of the year's sales
hk_gains <- function(f) {
  ind <- unique(f[, .(industry, fyear, M, py_s = exp(lpy_s), log_E)])
  ind[, theta := py_s / sum(py_s), by = fyear]
  ind[]
}
ind <- hk_gains(hk)
gains <- ind[, .(`Gain (%)` = 100 * (exp(-sum(theta * log_E)) - 1), Industries = .N, Firms = sum(M)),
             keyby = fyear]
kbl(gains[fyear %in% c(years3, 1997L, 2017L)], digits = 1)
```

| Year | Gain (%) | Industries | Firms |
|:-----|---------:|-----------:|------:|
| 1987 |     16.1 |         59 | 1,986 |
| 1997 |     26.7 |         56 | 2,319 |
| 2007 |     17.9 |         37 | 1,487 |
| 2017 |     44.6 |         25 | 1,026 |
| 2024 |     34.1 |         23 | 1,000 |

``` r
kbl(ind[fyear == 2024][order(-theta)][1:8, .(Industry = ind_label(industry), Firms = M,
                                             `Sales share (%)` = 100 * theta,
                                             `Gain 100 (1/E - 1) (%)` = 100 * (exp(-log_E) - 1))],
    digits = 1)
```

| Industry | Firms | Sales share (%) | Gain 100 (1/E - 1) (%) |
|:---|---:|---:|---:|
| 291 Petroleum refining | 13 | 26.0 | 31.0 |
| 371 Motor vehicles and equipment | 45 | 15.3 | 22.8 |
| 283 Drugs | 350 | 10.1 | 35.6 |
| 367 Electronic components | 97 | 7.8 | 80.2 |
| 372 Aircraft and parts | 22 | 7.0 | 8.5 |
| 357 Computer and office equipment | 28 | 6.6 | 88.1 |
| 208 Beverages | 22 | 5.2 | 36.6 |
| 384 Medical instruments and supplies | 142 | 5.1 | 15.0 |

``` r
# (c) Motor vehicles (SIC 371), 2024: efficient against actual share of employment
mv <- hk[industry == 371 & fyear == 2024]
mv[, l_share := l / sum(l)]
ggplot(mv, aes(l_share, q)) +
  geom_abline(intercept = 0, slope = 1, colour = "#666666", linetype = "dashed") +
  geom_point(colour = pal[1], size = 2.5) +
  scale_x_log10() + scale_y_log10() +
  labs(title = "Motor vehicles (SIC 371), 2024: efficient vs actual size",
       x = "Actual share of industry employment (log scale)",
       y = "Efficient share q of K and L (log scale)")
```

![](hw2_solution_files/figure-commonmark/q2-6-1.png)

``` r
kbl(mv[, .(Firms = .N, `Share of employment (%)` = 100 * sum(l_share), `Efficient share (%)` = 100 * sum(q),
           `Mean log TFPR dev` = mean(d_tfpr), `Mean output wedge` = mean(d_ty),
           `Mean capital wedge` = mean(d_tk)),
          keyby = .(Group = fifelse(q > l_share, "Should expand (q > actual)", "Should shrink"))], digits = 2)
```

| Group | Firms | Share of employment (%) | Efficient share (%) | Mean log TFPR dev | Mean output wedge | Mean capital wedge |
|:---|---:|---:|---:|---:|---:|---:|
| Should expand (q \> actual) | 6 | 44.04 | 81.14 | 1.12 | 1.41 | -0.88 |
| Should shrink | 39 | 55.96 | 18.86 | -0.17 | -0.22 | 0.13 |

``` r
# All industries, 2024: firm sales relative to the industry mean, actual and efficient
# With equal TFPR, revenue is proportional to inputs, so efficient relative sales = q M
size_cmp <- hk[fyear == 2024, .(Actual = log(py / mean(py)), Efficient = log(q * .N)), by = industry]
size_cmp <- melt(size_cmp, id.vars = "industry", variable.name = "Allocation")
kbl(size_cmp[, .(`SD of log relative sales` = sd(value),
                 `P90-P10` = diff(quantile(value, c(0.1, 0.9))), Firms = .N), keyby = Allocation], digits = 2)
```

| Allocation | SD of log relative sales | P90-P10 | Firms |
|:-----------|-------------------------:|--------:|------:|
| Actual     |                     2.93 |    7.61 | 1,000 |
| Efficient  |                     5.23 |   12.98 | 1,000 |

``` r
ggplot(size_cmp, aes(value, colour = Allocation)) +
  geom_density(linewidth = 0.8) +
  scale_colour_manual(values = pal[1:2]) +
  labs(title = "Firm size relative to the industry mean, 2024",
       x = "log(sales / industry mean sales)", y = "Density")
```

![](hw2_solution_files/figure-commonmark/q2-6-2.png)

``` r
# (d) Two firms with equal revenue: PY = (2, 2), K = (1, 4), L = (4, 1), alpha = 1/2
pair <- hk_measures(data.table(industry = 1L, fyear = 1L, py = c(2, 2), k = c(1, 4), l = c(4, 1)),
                    sigma = sigma0, alpha = 1 / 2)
kbl(pair[, .(Firm = 1:2, TFPR = exp(ltfpr), `PY / K` = py / k, `PY / L` = py / l, TFPQ = exp(la),
             `Gain 100 (1/E - 1) (%)` = 100 * (exp(-log_E) - 1))], digits = 3)
```

| Firm | TFPR | PY / K | PY / L |  TFPQ | Gain 100 (1/E - 1) (%) |
|-----:|-----:|-------:|-------:|------:|-----------------------:|
|    1 |    1 |    2.0 |    0.5 | 1.414 |                     25 |
|    2 |    1 |    0.5 |    2.0 | 1.414 |                     25 |

``` r
# (e) Lognormal approximation sigma/2 Var(log TFPR) against the exact -log E, 2024
lognorm <- hk[fyear == 2024, .(Firms = .N, py_s = exp(lpy_s[1]), `Var(log TFPR)` = var(d_tfpr),
                               `Excess kurtosis of log TFPR` = mean(d_tfpr^4) / mean(d_tfpr^2)^2 - 3,
                               `Approx. (sigma/2) Var` = sigma0 / 2 * var(d_tfpr),
                               `Same, Var weighted by sales` = sigma0 / 2 *
                                 weighted.mean((ltfpr - weighted.mean(ltfpr, py))^2, py),
                               `Exact -log E` = -log_E[1]), by = industry]
lognorm <- lognorm[order(-py_s)][1:8][, Industry := ind_label(industry)]
setcolorder(lognorm, "Industry")
kbl(lognorm[, !c("industry", "py_s")], digits = 3)
```

| Industry | Firms | Var(log TFPR) | Excess kurtosis of log TFPR | Approx. (sigma/2) Var | Same, Var weighted by sales | Exact -log E |
|:---|---:|---:|---:|---:|---:|---:|
| 291 Petroleum refining | 13 | 1.564 | 4.273 | 2.346 | 0.267 | 0.270 |
| 371 Motor vehicles and equipment | 45 | 1.420 | 4.095 | 2.130 | 0.133 | 0.205 |
| 283 Drugs | 350 | 2.963 | 0.062 | 4.444 | 0.264 | 0.305 |
| 367 Electronic components | 97 | 1.347 | 5.117 | 2.021 | 0.423 | 0.589 |
| 372 Aircraft and parts | 22 | 0.291 | 2.313 | 0.436 | 0.029 | 0.082 |
| 357 Computer and office equipment | 28 | 1.040 | 5.623 | 1.560 | 0.565 | 0.632 |
| 208 Beverages | 22 | 0.805 | -0.113 | 1.208 | 0.214 | 0.312 |
| 384 Medical instruments and supplies | 142 | 0.917 | 6.423 | 1.375 | 0.120 | 0.139 |

**Answer.** **(a)** Equal marginal products imply equal K/L and equal
TFPR. With PY ∝ (AX)^((σ-1)/σ), TFPR = PY/X is equal across firms only
if X_si ∝ A_si^(σ-1), so each firm gets the share q_si =
(A_si/Ā_s)^(σ-1) of K_s and L_s. For E_s: TFP_s = TFPR_bar_s / P_s, P_s
= (Σ P_si^(1-σ))^(1/(1-σ)) and P_si = TFPR_si / A_si, so TFP_s = \[Σ
(A_si TFPR_bar_s / TFPR_si)^(σ-1)\]^(1/(σ-1)); dividing by Ā_s gives the
first form. With κ_s = 1, A_si / TFPR_si = (P_siY_si)^(1/(σ-1)), so the
sum is P_sY_s and the closed form follows. The code checks that both
agree.

**(b)** The aggregate gain is 16.1% in 1987, 17.9% in 2007 and 34.1% in
2024 (1,986 firms in 59 industries, 1,487 in 37 and 1,000 in 23). HK
find 31% in 1987 and 43% in 1997, against 16.1% and 26.7% here; we reach
their range only in 2000 and from 2012 on (peak 44.6% in 2017). Among
the largest industries in 2024 the gain is 31.0% in petroleum refining
(13 firms, 26% of sales), 22.8% in motor vehicles (45 firms), 35.6% in
drugs (350), 80.2% in electronic components (97) and 88.1% in computers
(28).

**(c)** In motor vehicles 6 of 45 firms should expand; their TFPR is on
average 1.12 log points above the industry mean (-0.17 for the others).
They hold 44% of employment but would get 81% of the inputs. Across all
industries, efficient sizes are much more dispersed than actual ones (SD
of log relative sales 5.23 against 2.93, 1,000 firms), consistent with b
\> 0.

**(d)** Both firms have TFPR = 1, but PY/K is 2 and 0.5 and PY/L is 0.5
and 2, so moving capital to firm 1 and labor to firm 2 raises output by
25%. Zero TFPR dispersion does not imply no misallocation: opposite
wedges on capital and labor cancel in TFPR.

**(e)** In the eight largest industries of 2024 (13 to 350 firms), the
lognormal formula overstates the exact log gain by a factor of 2.5 to 15
(2.35 against 0.27 in refining, 4.44 against 0.31 in drugs). The main
reason is weighting: the formula counts all firms equally, while in E_s
firms count by their sales, and the extreme TFPRs belong to tiny firms.
With sales weights the same formula gives 0.27 in refining, equal to the
exact value, and 0.26 against 0.31 in drugs; in the other large
industries it is much closer to the exact gain, but below it, partly
because it ignores differences in K/L. Under lognormality the two
variances would be equal, so the assumption fails here.

## 2.7 Evolution over time

``` r
# Time series of dispersion and gains
hk_by_year <- function(f) {
  g <- hk_gains(f)[, .(gain = 100 * (exp(-sum(theta * log_E)) - 1), industries = .N), keyby = fyear]
  d <- f[, .(firms = .N, sd_tfpq = sd(d_tfpq), sd_tfpr = sd(d_tfpr), sd_ty = sd(d_ty), sd_tk = sd(d_tk),
             b = cov(d_tfpr, d_tfpq) / var(d_tfpq)), keyby = fyear]
  d[g, on = "fyear"]
}

# (a) Baseline series
by_year <- hk_by_year(hk)
fwrite(by_year, "../output/hk_by_year.csv")
ggplot(melt(by_year, id.vars = "fyear", measure.vars = c("sd_tfpq", "sd_tfpr", "sd_ty", "sd_tk")),
       aes(fyear, value, colour = variable)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = pal[1:4],
                      labels = c("log TFPQ", "log TFPR", "Output wedge", "Capital wedge")) +
  labs(title = "Within-industry dispersion of productivity and wedges",
       x = "Fiscal year", y = "Standard deviation (log points)")
```

![](hw2_solution_files/figure-commonmark/q2-7-1.png)

``` r
ggplot(melt(by_year, id.vars = "fyear", measure.vars = c("b", "gain", "firms", "industries")),
       aes(fyear, value)) +
  geom_line(colour = pal[1], linewidth = 0.8) +
  facet_wrap(~variable, scales = "free_y",
             labeller = as_labeller(c(b = "Slope b of TFPR on TFPQ", gain = "Gain from reallocation (%)",
                                      firms = "Firms", industries = "Industries"))) +
  labs(title = "Slope b, gains and sample size over time", x = "Fiscal year", y = NULL)
```

![](hw2_solution_files/figure-commonmark/q2-7-2.png)

``` r
# (b) Firms with a TFPR more than 2 log points below their industry, 2024
y24 <- hk[fyear == 2024]
y24[, is_low := (ltfpr - ltfpr_bar) < -2]
kbl(y24[, .(Firms = .N, `Share of sales (%)` = 100 * sum(py) / sum(y24$py),
            `Median sales (m USD)` = median(py), `Median employment` = 1000 * median(l),
            `Median log TFPQ dev` = median(d_tfpq)),
        keyby = .(Group = fifelse(is_low, "TFPR < industry - 2 log points", "Other firms"))], digits = 2)
```

| Group | Firms | Share of sales (%) | Median sales (m USD) | Median employment | Median log TFPQ dev |
|:---|---:|---:|---:|---:|---:|
| Other firms | 867 | 99.99 | 264.32 | 579 | 0.80 |
| TFPR \< industry - 2 log points | 133 | 0.01 | 1.04 | 60 | -4.16 |

``` r
kbl(head(y24[is_low == TRUE, .(Firms = .N), by = .(Industry = ind_label(industry))][order(-Firms)], 5))
```

| Industry                              | Firms |
|:--------------------------------------|------:|
| 283 Drugs                             |    92 |
| 384 Medical instruments and supplies  |     9 |
| 367 Electronic components             |     5 |
| 382 Measuring and control instruments |     5 |
| 371 Motor vehicles and equipment      |     5 |

``` r
# SD of TFPR: baseline, without pharmaceuticals (all steps redone), weighted by sales
# CHOICE: the weighted SD uses sales weights around the sales-weighted industry mean
hk_np <- hk_pipeline(base[industry != 283])
hk_check(hk_np)
wsd <- hk[, .(dev = ltfpr - weighted.mean(ltfpr, py), py), by = .(industry, fyear)]
wsd <- wsd[, .(value = sqrt(weighted.mean(dev^2, py))), keyby = fyear]
sd_cmp <- rbind(by_year[, .(fyear, series = "Baseline", value = sd_tfpr)],
                hk_by_year(hk_np)[, .(fyear, series = "Without drugs (SIC 283)", value = sd_tfpr)],
                wsd[, .(fyear, series = "Weighted by sales", value)])
sd_cmp[, series := factor(series, levels = c("Baseline", "Without drugs (SIC 283)", "Weighted by sales"))]
ggplot(sd_cmp, aes(fyear, value, colour = series)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = pal[1:3]) +
  labs(title = "Within-industry SD of log TFPR", x = "Fiscal year", y = "Standard deviation (log points)")
```

![](hw2_solution_files/figure-commonmark/q2-7-3.png)

``` r
kbl(dcast(sd_cmp[fyear %in% c(years3, 2017L)], fyear ~ series, value.var = "value"), digits = 3)
```

| Year | Baseline | Without drugs (SIC 283) | Weighted by sales |
|:-----|---------:|------------------------:|------------------:|
| 1987 |    0.499 |                   0.470 |             0.268 |
| 2007 |    0.912 |                   0.692 |             0.279 |
| 2017 |    1.079 |                   0.681 |             0.451 |
| 2024 |    1.299 |                   0.915 |             0.401 |

``` r
# (c) Contributions -theta_s log E_s to the log gain: change between 2007 and 2017
ind[, contrib := -theta * log_E]
ch <- merge(ind[fyear == 2007, .(industry, c2007 = contrib, M2007 = M, th2007 = theta, e2007 = -log_E)],
            ind[fyear == 2017, .(industry, c2017 = contrib, M2017 = M, th2017 = theta, e2017 = -log_E)],
            by = "industry", all = TRUE)
setnafill(ch, fill = 0, cols = c("c2007", "c2017", "M2007", "M2017"))
ch[, change := c2017 - c2007]
# Check: the contributions add up to the change in the log gain
stopifnot(abs(sum(ch$change) - log(1 + gains[fyear == 2017, `Gain (%)`] / 100) +
              log(1 + gains[fyear == 2007, `Gain (%)`] / 100)) < 1e-8)
kbl(ch[order(-change)][1:6, .(Industry = ind_label(industry), `Firms 2007` = M2007, `Firms 2017` = M2017,
                              `Contribution 2007` = c2007, `Contribution 2017` = c2017, Change = change,
                              `Share of total change (%)` = 100 * change / sum(ch$change))], digits = 3)
```

| Industry | Firms 2007 | Firms 2017 | Contribution 2007 | Contribution 2017 | Change | Share of total change (%) |
|:---|---:|---:|---:|---:|---:|---:|
| 291 Petroleum refining | 14 | 13 | 0.023 | 0.117 | 0.095 | 46.419 |
| 357 Computer and office equipment | 85 | 46 | 0.010 | 0.049 | 0.038 | 18.885 |
| 367 Electronic components | 169 | 111 | 0.026 | 0.052 | 0.026 | 12.870 |
| 283 Drugs | 320 | 328 | 0.022 | 0.044 | 0.022 | 10.667 |
| 208 Beverages | 20 | 25 | 0.005 | 0.014 | 0.008 | 4.102 |
| 331 Steel works | 17 | 15 | 0.001 | 0.009 | 0.008 | 3.744 |

``` r
# Is a larger contribution due to the industry's sales share or to its efficiency loss?
kbl(ch[order(-change)][1:6, .(Industry = ind_label(industry),
                              `Sales share 2007 (%)` = 100 * th2007, `Sales share 2017 (%)` = 100 * th2017,
                              `-log E 2007` = e2007, `-log E 2017` = e2017)], digits = 3)
```

| Industry | Sales share 2007 (%) | Sales share 2017 (%) | -log E 2007 | -log E 2017 |
|:---|---:|---:|---:|---:|
| 291 Petroleum refining | 32.124 | 25.769 | 0.071 | 0.455 |
| 357 Computer and office equipment | 2.404 | 10.519 | 0.429 | 0.464 |
| 367 Electronic components | 5.202 | 6.976 | 0.500 | 0.749 |
| 283 Drugs | 9.698 | 10.157 | 0.226 | 0.430 |
| 208 Beverages | 4.013 | 4.829 | 0.129 | 0.280 |
| 331 Steel works | 0.577 | 2.020 | 0.178 | 0.428 |

``` r
# Largest firms of the industry with the largest increase, 2017 (no identifiers)
top_ind <- ch[which.max(change), industry]
kbl(hk[industry == top_ind & fyear == 2017][order(-py)][1:8,
       .(`Sales rank` = 1:8, `Share of industry sales (%)` = 100 * py / exp(lpy_s),
         `Share of employment (%)` = 100 * l / exp(ll_s), `Efficient share q (%)` = 100 * q,
         `log TFPR dev` = ltfpr - ltfpr_bar, `log TFPQ dev` = d_tfpq,
         `Output wedge` = tau_y, `Capital wedge` = tau_k)], digits = 2)
```

| Sales rank | Share of industry sales (%) | Share of employment (%) | Efficient share q (%) | log TFPR dev | log TFPQ dev | Output wedge | Capital wedge |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 1 | 34.34 | 32.14 | 11.81 | -0.08 | 1.00 | 0.07 | -0.43 |
| 2 | 18.46 | 23.97 | 3.58 | -0.37 | 0.40 | -0.26 | -0.31 |
| 3 | 12.93 | 6.74 | 23.89 | 0.76 | 1.35 | 0.65 | 0.33 |
| 4 | 12.80 | 4.62 | 40.42 | 1.03 | 1.62 | 1.02 | 0.03 |
| 5 | 9.70 | 20.23 | 2.35 | -0.25 | 0.19 | -0.74 | 1.45 |
| 6 | 4.95 | 6.60 | 2.85 | 0.18 | 0.29 | -0.29 | 1.40 |
| 7 | 3.15 | 1.46 | 11.65 | 1.11 | 0.99 | 0.77 | 1.02 |
| 8 | 1.05 | 1.82 | 0.65 | 0.21 | -0.45 | -0.55 | 2.29 |

**Answer.** **(a)** From 1987 to 2024 the SD of TFPQ doubles (1.22 to
2.46) and those of TFPR and the output wedge rise from 0.5 to 1.3, while
the capital wedge stays between 0.84 and 1.17. b rises from 0.25 to
0.48. The gain is not a steady trend: 16.1% in 1987, about 36% in 2000,
17.9% in 2007, 44.6% in 2017 and 34.1% in 2024. The sample shrinks from
1,986 firms in 59 industries to 1,000 in 23.

**(b)** In 2024, 133 firms have a TFPR more than 2 log points below
their industry. They are tiny (median sales of 1.0 million USD, against
264 million for the other 867, and 0.01% of total sales), and 92 of them
are in Drugs. Without Drugs the SD of TFPR still rises, but from 0.47 to
0.92 instead of 0.50 to 1.30; weighted by sales it rises only from 0.27
to 0.40. Drugs explain almost half of the rise in unweighted dispersion,
and small firms most of it.

**(c)** Between 2007 and 2017 (1,487 firms in 37 industries, then 1,026
in 25), petroleum refining (14 and 13 firms) accounts for 46% of the
increase in the log gain, computers (85 and 46 firms) for 19%,
electronic components (169 and 111) for 13% and drugs (320 and 328) for
11%. The reasons differ: refining’s sales share *falls* (32% to 26%) but
its log loss jumps from 0.07 to 0.46, while the log loss in computers
barely changes (0.43 to 0.46) and their sales share rises from 2% to
11%, a composition effect.

In refining in 2017 the two largest firms (34% and 18% of sales) would
shrink to 12% and 4% of inputs, while the third and fourth (13% each)
would get 24% and 40%. This is probably not misallocation. Refiners’
sales are mostly the cost of crude oil, so a firm that only refines has
high sales per worker and per unit of capital, while an integrated firm
also uses workers and capital in extraction. A plausible reason for the
rise is that some integrated firms split in these years (Marathon
Petroleum became a separate company in 2011, Phillips 66 in 2012), which
adds large pure refiners to the sample without any new distortion.

**(d)** The measured gain doubles, from 16.1% in 1987 to 34.1% in 2024,
and sales-weighted dispersion also rises, so something changed among
large firms too. But this is weak evidence of more misallocation: almost
half of the 2007-2017 increase comes from refining alone. *Composition*:
the sample halves, and drugs go from 22% of firms in 2007 to 35% in
2024. *Measurement error* in sales, intangible capital and headcounts
raises TFPR dispersion. *Markups* that differ across firms look like
output wedges. *Technology*: different material shares or α within an
industry also look like wedges.

## 2.8 Robustness

``` r
# Robustness cases
base_firms <- hk[, names(base), with = FALSE]    # firms of the baseline (trimmed) sample

# 4: capital share of each SIC2 sector from 1.4, rescaled to constant returns
alpha_sec <- el[, .(sic2, alpha_s = coef_lk / (coef_lk + coef_ln))]
bf4 <- merge(base_firms, alpha_sec, by = "sic2", all.x = TRUE, sort = FALSE)
# CHOICE: a sector whose estimate is missing or outside (0, 1) keeps alpha = 1/3
bf4[is.na(alpha_s) | alpha_s <= 0 | alpha_s >= 1, alpha_s := alpha0]
kbl(unique(bf4[, .(SIC2 = sic2, alpha_s)])[order(SIC2)][, as.list(c(summary(alpha_s), Sectors = .N))],
    digits = 3)
```

| Min. | 1st Qu. | Median |  Mean | 3rd Qu. |  Max. | Sectors |
|-----:|--------:|-------:|------:|--------:|------:|--------:|
| 0.21 |   0.239 |  0.256 | 0.278 |   0.294 | 0.481 |      19 |

``` r
# 5: capital = average of net PP&E at the beginning and at the end of the year
# CHOICE: firms without a positive average net PP&E are dropped; benchmarks are recomputed
# on the remaining firms, with no new trimming or 10-firm rule
bf5 <- copy(base_firms)[, k := (ppent + ppent_open) / 2][k > 0]

cases <- list(`1 Baseline` = hk,
              `2 No trimming` = hk_raw,
              `3 sigma = 5` = hk_measures(base_firms, sigma = 5),
              `4 alpha by SIC2 sector` = hk_measures(bf4, alpha = bf4$alpha_s),
              `5 Capital = average net PP&E` = hk_measures(bf5))
rob <- rbindlist(lapply(names(cases), function(nm) hk_by_year(cases[[nm]])[, case := nm]))
fwrite(rob, "../output/hk_robustness_by_year.csv")
cat("Firm-years dropped in case 5 (no positive average net PP&E):", nrow(base_firms) - nrow(bf5), "\n")
```

    Firm-years dropped in case 5 (no positive average net PP&E): 221 

``` r
rob3 <- dcast(rob[fyear %in% years3], case ~ fyear, value.var = c("gain", "sd_tfpr", "b"))
setnames(rob3, sub("^(gain|sd_tfpr|b)_(\\d+)$", "\\1 \\2", names(rob3)))
kbl(rob3, digits = 2)
```

| case | gain 1987 | gain 2007 | gain 2024 | sd_tfpr 1987 | sd_tfpr 2007 | sd_tfpr 2024 | b 1987 | b 2007 | b 2024 |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 1 Baseline | 16.06 | 17.93 | 34.07 | 0.50 | 0.91 | 1.30 | 0.25 | 0.41 | 0.48 |
| 2 No trimming | 21.29 | 21.22 | 47.40 | 0.66 | 1.08 | 1.48 | 0.33 | 0.45 | 0.50 |
| 3 sigma = 5 | 30.90 | 30.22 | 56.94 | 0.50 | 0.91 | 1.30 | 0.50 | 0.63 | 0.68 |
| 4 alpha by SIC2 sector | 14.49 | 17.26 | 32.92 | 0.48 | 0.90 | 1.29 | 0.25 | 0.41 | 0.47 |
| 5 Capital = average net PP&E | 13.21 | 16.18 | 32.15 | 0.49 | 0.91 | 1.29 | 0.24 | 0.40 | 0.48 |

``` r
# Level and evolution: mean gain, change 1987-2024, correlation with the baseline series
gain_wide <- dcast(rob, fyear ~ case, value.var = "gain")
rob_sum <- rob[, .(`Mean gain (%)` = mean(gain),
                   `Gain 2024 - gain 1987` = gain[fyear == 2024] - gain[fyear == 1987]), by = .(Case = case)]
rob_sum[, `Corr with baseline gains` := cor(gain_wide[, -1])[, "1 Baseline"][Case]]
kbl(rob_sum, digits = 2)
```

| Case | Mean gain (%) | Gain 2024 - gain 1987 | Corr with baseline gains |
|:---|---:|---:|---:|
| 1 Baseline | 28.77 | 18.01 | 1.00 |
| 2 No trimming | 32.09 | 26.11 | 0.89 |
| 3 sigma = 5 | 49.01 | 26.04 | 0.97 |
| 4 alpha by SIC2 sector | 27.76 | 18.43 | 1.00 |
| 5 Capital = average net PP&E | 25.59 | 18.94 | 0.98 |

``` r
ggplot(rob, aes(fyear, gain, colour = case)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = pal[1:5]) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(title = "Gains from reallocation under alternative choices",
       x = "Fiscal year", y = "Gain 100 (Y efficient / Y - 1) (%)")
```

![](hw2_solution_files/figure-commonmark/q2-8-1.png)

**Answer.** In 1987, 2007 and 2024 the gain is 16.1%, 17.9% and 34.1% in
the baseline; 21.3%, 21.2% and 47.4% without trimming; 30.9%, 30.2% and
56.9% with σ = 5; 14.5%, 17.3% and 32.9% with sector capital shares; and
13.2%, 16.2% and 32.2% with average net PP&E (221 firm-years dropped).
Cases 1, 3 and 4 use the 62,094 trimmed firm-years (1,986, 1,487 and
1,000 firms in 1987, 2007 and 2024), case 5 the same minus those 221,
and case 2 all 65,033 firm-years of 2.1 (2,096, 1,545 and 1,050 firms).

*Level and evolution.* σ matters most for the level (mean gain 49.0%
against 28.8%), then trimming (32.1%); the capital share and the measure
of capital move it by 1-3 points. The evolution is robust: all series
rise sharply between 2010 and 2013, and their correlation with the
baseline is 0.89-1.00. The lowest is without trimming, where single
extreme firms move the series. The 1987-2024 increase is 18-19 points in
cases 1, 4 and 5, and 26 points in cases 2 and 3.

*Role of σ.* When goods are closer substitutes, moving inputs to
productive firms lowers their prices less, so reallocation raises output
more. In the lognormal case the log gain is proportional to σ, and here
it rises by a factor of 1.5-1.8, close to 5/3. σ leaves TFPR unchanged
but raises b (0.25 to 0.50 in 1987), because log A = log TFPR + log
PY/(σ-1): a higher σ puts less weight on sales, so measured TFPQ moves
closer to TFPR.
