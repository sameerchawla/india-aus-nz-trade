# India–Australia / New Zealand Trade: Exchange-Rate Exposure and Stress Test | R

How exposed is India's merchandise trade with Australia and New Zealand to the exchange rate, and what would an Indian importer or exporter need from a transaction bank (trade finance, hedging)?

## Data
| Source | Used for |
|---|---|
| UN Comtrade | Annual bilateral trade by HS chapter, 2010–2025 (India as reporter) |
| IMF IMTS | Monthly bilateral trade, 2010–2025 (192 months per series) |
| FRED | Daily USD/INR, USD/AUD, USD/NZD; INR/AUD and INR/NZD built as cross rates |

## Method
1. Trade balance and top-10 HS chapters in each direction, with shares of trade; HHI concentration across all chapters.
2. FX volatility (annualised, daily log returns) and largest calendar-year move.
3. Regressions of log trade value on log exchange rate (levels) and trade growth on FX growth, using the cross rate and USD/INR separately. Australia models include a post-ECTA indicator (agreement in force 29 Dec 2022). Annual models use HAC lag 1; monthly models add month dummies and HAC lag 12.
4. Stress test: extra rupee cost of the top-10 import chapters under 5% and 10% INR depreciation, with USD invoice values held fixed.

## Key findings
- **Australia is a large, concentrated deficit.** 2025 imports USD 16.0bn vs exports USD 7.75bn (deficit USD 8.21bn). Mineral fuels (49.2%) and precious metals (18.7%) are 67.9% of imports; import HHI 2,909 vs export HHI 1,982.
- **New Zealand is small and diversified.** Total trade USD 1.23bn, with a small surplus for India every year since 2020; HHI 904 (imports) and 643 (exports).
- **FX volatility.** Annualised volatility vs INR: AUD 10.4%, NZD 11.1%, USD 6.75%. The largest calendar-year move was in 2011 (AUD +19.8%, NZD +20.1%, USD +18.3%).
- **USD/INR matters more than the cross rate for Australian imports.** Monthly levels β = −2.39 (p = 0.003) and growth β = −2.74 (p = 0.005); the INR/AUD cross rate is insignificant (levels p = 0.54, growth p = 0.26). This is consistent with USD invoicing. The post-ECTA indicator is insignificant in every Australian model.
- **Other FX coefficients are weak.** The NZ exports/NZD levels coefficient (0.49, p = 0.013) does not carry over to the growth model, so it likely reflects trend.
- **Stress test (top-10 Australian import chapters, fixed USD invoices).** Base INR 1.30 lakh crore; a 5% depreciation adds INR 6,508 crore and 10% adds INR 13,017 crore. NZ equivalents: INR 218 crore and INR 436 crore. For a USD 1 million invoice at INR 87.15/USD, the extra cost is INR 43.6 lakh (5%) or INR 87.2 lakh (10%).

## Figures
**Trade structure**

![Trade trends](figures/01_trade_trends.png)
![Trade balance](figures/02_trade_balance.png)
![Australia imports](figures/03_aus_imports_top10.png)
![Australia exports](figures/04_aus_exports_top10.png)
![NZ imports](figures/05_nz_imports_top10.png)
![NZ exports](figures/06_nz_exports_top10.png)
![Concentration](figures/07_hhi_concentration.png)

**Exchange rates**

![FX rates](figures/08_fx_rates.png)
![FX volatility](figures/09_fx_volatility.png)

**Exposure and stress test**

![Annual sensitivity](figures/12_fx_sensitivity_annual.png)
![Monthly trade index](figures/13_monthly_trade_index.png)
![Monthly sensitivity](figures/14_fx_sensitivity_monthly.png)
![Stress test Australia](figures/10_stress_test_australia.png)
![Stress test NZ](figures/11_stress_test_nz.png)

## Limitations
- All estimates are associations, not causal effects. The post-ECTA window is short, and COVID and commodity prices confound it.
- Levels regressions on trending series can be spurious; annual models have only 15–16 observations.
- The stress test covers top-10 chapters only and assumes no hedging and no quantity response.
- Invoice currency is assumed to be mostly USD; it is not observed in the data.

## Repository structure
```
R/analysis.R     full pipeline: downloads, tables, models, figures
figures/         charts (re-created by the script)
data/            cached downloads (created on first run)
results/         output tables (created on first run)
```

## Run
Open the folder as an RStudio project (internet needed on first run), then:
```r
source("R/analysis.R")
```
Packages: dplyr, tidyr, purrr, ggplot2, httr2, quantmod, stringr, lmtest, sandwich, readimf. R 4.5.
