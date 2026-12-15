# India - Australia / New Zealand: trade, exchange-rate exposure and stress test
# Run top to bottom from the project root (RStudio: open the folder as a project).
# Needs internet: UN Comtrade (annual trade), FRED (FX), IMF IMTS (monthly trade).
# Writes: data/*.csv (cached downloads), results/*.csv, figures/*.png

pkgs <- c("dplyr","tidyr","purrr","ggplot2","httr2","quantmod","stringr",
          "lmtest","sandwich","readimf")
miss <- setdiff(pkgs, rownames(installed.packages()))
if (length(miss)) install.packages(miss, repos = "https://cloud.r-project.org")
invisible(lapply(pkgs, library, character.only = TRUE))

options(timeout = 120, scipen = 999, tibble.width = Inf)
theme_set(theme_minimal(base_size = 12))
for (d in c("data","results","figures")) dir.create(d, showWarnings = FALSE)

years     <- 2010:2025
countries <- c("36" = "Australia", "554" = "New Zealand")
flows     <- c(M = "Imports", X = "Exports")
IMPORT_COL <- "#B34A40"; EXPORT_COL <- "#28749A"

save_fig <- function(p, name, w = 9, h = 5)
  ggsave(file.path("figures", paste0(name, ".png")), p, width = w, height = h, dpi = 150, bg = "white")

# Download once, then reuse the CSV (re-run is offline and reproducible)
cached <- function(path, expr) {
  if (file.exists(path)) return(as_tibble(read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)))
  x <- expr; write.csv(x, path, row.names = FALSE); x
}

# 1. Annual trade: UN Comtrade (India as reporter) ------------------------
get_trade <- function(period, commodity = "TOTAL", partner = "36,554") {
  req <- request("https://comtradeapi.un.org/public/v1/preview/C/A/HS") |>
    req_url_query(period = period, reporterCode = 699, partnerCode = partner,
                  partner2Code = 0, flowCode = "M,X", cmdCode = commodity,
                  customsCode = "C00", motCode = 0, maxRecords = 500,
                  breakdownMode = "classic", includeDesc = "true") |>
    req_timeout(45) |> req_retry(max_tries = 2)
  message("Comtrade: ", period, " / ", commodity, " / ", partner); Sys.sleep(1.2)
  x <- resp_body_json(req_perform(req), simplifyVector = TRUE)$data
  if (NROW(x) == 0) return(tibble())
  if (NROW(x) >= 500) stop("Possible API truncation; reduce query scope.")
  as_tibble(x) |> transmute(Period = as.integer(period),
    Country = unname(countries[as.character(partnerCode)]),
    Flow = unname(flows[as.character(flowCode)]), HS = as.character(cmdCode),
    Commodity = cmdDesc, Value = as.numeric(primaryValue)) |>
    filter(!is.na(Country), !is.na(Flow), !is.na(Value))
}
safe_trade <- function(...) tryCatch(get_trade(...), error = function(e) {
  message("Download failed: ", conditionMessage(e)); tibble() })

trade <- cached("data/comtrade_annual_total.csv", map_dfr(years, safe_trade))
if (!nrow(trade)) stop("No Comtrade data: check internet/API access and rerun.")
if (anyDuplicated(trade[c("Period","Country","Flow","HS")])) stop("Duplicate annual records.")

annual <- trade |> select(Period, Country, Flow, Value) |>
  complete(Period = years, Country = unname(countries), Flow = unname(flows))
latest <- annual |> group_by(Period) |> summarise(ok = all(!is.na(Value))) |>
  filter(ok) |> pull(Period) |> max()

balance <- annual |> pivot_wider(names_from = Flow, values_from = Value) |>
  mutate(Balance = Exports - Imports, Total = Exports + Imports)
cat("\nANNUAL TRADE (USD BILLION)\n")
print(balance |> mutate(across(c(Imports, Exports, Balance, Total), ~ round(.x/1e9, 3))), n = Inf)
write.csv(balance, "results/trade_balance_annual.csv", row.names = FALSE)

save_fig(ggplot(annual, aes(Period, Value/1e9, colour = Flow)) +
  geom_line(linewidth = .8) + geom_point(size = 1.5) +
  geom_vline(data = data.frame(Country = "Australia"), aes(xintercept = 2022.99), linetype = "dashed") +
  facet_wrap(~Country, scales = "free_y") +
  labs(title = "India: bilateral merchandise trade", x = "Year", y = "USD billion",
       subtitle = "Dashed line: India-Australia ECTA in force, 29 December 2022",
       caption = "Source: UN Comtrade"), "01_trade_trends", 10, 5)

save_fig(ggplot(balance, aes(Period, Balance/1e9, fill = Balance > 0)) +
  geom_col(show.legend = FALSE) + geom_hline(yintercept = 0) +
  facet_wrap(~Country, scales = "free_y") +
  labs(title = "India: bilateral trade balance", x = "Year", y = "USD billion",
       caption = "Source: UN Comtrade"), "02_trade_balance", 10, 5)

# 2. Commodity structure: HS chapters, latest year ------------------------
products <- cached("data/comtrade_hs2_latest.csv",
                   map_dfr(names(countries), ~ safe_trade(latest, "AG2", partner = .x)))
products <- products |> mutate(HS = as.character(HS)) |>
  filter(str_detect(HS, "^[0-9]{1,2}$")) |> mutate(HS = str_pad(HS, 2, pad = "0"))
if (n_distinct(paste(products$Country, products$Flow)) != 4) stop("Incomplete HS data.")
products <- products |>
  left_join(annual |> filter(Period == latest) |> select(Country, Flow, Total = Value),
            by = c("Country","Flow")) |>
  mutate(Share = 100*Value/Total)

labels <- c("07"="Edible vegetables","08"="Fruit and nuts","26"="Ores, slag and ash",
  "27"="Mineral fuels and oils","28"="Inorganic chemicals","30"="Pharmaceuticals",
  "31"="Fertilisers","35"="Starches, glues and enzymes","44"="Wood and wood products",
  "47"="Wood pulp and recovered paper","51"="Wool and animal hair","52"="Cotton",
  "61"="Knitted apparel","62"="Non-knitted apparel","63"="Made-up textiles",
  "71"="Precious metals and stones","72"="Iron and steel","73"="Iron and steel articles",
  "76"="Aluminium","84"="Machinery","85"="Electrical equipment","87"="Motor vehicles",
  "90"="Optical and medical equipment")

top10 <- products |> group_by(Country, Flow) |> slice_max(Value, n = 10, with_ties = FALSE) |>
  ungroup() |> mutate(Label = paste(HS, coalesce(unname(labels[HS]), str_trunc(Commodity, 35)), sep = " | "))
write.csv(top10, "results/top10_hs_chapters.csv", row.names = FALSE)
cat("\nTOP 10 CHAPTERS,", latest, "\n"); print(top10 |> transmute(Country, Flow, Label, USD_Million = round(Value/1e6, 1), Share = round(Share, 1)), n = Inf)

fig_names <- c("Australia Imports"="03_aus_imports_top10","Australia Exports"="04_aus_exports_top10",
               "New Zealand Imports"="05_nz_imports_top10","New Zealand Exports"="06_nz_exports_top10")
for (ct in unique(top10$Country)) for (fl in c("Imports","Exports")) {
  p <- filter(top10, Country == ct, Flow == fl)
  save_fig(ggplot(p, aes(reorder(Label, Value), Value/1e6)) +
    geom_col(fill = if (fl == "Imports") IMPORT_COL else EXPORT_COL, width = .72) +
    geom_text(aes(label = sprintf("%.1f%%", Share)), hjust = -.15, size = 3) +
    coord_flip() + scale_y_continuous(expand = expansion(mult = c(0, .19))) +
    labs(title = paste("India:", fl, "-", ct), subtitle = paste(latest, "| labels show share of total"),
         x = NULL, y = "USD million", caption = "Source: UN Comtrade | HS chapters"),
    fig_names[[paste(ct, fl)]], 9, 5)
}

hhi <- products |> group_by(Country, Flow) |>
  summarise(Chapters = n_distinct(HS), Coverage = sum(Share),
            HHI = 10000*sum((Value/sum(Value))^2), .groups = "drop")
cat("\nHHI (0-10000)\n"); print(hhi)
write.csv(hhi, "results/hhi_concentration.csv", row.names = FALSE)
save_fig(ggplot(hhi, aes(Country, HHI, fill = Flow)) +
  geom_col(position = position_dodge(.8), width = .7) +
  geom_text(aes(label = round(HHI)), position = position_dodge(.8), vjust = -.4) +
  scale_y_continuous(expand = expansion(mult = c(0, .15))) +
  labs(title = "Commodity concentration by trade direction", x = NULL, y = "HHI",
       caption = "Source: UN Comtrade | all available HS chapters"), "07_hhi_concentration", 8, 5)

# 3. Exchange rates: FRED -------------------------------------------------
fx <- cached("data/fx_daily.csv", {
  getSymbols(c("DEXINUS","DEXUSAL","DEXUSNZ"), src = "FRED",
             from = "2010-01-01", to = "2025-12-31", auto.assign = TRUE)
  z <- na.omit(merge(DEXINUS, DEXUSAL, DEXUSNZ))      # INR per USD, USD per AUD, USD per NZD
  tibble(Date = as.Date(zoo::index(z)), USD = as.numeric(z[,1]),
         AUD = as.numeric(z[,1]*z[,2]), NZD = as.numeric(z[,1]*z[,3])) |>  # INR per unit
    filter(Date <= as.Date("2025-12-31"))
})
fx$Date <- as.Date(fx$Date)

fx_long <- fx |> pivot_longer(-Date, names_to = "Currency", values_to = "Rate") |>
  group_by(Currency) |> arrange(Date, .by_group = TRUE) |>
  mutate(Return = log(Rate/dplyr::lag(Rate))) |> ungroup()
vol <- fx_long |> group_by(Currency) |>
  summarise(Annual_Volatility = 100*sqrt(252)*sd(Return, na.rm = TRUE), .groups = "drop")
annual_fx <- fx_long |> mutate(Year = as.integer(format(Date, "%Y"))) |>
  group_by(Currency, Year) |> summarise(Close = dplyr::last(Rate), .groups = "drop") |>
  group_by(Currency) |> arrange(Year, .by_group = TRUE) |>
  mutate(Move = 100*(Close/dplyr::lag(Close) - 1)) |> ungroup()
cat("\nANNUALISED FX VOLATILITY (%)\n"); print(vol)
cat("\nLARGEST CALENDAR-YEAR MOVE (%)\n")
print(annual_fx |> group_by(Currency) |> slice_max(abs(Move), n = 1, with_ties = FALSE))
write.csv(vol, "results/fx_volatility.csv", row.names = FALSE)

save_fig(ggplot(fx_long, aes(Date, Rate, colour = Currency)) + geom_line() +
  facet_wrap(~Currency, scales = "free_y") + theme(legend.position = "none") +
  labs(title = "Exchange rates: rising rate means weaker INR", x = NULL,
       y = "INR per unit", caption = "Source: FRED"), "08_fx_rates", 10, 5)
save_fig(ggplot(vol, aes(Currency, Annual_Volatility, fill = Currency)) +
  geom_col(show.legend = FALSE, width = .6) +
  geom_text(aes(label = sprintf("%.2f%%", Annual_Volatility)), vjust = -.4) +
  scale_y_continuous(expand = expansion(mult = c(0, .15))) +
  labs(title = "Annualised FX volatility (daily log returns, 2010-2025)", x = NULL, y = "%",
       caption = "Source: FRED"), "09_fx_volatility", 7, 5)

# 4. Regressions: log trade on log FX (association, not causal) -----------
# Levels: log(Value) ~ log(FX) [+ Post for Australia] + Trend [+ month dummies]
# Growth: dlog(Value) ~ dlog(FX) [+ month dummies]; HAC (Newey-West) standard errors.
run_models <- function(d, lag, seasonal) {
  out <- list()
  for (ct in unique(d$Country)) for (fl in unique(d$Flow)) for (rate in c("Cross","USDINR")) {
    x <- d |> filter(Country == ct, Flow == fl) |> arrange(Trend)
    x$FX <- x[[rate]]
    lev <- lm(reformulate(c("log(FX)", if (ct == "Australia") "Post", "Trend",
                            if (seasonal) "Season"), "log(Value)"), data = x)
    g <- x |> mutate(Gap = Trend - dplyr::lag(Trend), TradeGrowth = log(Value/dplyr::lag(Value)),
                     FXGrowth = log(FX/dplyr::lag(FX))) |>
      filter(Gap == 1) |> drop_na(TradeGrowth, FXGrowth)
    gro <- lm(reformulate(c("FXGrowth", if (seasonal) "Season"), "TradeGrowth"), data = g)
    for (spec in c("Levels","Growth")) {
      fit <- if (spec == "Levels") lev else gro
      term <- if (spec == "Levels") "log(FX)" else "FXGrowth"
      tab <- coeftest(fit, vcov. = NeweyWest(fit, lag = lag, prewhite = FALSE, adjust = TRUE))
      q <- qt(.975, df.residual(fit))
      out[[length(out) + 1L]] <- tibble(Country = ct, Flow = fl,
        Rate = if (rate == "USDINR") "USD" else if (ct == "Australia") "AUD" else "NZD",
        Model = spec, N = nobs(fit), R2 = summary(fit)$r.squared, Beta = tab[term,1],
        SE = tab[term,2], P = tab[term,4], Lower = tab[term,1] - q*tab[term,2],
        Upper = tab[term,1] + q*tab[term,2])
    }
  }
  bind_rows(out)
}
coef_plot <- function(est, title, caption) ggplot(est, aes(Beta, interaction(Country, Flow), colour = Rate)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(xmin = Lower, xmax = Upper), orientation = "y", width = .2, position = position_dodge(.6)) +
  geom_point(position = position_dodge(.6)) + facet_wrap(~Model, scales = "free_x") +
  labs(title = title, x = "Coefficient with approximate 95% HAC interval", y = NULL, caption = caption)

# 4a. Annual (N = 16 levels, 15 growth): exploratory
fx_year <- fx |> mutate(Period = as.integer(format(Date, "%Y"))) |> group_by(Period) |>
  summarise(USDINR = mean(USD), AUDINR = mean(AUD), NZDINR = mean(NZD), .groups = "drop")
reg_annual <- annual |> inner_join(fx_year, by = "Period") |> filter(is.finite(Value), Value > 0) |>
  mutate(Cross = if_else(Country == "Australia", AUDINR, NZDINR),
         Post = as.integer(Period >= 2023), Trend = Period - min(Period))
est_annual <- run_models(reg_annual, lag = 1, seasonal = FALSE)
cat("\nANNUAL FX COEFFICIENTS (exploratory, not causal)\n"); print(est_annual, n = Inf)
write.csv(est_annual, "results/fx_coefficients_annual.csv", row.names = FALSE)
save_fig(coef_plot(est_annual, "Exchange rate sensitivity: annual", "Comtrade and FRED"), "12_fx_sensitivity_annual", 10, 5)

# 4b. Monthly (N = 192): IMF IMTS, India as reporter
get_imf <- function(partner, flow) {
  message("IMF: ", partner, " / ", flow)
  x <- as.data.frame(readimf::imf_dots("IND", partner, flow = flow, freq = "M", start = 2010, end = 2025))
  p <- sub("^([0-9]{4})-M([0-9]{2})$", "\\1-\\2", trimws(as.character(x$period)))  # "2010-M01" -> "2010-01"
  if (!all(grepl("^[0-9]{4}-(0[1-9]|1[0-2])$", p))) stop("Unrecognised IMF period format.")
  tibble(Month = as.Date(paste0(p, "-01")), Value = as.numeric(x$value),
         Country = if (partner == "AUS") "Australia" else "New Zealand",
         Flow = if (flow == "imports") "Imports" else "Exports") |>
    filter(Month >= as.Date("2010-01-01"), Month <= as.Date("2025-12-01"))
}
monthly_imf <- cached("data/imf_monthly_trade.csv", bind_rows(
  get_imf("AUS","imports"), get_imf("AUS","exports"), get_imf("NZL","imports"), get_imf("NZL","exports")))
monthly_imf$Month <- as.Date(monthly_imf$Month)

fx_month <- fx |> mutate(Month = as.Date(format(Date, "%Y-%m-01"))) |> group_by(Month) |>
  summarise(USDINR = mean(USD), AUDINR = mean(AUD), NZDINR = mean(NZD), .groups = "drop")
reg_monthly <- monthly_imf |> inner_join(fx_month, by = "Month") |>
  mutate(Cross = if_else(Country == "Australia", AUDINR, NZDINR),
         Season = factor(format(Month, "%m")),
         Trend = 12*(as.integer(format(Month, "%Y")) - 2010) + as.integer(format(Month, "%m")),
         Post = as.integer(Month >= as.Date("2023-01-01"))) |>
  filter(is.finite(Value), Value > 0, is.finite(Cross), is.finite(USDINR))

cat("\nMONTHLY COVERAGE\n")
print(reg_monthly |> group_by(Country, Flow) |>
  summarise(N = n(), First = min(Month), Last = max(Month), Missing = max(Trend) - min(Trend) + 1 - n(), .groups = "drop"))
save_fig(reg_monthly |> group_by(Country, Flow) |> mutate(Index = 100*Value/dplyr::first(Value)) |> ungroup() |>
  ggplot(aes(Month, Index, colour = Flow)) + geom_line() + facet_wrap(~Country, scales = "free_y") +
  labs(title = "Monthly bilateral trade index", subtitle = "First observation = 100",
       x = NULL, y = "Index", caption = "Source: IMF IMTS"), "13_monthly_trade_index", 10, 5)

est_monthly <- run_models(reg_monthly, lag = 12, seasonal = TRUE)
cat("\nMONTHLY FX COEFFICIENTS (not causal)\n"); print(est_monthly, n = Inf, width = Inf)
write.csv(est_monthly, "results/fx_coefficients_monthly.csv", row.names = FALSE)
save_fig(coef_plot(est_monthly, "Exchange rate sensitivity: monthly", "IMF IMTS and FRED"), "14_fx_sensitivity_monthly", 10, 5)

# 5. Import cost stress test: fixed USD invoice value ---------------------
base_rate <- fx_year$USDINR[fx_year$Period == latest]
stopifnot(length(base_rate) == 1, is.finite(base_rate))
shock <- top10 |> filter(Flow == "Imports") |>
  mutate(Base_INR_Crore = Value*base_rate/1e7, Extra_5pct = Base_INR_Crore*.05, Extra_10pct = Base_INR_Crore*.10)
cat("\nAverage INR/USD,", latest, ":", round(base_rate, 2), "\n")
print(shock |> select(Country, Label, Base_INR_Crore, Extra_5pct, Extra_10pct) |>
        mutate(across(where(is.numeric), ~ round(.x, 1))), n = Inf)
shock_total <- shock |> group_by(Country) |>
  summarise(across(c(Base_INR_Crore, Extra_5pct, Extra_10pct), sum), .groups = "drop")
print(shock_total)
write.csv(shock, "results/import_shock_by_chapter.csv", row.names = FALSE)
write.csv(shock_total, "results/import_shock_total.csv", row.names = FALSE)

shock_long <- shock |> group_by(Country) |> slice_max(Value, n = 5, with_ties = FALSE) |> ungroup() |>
  pivot_longer(c(Extra_5pct, Extra_10pct), names_to = "Scenario", values_to = "Extra") |>
  mutate(Scenario = recode(Scenario, Extra_5pct = "5% depreciation", Extra_10pct = "10% depreciation"))
for (ct in unique(shock_long$Country))
  save_fig(ggplot(filter(shock_long, Country == ct), aes(reorder(Label, Extra), Extra, fill = Scenario)) +
    geom_col(position = "dodge") + coord_flip() +
    labs(title = paste("Import cost stress test:", ct), x = NULL, y = "Additional INR crore", fill = NULL,
         caption = "Scenario: fixed USD invoice value; no hedging or quantity response"),
    if (ct == "Australia") "10_stress_test_australia" else "11_stress_test_nz", 9, 5)

cat("\nClient example: USD 1 million invoice, extra INR lakh at 5% / 10% depreciation:",
    round(1e6*base_rate*c(.05, .10)/1e5, 2), "\n")
cat("\nDONE. Levels regressions may be spurious; none of these estimates is causal.\n")
