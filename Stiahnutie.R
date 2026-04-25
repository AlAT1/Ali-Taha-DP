# =========================================================
# JEDNORAZOVÉ STIAHNUTIE A ULOŽENIE DENNÝCH CEN
# =========================================================

library(tidyverse)
library(tidyquant)
library(rvest)
library(janitor)
library(stringr)
library(readr)

from <- "2005-01-01"
to   <- "2026-01-01"

dir.create("data_cache", showWarnings = FALSE)

spURL <- "https://en.wikipedia.org/wiki/List_of_S%26P_500_companies"

sp500 <- spURL %>%
  read_html() %>%
  html_element("table.wikitable") %>%
  html_table() %>%
  clean_names() %>%
  transmute(
    symbol_raw = symbol,
    symbol = str_replace_all(symbol, "\\.", "-"),  # BRK.B -> BRK-B
    security,
    gics_sector,
    gics_sub_industry
  ) %>%
  distinct(symbol, .keep_all = TRUE)

sp500 <- sp500 %>% filter(symbol != "GOOG")

tickers <- sp500$symbol

write_csv(sp500, "data_cache/sp500_metadata.csv")

rozdel <- function(x, n = 80) {
  split(x, ceiling(seq_along(x) / n))
}

stiahni_batch <- function(vektorSymbolov, from, to) {
  tryCatch(
    tq_get(
      vektorSymbolov,
      get  = "stock.prices",
      from = from,
      to   = to
    ),
    error = function(e) {
      message("Batch failed: ", conditionMessage(e))
      tibble()
    }
  )
}

skupiny <- rozdel(tickers, 80)

raw_prices <- map_dfr(seq_along(skupiny), function(i) {
  message("Sťahujem batch ", i, " / ", length(skupiny))
  out <- stiahni_batch(skupiny[[i]], from = from, to = to)
  Sys.sleep(0.5)
  out
})

prices_daily <- raw_prices %>%
  select(symbol, date, adjusted) %>%
  arrange(symbol, date)

counts_by_symbol <- prices_daily %>%
  count(symbol, name = "n_obs") %>%
  arrange(desc(n_obs))

max_obs <- max(counts_by_symbol$n_obs, na.rm = TRUE)

complete_symbols <- counts_by_symbol %>%
  filter(n_obs == max_obs) %>%
  pull(symbol)

download_summary <- counts_by_symbol %>%
  mutate(full_history = (n_obs == max_obs))

write_csv(counts_by_symbol, "data_cache/counts_by_symbol.csv")
write_csv(
  tibble(symbol = complete_symbols),
  "data_cache/complete_symbols.csv"
)

saveRDS(prices_daily, "data_cache/prices_daily_adjusted_long.rds")
write_csv(prices_daily, "data_cache/prices_daily_adjusted_long.csv")

prices_daily_wide <- prices_daily %>%
  pivot_wider(names_from = symbol, values_from = adjusted) %>%
  arrange(date)

saveRDS(prices_daily_wide, "data_cache/prices_daily_adjusted_wide.rds")
write_csv(prices_daily_wide, "data_cache/prices_daily_adjusted_wide.csv")

download_info <- tibble(
  from = from,
  to = to,
  n_tickers_requested = length(tickers),
  n_tickers_downloaded = n_distinct(prices_daily$symbol),
  n_complete_symbols = length(complete_symbols),
  downloaded_at = Sys.time()
)

write_csv(download_info, "data_cache/download_info.csv")
