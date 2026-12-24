# Shared rental metrics for the full enrichment and monthly Zillow refresh.
`%>%` <- magrittr::`%>%`

rental_derived_columns <- c(
  "down_payment",
  "loan_amount",
  "monthly_mortgage",
  "monthly_cash_flow",
  "annual_cash_flow",
  "cash_on_cash_pct",
  "break_even_rent",
  "yield_spread_pct",
  "one_pct_rule",
  "two_pct_rule",
  "investment_score",
  "hidden_gem",
  "tj_unicorn",
  "fast_market",
  "cheap_and_stable",
  "zori_vs_fmr_pct",
  "fmr_flag_outlier",
  "closing_costs",
  "cash_invested",
  "monthly_opex"
)

recompute_rental_metrics <- function(markets_geo) {
  # Missing optional source signals are neutral for ranks and false for flags.
  numeric_inputs <- c("pop_2024", "pop_growth_pct", "county_pop_growth_pct",
                      "net_mig_rate_per1k", "vacancy_rate_pct", "tj_miles",
                      "redfin_dom", "redfin_sale_to_list", "bls_unemp_rate",
                      "rdc_hotness_score", "redfin_price_drops")
  for (nm in setdiff(numeric_inputs, names(markets_geo))) {
    markets_geo[[nm]] <- rep(NA_real_, nrow(markets_geo))
  }
  if (!"tj_within_10mi" %in% names(markets_geo)) {
    markets_geo$tj_within_10mi <- !is.na(markets_geo$tj_miles) &
      markets_geo$tj_miles <= 10
  }
  if ("fmr_2br" %in% names(markets_geo)) {
    # ZORI is a blended index; FMR 2BR is HUD's official "moderately priced"
    # rent at 40th percentile. If ZORI exceeds FMR by > 100%, that's either
    # a glitch or a genuine luxury market. Flag as outlier.
    markets_geo <- markets_geo %>% dplyr::mutate(
      zori_vs_fmr_pct = dplyr::if_else(
        is.na(fmr_2br) | fmr_2br <= 0 | is.na(zori), NA_real_,
        round(100 * (zori - fmr_2br) / fmr_2br, 1)
      ),
      fmr_flag_outlier = !is.na(zori_vs_fmr_pct) & zori_vs_fmr_pct >= 100
    )
  }
  # ---------------------------------------------------------------------------
  # 7. Leverage / cash-flow metrics (default investor scenario)
  # ---------------------------------------------------------------------------
  # Default assumptions used for the baseline columns. The HTML page exposes
  # an interactive calculator that lets users override these; this just gives
  # a ranked "out of the box" view for the static tables.
  DOWN_PCT <- 0.25
  MORTGAGE_RATE <- 0.0725
  TERM_YEARS <- 30
  EXPENSE_RATIO <- 0.35      # taxes, insurance, vacancy, maintenance, mgmt
  CLOSING_PCT <- 0.03        # closing costs as % of price

  mortgage_payment <- function(loan_amount, annual_rate, years) {
    r <- annual_rate / 12
    n <- years * 12
    if (r == 0) return(loan_amount / n)
    loan_amount * (r * (1 + r)^n) / ((1 + r)^n - 1)
  }

  markets_leverage <- markets_geo %>%
    dplyr::mutate(
      down_payment = zhvi * DOWN_PCT,
      closing_costs = zhvi * CLOSING_PCT,
      cash_invested = down_payment + closing_costs,
      loan_amount = zhvi * (1 - DOWN_PCT),
      monthly_mortgage = mortgage_payment(loan_amount, MORTGAGE_RATE, TERM_YEARS),
      monthly_opex = zori * EXPENSE_RATIO,
      monthly_cash_flow = round(zori - monthly_mortgage - monthly_opex, 0),
      annual_cash_flow = monthly_cash_flow * 12,
      cash_on_cash_pct = round(100 * annual_cash_flow / cash_invested, 2),
      # Rent a unit would need to hit $0/mo cash flow at default assumptions
      break_even_rent = round((monthly_mortgage) / (1 - EXPENSE_RATIO), 0),
      # Classic investor rules of thumb
      one_pct_rule = zori >= 0.01 * zhvi,
      two_pct_rule = zori >= 0.02 * zhvi,
      # Spread between gross yield and current mortgage rate
      yield_spread_pct = round(gross_yield_pct - MORTGAGE_RATE * 100, 2)
    )

  # ---------------------------------------------------------------------------
  # 7. Composite investment score
  # ---------------------------------------------------------------------------
  # Rank-based composite so outliers don't dominate. Each factor is converted
  # to a 0-1 percentile and weighted; higher = better rental investment.
  score_rank <- function(x, higher_is_better = TRUE) {
    r <- dplyr::percent_rank(x)
    if (!higher_is_better) r <- 1 - r
    tidyr::replace_na(r, 0.5)
  }

  markets_scored <- markets_leverage %>%
    dplyr::mutate(
      s_cap_rate = score_rank(est_cap_rate_pct, TRUE),
      s_pop_growth = score_rank(dplyr::coalesce(pop_growth_pct, county_pop_growth_pct), TRUE),
      s_net_mig = score_rank(net_mig_rate_per1k, TRUE),
      s_vacancy = score_rank(vacancy_rate_pct, FALSE),
      s_appreciation = score_rank(zhvi_yoy_pct, TRUE),
      # Trader Joe's proximity: a classic realtor proxy for walkable, amenity-rich,
      # demographically-strong neighborhoods. Score is rank-based on inverse distance,
      # capped at 25 miles (beyond that it's noise).
      tj_score_distance = dplyr::case_when(
        is.na(tj_miles) ~ NA_real_,
        tj_miles > 25 ~ 25,
        TRUE ~ tj_miles
      ),
      s_tj = score_rank(tj_score_distance, FALSE),
      # New signals (fall back to 0.5 neutral if the source didn't match).
      # Redfin days on market: lower = faster market = stronger demand
      s_dom = score_rank(redfin_dom, FALSE),
      # Redfin sale-to-list ratio: >1.0 means bidding wars; higher = stronger demand
      s_sale_to_list = score_rank(redfin_sale_to_list, TRUE),
      # BLS unemployment: lower = better
      s_unemployment = score_rank(bls_unemp_rate, FALSE),
      # Realtor.com hotness score (already 0-100 composite)
      s_hotness = score_rank(rdc_hotness_score, TRUE),
      investment_score = round(
        100 * (
          0.25 * s_cap_rate +
          0.15 * s_pop_growth +
          0.10 * s_net_mig +
          0.10 * s_vacancy +
          0.10 * s_appreciation +
          0.07 * s_tj +
          0.08 * s_dom +
          0.05 * s_sale_to_list +
          0.05 * s_unemployment +
          0.05 * s_hotness
        ),
        1
      ),
      # Flag "hidden gems": small population, high cap rate, growing, low vacancy
      hidden_gem = !is.na(pop_2024) & pop_2024 >= 5000 & pop_2024 <= 50000 &
        est_cap_rate_pct >= 5 &
        dplyr::coalesce(pop_growth_pct, county_pop_growth_pct, 0) >= 0 &
        dplyr::coalesce(vacancy_rate_pct, 0) <= 12,
      # "Unicorn": cash flow positive AND within 10 miles of a Trader Joe's
      tj_unicorn = !is.na(monthly_cash_flow) & monthly_cash_flow > 0 &
        !is.na(tj_within_10mi) & tj_within_10mi,
      # "Fast market": cash-flow-positive, listings move fast, bids over asking
      fast_market = !is.na(monthly_cash_flow) & monthly_cash_flow > 0 &
        !is.na(redfin_dom) & redfin_dom <= 25 &
        !is.na(redfin_sale_to_list) & redfin_sale_to_list >= 1.00,
      # "Cheap and stable": cash-flow-positive, low unemployment, low price drops
      cheap_and_stable = !is.na(monthly_cash_flow) & monthly_cash_flow > 0 &
        !is.na(bls_unemp_rate) & bls_unemp_rate <= 4.5 &
        !is.na(redfin_price_drops) & redfin_price_drops <= 0.10
    )
  markets_scored
}

carry_rental_enrichment <- function(markets, existing) {
  # County disambiguates same-named places within a state. Never fan out rows
  # or arbitrarily pick between conflicting prior observations.
  keys <- c("city", "state", "county")
  carry <- setdiff(names(existing), c(names(markets), rental_derived_columns))
  prior <- existing %>%
    dplyr::select(dplyr::all_of(c(keys, carry))) %>%
    dplyr::distinct()
  if (anyDuplicated(prior[keys])) {
    stop("Ambiguous prior rental enrichment for city/state/county")
  }
  refreshed <- markets %>% dplyr::left_join(prior, by = keys)
  stopifnot(nrow(refreshed) == nrow(markets))
  if (length(intersect(rental_derived_columns, names(existing)))) {
    refreshed <- recompute_rental_metrics(refreshed)
  }
  # Keep the published schema and ordering; omit temporary scoring inputs.
  wanted <- union(names(existing), names(markets))
  refreshed %>% dplyr::select(dplyr::all_of(wanted))
}
